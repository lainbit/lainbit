module Lainbit.View.Folder (Link(..), Folders, UseFolders(..), useFolders, isSaving, folderSection, folderNote) where

import Prelude

import Data.Either (Either(..))
import Data.Foldable (for_)
import Data.Int as Int
import Data.JSDate as JSDate
import Data.Maybe (Maybe(..), fromMaybe)
import Data.Newtype (class Newtype)
import Effect (Effect)
import Effect.Aff (Aff, attempt, launchAff_, message, runAff_)
import Effect.Class (liftEffect)
import Effect.Timer (clearInterval, setInterval)
import Foreign.Object as Object
import Lainbit.Copy.Folder (Written, reset, sync)
import Lainbit.Dom (onPageHide)
import Lainbit.Dom.Folder (Access(..), Folder, access, ask, forget, isSupported, name, pick, saved)
import Lainbit.View.Icon as Icon
import Lainbit.Words.Copy (words)
import React.Basic (JSX, empty, keyed)
import React.Basic.DOM as R
import React.Basic.Events (handler_)
import React.Basic.Hooks (Hook, UseEffect, UseRef, UseState, coerceHook, readRef, useEffect, useEffectOnce, useRef, useState', writeRef, (/\))
import React.Basic.Hooks as React

data Link = Checking | Unsupported | Unlinked | Asking Folder | Linked Folder

type Folders =
  { link :: Link
  , at :: Maybe String
  , choose :: Effect Unit
  , resume :: Effect Unit
  , stop :: Effect Unit
  }

newtype UseFolders hooks = UseFolders (UseEffect (Maybe String) (UseEffect Unit (UseRef Boolean (UseRef Written (UseState (Maybe String) (UseState Link hooks))))))

derive instance Newtype (UseFolders hooks) _

savedEvery :: Int
savedEvery = 15000

useFolders :: Boolean -> (String -> Effect Unit) -> Hook UseFolders Folders
useFolders active onError = coerceHook React.do
  link /\ setLink <- useState' Checking
  at /\ setAt <- useState' Nothing
  written <- useRef (Object.empty :: Written)
  busy <- useRef false

  useEffectOnce do
    supported <- isSupported
    if not (active && supported) then setLink Unsupported
    else launchAff_ do
      found <- saved
      state <- case found of
        Nothing -> pure Unlinked
        Just folder -> access folder <#> \granted -> if granted == Granted then Linked folder else Asking folder
      liftEffect (setLink state)
    pure (pure unit)

  let
    key = case link of
      Linked folder -> Just (name folder)
      _ -> Nothing

    caught :: Aff Unit -> Effect Unit
    caught = runAff_ case _ of
      Left problem -> onError (message problem)
      Right _ -> pure unit

  useEffect key do
    case link of
      Linked folder -> do
        let
          run = do
            running <- readRef busy
            unless running do
              writeRef busy true
              before <- readRef written
              launchAff_ do
                result <- attempt (sync folder before)
                granted <- case result of
                  Right _ -> pure Granted
                  Left _ -> access folder
                liftEffect do
                  writeRef busy false
                  case result of
                    Right now -> writeRef written now *> (clock >>= setAt <<< Just)
                    Left problem
                      | granted /= Granted -> setLink (Asking folder)
                      | otherwise -> onError (message problem)
        run
        timer <- setInterval savedEvery run
        stopHide <- onPageHide run
        pure (clearInterval timer *> stopHide)
      _ -> pure (pure unit)

  pure
    { link
    , at
    , choose: caught do
        picked <- pick
        liftEffect $ for_ picked \folder -> do
          reset
          writeRef written Object.empty
          setAt Nothing
          setLink (Linked folder)
    , resume: case link of
        Asking folder -> caught do
          granted <- ask folder
          liftEffect (when granted (setLink (Linked folder)))
        _ -> pure unit
    , stop: caught do
        forget
        liftEffect do
          reset
          writeRef written Object.empty
          setAt Nothing
          setLink Unlinked
    }

clock :: Effect String
clock = do
  moment <- JSDate.now
  hour <- Int.floor <$> JSDate.getHours moment
  minute <- Int.floor <$> JSDate.getMinutes moment
  pure (padded hour <> ":" <> padded minute)
  where
  padded number = (if number < 10 then "0" else "") <> show number

isSaving :: Folders -> Boolean
isSaving { link } = case link of
  Linked _ -> true
  _ -> false

folderSection :: Folders -> JSX
folderSection { link, at, choose, resume, stop } = case link of
  Checking -> empty
  Unsupported -> section words.folder.title [ hint words.folder.unsupported ]
  Unlinked -> section words.folder.title
    [ hint words.folder.pitch
    , R.button { type: "button", className: "primary", onClick: handler_ choose, children: [ R.text words.folder.choose ] }
    , hint words.folder.emptyHint
    ]
  Asking folder -> section (words.folder.savingIn (name folder))
    [ hint words.folder.asking
    , R.button { type: "button", className: "primary", onClick: handler_ resume, children: [ R.text words.folder.resume ] }
    , R.button { type: "button", className: "quiet", onClick: handler_ stop, children: [ R.text words.folder.stop ] }
    ]
  Linked folder -> section (words.folder.savingIn (name folder))
    [ hint case at of
        Just time -> words.folder.lastAt time
        Nothing -> words.folder.first
    , R.button { type: "button", className: "quiet", onClick: handler_ stop, children: [ R.text words.folder.stop ] }
    ]
  where
  section title children = R.section
    { className: "own-folder"
    , children: [ R.h3_ [ R.text title ] ] <> children
    }
  hint text = R.p { className: "own-notes-hint", children: [ R.text text ] }

folderNote :: Folders -> Maybe JSX
folderNote { link, at, choose, resume } = case link of
  Unlinked -> Just $ R.div
    { className: "local-only"
    , children:
        [ R.strong_ [ R.text words.localOnly.title ]
        , R.p_ [ R.text words.localOnly.detail ]
        , R.button
            { type: "button"
            , className: "local-only-folder"
            , onClick: handler_ choose
            , children: [ Icon.folder, R.text words.folder.sideChoose ]
            }
        ]
    }
  Linked folder -> Just $ R.div
    { className: "local-only is-saving"
    , children:
        [ R.strong_
            [ keyed (fromMaybe "" at) (R.span { className: "saving-mark", children: [ Icon.check ] })
            , R.text (words.folder.savingIn (name folder))
            ]
        ]
    }
  Asking folder -> Just $ R.div
    { className: "local-only"
    , children:
        [ R.button
            { type: "button"
            , className: "local-only-folder"
            , title: words.folder.sidePaused (name folder)
            , onClick: handler_ resume
            , children: [ Icon.folder, R.text words.folder.resume ]
            }
        ]
    }
  _ -> Nothing
