module Lainbit.View.Cover (Props, mkCover) where

import Prelude

import Data.Array as Array
import Data.Maybe (Maybe(..), maybe)
import Data.String (Pattern(..), Replacement(..), replaceAll, stripPrefix, trim)
import Effect (Effect)
import Foreign.Object as Object
import Lainbit.Art (art, edge)
import Lainbit.Dom (awaitWriting, blur, focusAt, journalDay, keyHandler, onEdit, onEscape, pageTitle)
import Lainbit.Look as Look
import Lainbit.Types (Topic)
import Lainbit.View.Icon as Icon
import Lainbit.View.Notes (Header)
import Lainbit.View.Swatches (swatches)
import Lainbit.Words.Pages (words)
import React.Basic (JSX, empty)
import React.Basic.DOM as R
import React.Basic.Events (handler_)
import React.Basic.Hooks (Component, component, useEffect, useState', (/\))
import React.Basic.Hooks as React

type Props = { name :: String, topic :: Maybe Topic, detail :: JSX, header :: Header }

mkCover :: Component Props
mkCover = component "Cover" \{ name, topic, detail, header: { properties, set, rename, remove, write, runAll } } -> React.do
  open /\ setOpen <- useState' false

  title /\ setTitle <- useState' (if isUntitled name then "" else name)
  confirming /\ setConfirming <- useState' false

  useEffect name do
    when (isUntitled name) (focusAt "page-title" 0)
    pure (pure unit)

  useEffect open do
    if open then do
      focusAt "cover-menu" 0
      onEscape (setOpen false)
    else pure (pure unit)

  let
    icon = Object.lookup "icone" properties
    scene = Object.lookup "capa" properties
    pinned = Object.member "fixada" properties
    renamable = topic == Nothing && journalDay name == Nothing

    commit = do
      let wanted = trim title
      if wanted == "" || wanted == name then setTitle name else rename wanted

    leave = do
      let wanted = trim title
      if wanted == "" || wanted == name then write
      else do
        awaitWriting wanted
        blur "page-title"

    heading
      | renamable = R.h1
          { className: "title-edit"
          , children:
              [ R.span { className: "title-mirror", children: [ R.text (if title == "" then words.untitled else title) ] }
              , R.textarea
                  { id: "page-title"
                  , title: words.pageName
                  , rows: 1
                  , spellCheck: false
                  , placeholder: words.untitled
                  , value: title
                  , onChange: onEdit \edit -> setTitle (replaceAll (Pattern "\n") (Replacement " ") edit.value)
                  , onBlur: handler_ commit
                  , onKeyDown: keyHandler \press -> case press.key of
                      "Enter" -> Just leave
                      "ArrowDown" | press.last -> Just leave
                      "Escape" -> Just (setTitle name)
                      _ -> Nothing
                  }
              ]
          }
      | otherwise = R.h1_ [ R.text (pageTitle name) ]

    removal
      | not renamable = empty
      | confirming = R.button { className: "danger", type: "button", onClick: handler_ remove, children: [ Icon.trash, R.text words.reallyRemove ] }
      | otherwise = R.button { type: "button", onClick: handler_ (setConfirming true), children: [ Icon.trash, R.text words.removePage ] }

  pure $ R.header
    { className: "banner"
    , children:
        [ edge
        , R.div { className: "banner-title", children: [ maybe empty (\emoji -> R.span { className: "page-icon", children: [ R.text emoji ] }) icon, heading ] }
        , detail
        , (Look.page topic name properties).art
        , R.div
            { className: "banner-tools"
            , children:
                [ case runAll of
                    Just effect -> R.button
                      { type: "button"
                      , className: "banner-run"
                      , title: words.runAllHint
                      , onClick: handler_ effect
                      , children: [ Icon.play, R.text words.runAll ]
                      }
                    Nothing -> empty
                , R.button
                    { type: "button"
                    , title: if pinned then words.unpin else words.pinToSidebar
                    , className: if pinned then "is-active" else ""
                    , onClick: handler_ (set "fixada" (if pinned then Nothing else Just "sim"))
                    , children: [ Icon.pin ]
                    }
                , R.button { type: "button", onClick: handler_ (setOpen true), children: [ Icon.sliders, R.text words.customize ] }
                ]
            }
        , if open then panel set (setOpen false) removal icon scene (Object.lookup "cor" properties) else empty
        ]
    }

isUntitled :: String -> Boolean
isUntitled name = Array.any (\start -> stripPrefix (Pattern start) name /= Nothing) [ "Sem título", "Untitled" ]

panel :: (String -> Maybe String -> Effect Unit) -> Effect Unit -> JSX -> Maybe String -> Maybe String -> Maybe String -> JSX
panel set close removal icon scene color = R.div
  { className: "popover-layer"
  , children:
      [ R.div { className: "scrim", onMouseDown: handler_ close }
      , R.div
          { id: "cover-menu"
          , className: "popover cover-menu"
          , role: "dialog"
          , tabIndex: -1
          , children:
              [ R.h3_ [ R.text words.color ]
              , swatches color (set "cor")
              , R.h3_ [ R.text words.icon ]
              , R.div { className: "emojis", children: [ emojiButton Nothing words.none ] <> map (\e -> emojiButton (Just e) e) emojis }
              , R.input
                  { value: maybe "" identity icon
                  , placeholder: words.otherEmoji
                  , maxLength: 8
                  , onChange: onEdit \edit -> set "icone" (if trim edit.value == "" then Nothing else Just (trim edit.value))
                  }
              , R.h3_ [ R.text words.drawing ]
              , R.div { className: "scenes", children: [ sceneButton "nenhuma" words.none (R.span { className: "no-scene" }) ] <> map (\s -> sceneButton s.name s.label (art s.name)) Look.scenes }
              , removal
              ]
          }
      ]
  }
  where
  emojiButton value label = R.button
    { key: label
    , type: "button"
    , className: if value == icon then "is-active" else ""
    , title: label
    , onClick: handler_ (set "icone" value)
    , children: [ maybe Icon.close R.text value ]
    }

  sceneButton value label drawing = R.button
    { key: value
    , type: "button"
    , className: if Just value == scene then "is-active" else ""
    , title: label
    , onClick: handler_ (set "capa" (if Just value == scene then Nothing else Just value))
    , children: [ drawing, R.span_ [ R.text label ] ]
    }

emojis :: Array String
emojis = Array.concat
  [ [ "📚", "📖", "📝", "💡", "🧠", "🎯", "⭐", "🔥" ]
  , [ "💻", "λ", "🧮", "📐", "📊", "🔬", "🧪", "🧬" ]
  , [ "🌱", "🌎", "🏛️", "⚖️", "🎨", "🎵", "💬", "🚀" ]
  ]
