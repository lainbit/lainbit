module Lainbit.View.Outliner.Document
  ( Document
  , Input
  , Step
  , UseDocument(..)
  , useDocument
  ) where

import Prelude

import Data.Array as Array
import Data.Maybe (Maybe(..))
import Data.Newtype (class Newtype)
import Data.String (Pattern(..), split)
import Effect (Effect)
import Effect.Class (liftEffect)
import Effect.Timer (TimeoutId)
import Lainbit.Api as Api
import Lainbit.Autosave (SaveState(..))
import Lainbit.Autosave as Autosave
import Lainbit.Editor.Rows (textOf)
import Lainbit.Global (now)
import Lainbit.History (History)
import Lainbit.History as History
import Lainbit.Outline (Doc, RowId)
import Lainbit.Outline as Outline
import React.Basic.Hooks (Hook, UseEffect, UseRef, UseState, coerceHook, readRef, useEffectAlways, useEffectOnce, useRef, useState, useState', writeRef, (/\))
import React.Basic.Hooks as React

type Input =
  { name :: String
  , onError :: String -> Effect Unit
  , onSaved :: Effect Unit
  }

type Step = History Doc -> Maybe (History Doc)

type Document =
  { doc :: Doc
  , saveState :: SaveState
  , dueIds :: Array String
  , start :: Doc -> Effect Unit
  , record :: Doc -> Effect Unit
  , recordTyping :: RowId -> Doc -> Effect Unit
  , travel :: Step -> Effect (Maybe Doc)
  , recordOnLatest :: (Doc -> Doc) -> Effect Unit
  , rename :: String -> Effect Unit -> Effect Unit
  , remove :: Effect Unit -> Effect Unit
  , flush :: Effect Unit
  }

newtype UseDocument hooks = UseDocument
  ( UseEffect Unit
      ( UseEffect Unit
          ( UseRef Doc
              ( UseRef Number
                  ( UseRef Boolean
                      ( UseRef (Maybe TimeoutId)
                          ( UseRef (Maybe Doc)
                              ( UseRef String
                                  ( UseState SaveState
                                      ( UseState (Array String)
                                          ( UseState (Maybe RowId)
                                              (UseState (History Doc) hooks)
                                          )
                                      )
                                  )
                              )
                          )
                      )
                  )
              )
          )
      )
  )

derive instance Newtype (UseDocument hooks) _

useDocument :: Input -> Hook UseDocument Document
useDocument { name, onError, onSaved } = coerceHook React.do
  history /\ setHistory <- useState (History.start (Outline.fromBlocks []))
  typingIn /\ setTypingIn <- useState' (Nothing :: Maybe RowId)
  dueIds /\ setDueIds <- useState' ([] :: Array String)
  saveState /\ setSaveState <- useState' Saved
  target <- useRef name
  pending <- useRef (Nothing :: Maybe Doc)
  timer <- useRef (Nothing :: Maybe TimeoutId)
  saving <- useRef false
  lastTyped <- useRef 0.0
  latest <- useRef (Outline.fromBlocks [])
  useEffectAlways (writeRef latest history.current *> pure (pure unit))
  useEffectOnce do
    Api.run (const (pure unit)) Api.dueCards (setDueIds <<< map _.cardId)
    pure (pure unit)

  let
    doc = history.current

    saver =
      { refs: { pending, timer, saving }
      , save: \saved -> do
          current <- liftEffect (readRef target)
          void (Api.savePage current (Outline.toBlocks saved))
          when (Array.any Outline.isCard saved.rows) (Api.dueCards >>= liftEffect <<< setDueIds <<< map _.cardId)
      , setSaveState
      , onError
      , onSaved
      }

    record altered = do
      let new = Outline.renumber doc altered
      setHistory (History.record new)
      setTypingIn Nothing
      Autosave.schedule saver new

    recordTyping id new = do
      moment <- now
      previous <- readRef lastTyped
      writeRef lastTyped moment
      let
        spaces text = Array.length (split (Pattern " ") text)
        startsWord = spaces (textOf id new) > spaces (textOf id doc)
      setHistory (if typingIn == Just id && moment - previous < 900.0 && not startsWord then History.replaceCurrent new else History.record new)
      setTypingIn (Just id)
      Autosave.schedule saver new

    travel step = case step history of
      Nothing -> pure Nothing
      Just moved -> do
        setHistory \_ -> moved
        setTypingIn Nothing
        Autosave.schedule saver moved.current
        pure (Just moved.current)

    recordOnLatest alter = do
      current <- readRef latest
      let new = Outline.renumber current (alter current)
      setHistory (History.record new)
      Autosave.schedule saver new

    rename to after = Autosave.exclusively saver doc (Api.renamePage name to) \_ -> do
      writeRef target to
      writeRef saving false
      Autosave.flush saver
      after

    remove after = Autosave.exclusively saver doc (Api.removePage name) \_ -> after

  pure
    { doc
    , saveState
    , dueIds
    , start: \initial -> setHistory \_ -> History.start initial
    , record
    , recordTyping
    , travel
    , recordOnLatest
    , rename
    , remove
    , flush: Autosave.flush saver
    }
