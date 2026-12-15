module Lainbit.Autosave
  ( SaveState(..)
  , Saver
  , Refs
  , schedule
  , flush
  , exclusively
  ) where

import Prelude

import Data.Either (Either(..))
import Data.Foldable (for_, traverse_)
import Data.Maybe (Maybe(..), isJust, isNothing)
import Effect (Effect)
import Effect.Aff (Aff, message, runAff_)
import Effect.Timer (TimeoutId, clearTimeout, setTimeout)
import Lainbit.Words.Syntax (words)
import React.Basic (Ref)
import React.Basic.Hooks (readRef, writeRef)

data SaveState = Saved | Unsaved | Failed

type Refs a =
  { pending :: Ref (Maybe a)
  , timer :: Ref (Maybe TimeoutId)
  , saving :: Ref Boolean
  }

type Saver a =
  { refs :: Refs a
  , save :: a -> Aff Unit
  , setSaveState :: SaveState -> Effect Unit
  , onError :: String -> Effect Unit
  , onSaved :: Effect Unit
  }

schedule :: forall a. Saver a -> a -> Effect Unit
schedule saver value = do
  writeRef saver.refs.pending (Just value)
  saver.setSaveState Unsaved
  readRef saver.refs.timer >>= traverse_ clearTimeout
  next <- setTimeout 600 (flush saver)
  writeRef saver.refs.timer (Just next)

exclusively :: forall a b. Saver a -> a -> Aff b -> (b -> Effect Unit) -> Effect Unit
exclusively saver value action onDone = do
  readRef saver.refs.timer >>= traverse_ clearTimeout
  busy <- readRef saver.refs.saving
  if busy then saver.onError words.stillSaving
  else do
    writeRef saver.refs.saving true
    writeRef saver.refs.pending Nothing
    saver.setSaveState Unsaved
    runAff_ finish (saver.save value *> action)
  where
  finish = case _ of
    Right result -> do
      onDone result
      saver.setSaveState Saved
    Left e -> do
      writeRef saver.refs.saving false
      newer <- readRef saver.refs.pending
      when (isNothing newer) (writeRef saver.refs.pending (Just value))
      saver.setSaveState Failed
      saver.onError (message e)

flush :: forall a. Saver a -> Effect Unit
flush saver = do
  readRef saver.refs.timer >>= traverse_ clearTimeout
  busy <- readRef saver.refs.saving
  waiting <- readRef saver.refs.pending
  unless busy $ for_ waiting \value -> do
    writeRef saver.refs.saving true
    writeRef saver.refs.pending Nothing
    runAff_ (finish value) (saver.save value)
  where
  finish value result = do
    writeRef saver.refs.saving false
    newer <- readRef saver.refs.pending
    case result of
      Right _ -> do
        if isJust newer then flush saver else saver.setSaveState Saved
        saver.onSaved
      Left e -> do
        when (isNothing newer) (writeRef saver.refs.pending (Just value))
        saver.setSaveState Failed
        saver.onError (message e)
