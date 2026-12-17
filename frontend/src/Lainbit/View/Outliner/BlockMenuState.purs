module Lainbit.View.Outliner.BlockMenuState
  ( BlockMenuState
  , Input
  , Return
  , UseBlockMenuState(..)
  , useBlockMenuState
  ) where

import Prelude

import Data.Maybe (Maybe(..), maybe)
import Data.Newtype (class Newtype)
import Effect (Effect)
import Lainbit.Dom (Range, focusAt, liftIntoView, onEscape, selectionIn)
import Lainbit.Outline (Caret, RowId)
import React.Basic.Hooks (Hook, UseEffect, UseRef, UseState, coerceHook, readRef, useEffect, useRef, useState', writeRef, (/\))
import React.Basic.Hooks as React

type Return = { id :: RowId, range :: Range }

type Input =
  { caret :: Maybe Caret
  , area :: RowId -> String
  , outline :: String
  , backTo :: Return -> Effect Unit
  }

type BlockMenuState =
  { opened :: Maybe RowId
  , open :: RowId -> Effect Unit
  , show :: RowId -> Effect Unit
  , close :: Effect Unit
  , forget :: Effect Unit
  }

newtype UseBlockMenuState hooks = UseBlockMenuState (UseEffect (Maybe RowId) (UseRef (Maybe Return) (UseState (Maybe RowId) hooks)))

derive instance Newtype (UseBlockMenuState hooks) _

useBlockMenuState :: Input -> Hook UseBlockMenuState BlockMenuState
useBlockMenuState { caret, area, outline, backTo } = coerceHook React.do
  opened /\ setOpened <- useState' (Nothing :: Maybe RowId)
  returning <- useRef (Nothing :: Maybe Return)
  let
    goBack = do
      target <- readRef returning
      writeRef returning Nothing
      maybe (focusAt outline 0) backTo target

    close = setOpened Nothing *> goBack

    open id = do
      writing <- case caret of
        Just at | at.id == id -> Just <<< { id, range: _ } <$> selectionIn (area id)
        _ -> pure Nothing
      writeRef returning writing
      setOpened (Just id)

  useEffect opened do
    if opened == Nothing then pure (pure unit)
    else do
      focusAt "block-menu" 0
      focusAt "block-search" 0
      liftIntoView "block-menu"
      onEscape close

  pure
    { opened
    , open
    , show: setOpened <<< Just
    , close
    , forget: writeRef returning Nothing
    }
