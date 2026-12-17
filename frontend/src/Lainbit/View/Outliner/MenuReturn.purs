module Lainbit.View.Outliner.MenuReturn
  ( BlockMenu
  , Return
  , UseBlockMenu(..)
  , useBlockMenu
  ) where

import Prelude

import Data.Maybe (Maybe(..), maybe)
import Data.Newtype (class Newtype)
import Effect (Effect)
import Lainbit.Dom (Range, focusAt, liftIntoView, onEscape, selectionIn)
import Lainbit.Outline (RowId)
import Lainbit.View.Outliner.Ids (blockId, outlineId)
import Lainbit.View.Outliner.Session (Session)
import React.Basic.Hooks (Hook, UseEffect, UseRef, UseState, coerceHook, readRef, useEffect, useRef, useState', writeRef, (/\))
import React.Basic.Hooks as React

type Return = { id :: RowId, range :: Range }

type BlockMenu =
  { opened :: Maybe RowId
  , open :: RowId -> Effect Unit
  , show :: RowId -> Effect Unit
  , close :: Effect Unit
  , forget :: Effect Unit
  }

newtype UseBlockMenu hooks = UseBlockMenu (UseEffect (Maybe RowId) (UseRef (Maybe Return) (UseState (Maybe RowId) hooks)))

derive instance Newtype (UseBlockMenu hooks) _

useBlockMenu :: Session -> Hook UseBlockMenu BlockMenu
useBlockMenu { name, cursor } = coerceHook React.do
  opened /\ setOpened <- useState' (Nothing :: Maybe RowId)
  returning <- useRef (Nothing :: Maybe Return)
  let
    goBack = do
      target <- readRef returning
      writeRef returning Nothing
      maybe (focusAt (outlineId name) 0) cursor.backTo target

    close = setOpened Nothing *> goBack

    open id = do
      writing <- case cursor.focus.caret of
        Just at | at.id == id -> Just <<< { id, range: _ } <$> selectionIn (blockId name id)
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
