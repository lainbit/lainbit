module Lainbit.View.Outliner.Drag
  ( Drag
  , UseDrag(..)
  , useDrag
  , spotAt
  ) where

import Prelude

import Data.Foldable (for_)
import Data.Maybe (Maybe(..))
import Data.Newtype (class Newtype)
import Effect (Effect)
import Lainbit.Outline (Place(..), RowId, Span)
import React.Basic.Hooks (Hook, UseState, coerceHook, useState', (/\))
import React.Basic.Hooks as React

type Drag =
  { dragged :: Maybe Span
  , drop :: Maybe Place
  , start :: Span -> Effect Unit
  , over :: Place -> Effect Unit
  , release :: (Span -> Place -> Effect Unit) -> Effect Unit
  , stop :: Effect Unit
  }

newtype UseDrag hooks = UseDrag (UseState (Maybe Place) (UseState (Maybe Span) hooks))

derive instance Newtype (UseDrag hooks) _

useDrag :: Hook UseDrag Drag
useDrag = coerceHook React.do
  dragged /\ setDragged <- useState' (Nothing :: Maybe Span)
  drop /\ setDrop <- useState' (Nothing :: Maybe Place)
  let
    stop = do
      setDragged Nothing
      setDrop Nothing
  pure
    { dragged
    , drop
    , start: setDragged <<< Just
    , over: \spot -> when (dragged /= Nothing && drop /= Just spot) (setDrop (Just spot))
    , release: \move -> do
        for_ dragged \moved -> for_ drop (move moved)
        stop
    , stop
    }

spotAt :: { height :: Number, isOpen :: Boolean } -> RowId -> Place
spotAt { height, isOpen } id
  | height <= 0.5 = Before id
  | isOpen = Inside id
  | otherwise = After id
