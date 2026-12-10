module Lainbit.History
  ( History
  , start
  , record
  , replaceCurrent
  , undo
  , redo
  ) where

import Prelude

import Data.Array as Array
import Data.Maybe (Maybe)

type History a = { past :: Array a, current :: a, future :: Array a }

start :: forall a. a -> History a
start current = { past: [], current, future: [] }

record :: forall a. a -> History a -> History a
record next h =
  { past: Array.takeEnd 200 (Array.snoc h.past h.current), current: next, future: [] }

replaceCurrent :: forall a. a -> History a -> History a
replaceCurrent next h = h { current = next, future = [] }

undo :: forall a. History a -> Maybe (History a)
undo h = do
  { init, last } <- Array.unsnoc h.past
  pure { past: init, current: last, future: Array.cons h.current h.future }

redo :: forall a. History a -> Maybe (History a)
redo h = do
  { head, tail } <- Array.uncons h.future
  pure { past: Array.snoc h.past h.current, current: head, future: tail }
