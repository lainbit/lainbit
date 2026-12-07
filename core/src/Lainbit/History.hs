module Lainbit.History
  ( History (..)
  , start
  , record
  , replaceCurrent
  , undo
  , redo
  ) where

data History a = History
  { past :: [a]
  , current :: a
  , future :: [a]
  }
  deriving stock (Show, Eq)

start :: a -> History a
start value = History [] value []

record :: a -> History a -> History a
record next (History past current _) = History (take 200 (current : past)) next []

replaceCurrent :: a -> History a -> History a
replaceCurrent next (History past _ _) = History past next []

undo :: History a -> Maybe (History a)
undo (History past current future) = case past of
  previous : older -> Just (History older previous (current : future))
  [] -> Nothing

redo :: History a -> Maybe (History a)
redo (History past current future) = case future of
  next : later -> Just (History (current : past) next later)
  [] -> Nothing
