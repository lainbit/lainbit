module Lainbit.Editor.Focus
  ( Focus
  , Selection
  , Menu
  , Landing(..)
  , none
  , landed
  , selected
  , extended
  , unselected
  , entered
  , left
  , menuFor
  , menuAt
  , closedMenu
  ) where

import Prelude

import Data.Maybe (Maybe(..), maybe)
import Lainbit.Completion (Match)
import Lainbit.Outline (Caret, RowId)

type Selection = { anchor :: RowId, head :: RowId }

type Menu = { match :: Match, selected :: Int }

type Focus =
  { caret :: Maybe Caret
  , selection :: Maybe Selection
  , menu :: Maybe Menu
  , moves :: Int
  }

data Landing = Stay | Quietly | At Int Int | Shown Int Int | OnFirstLine | OnLastLine

none :: Focus
none = { caret: Nothing, selection: Nothing, menu: Nothing, moves: 0 }

landed :: Caret -> Focus -> Focus
landed caret focus = focus { caret = Just caret, selection = Nothing, menu = Nothing, moves = focus.moves + 1 }

selected :: Selection -> Focus -> Focus
selected selection focus = focus { caret = Nothing, selection = Just selection, menu = Nothing }

extended :: RowId -> Focus -> Focus
extended id focus = selected { anchor, head: id } focus
  where
  anchor = maybe (maybe id _.id focus.caret) _.anchor focus.selection

unselected :: Focus -> Focus
unselected = _ { selection = Nothing }

entered :: RowId -> Focus -> Focus
entered id focus
  | map _.id focus.caret == Just id = focus
  | otherwise = focus { caret = Just { id, offset: 0 } }

left :: RowId -> Focus -> Focus
left id focus
  | map _.id focus.caret == Just id = focus { caret = Nothing }
  | otherwise = focus

menuFor :: Maybe Match -> Focus -> Focus
menuFor match = _ { menu = map { match: _, selected: 0 } match }

menuAt :: Int -> Focus -> Focus
menuAt index focus = focus { menu = map (_ { selected = index }) focus.menu }

closedMenu :: Focus -> Focus
closedMenu = _ { menu = Nothing }
