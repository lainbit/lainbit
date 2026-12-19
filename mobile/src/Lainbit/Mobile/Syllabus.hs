module Lainbit.Mobile.Syllabus
  ( Syllabus (..)
  , Step (..)
  , untouched
  , turned
  ) where

import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import Lainbit.Notes (PageName)
import Lainbit.Roadmap (Slug)

data Syllabus = Syllabus
  { parts :: Map (Slug, Text) Bool
  , whole :: Set (Slug, Text)
  , items :: Set PageName
  , hasTip :: Bool
  }
  deriving stock (Show, Eq)

data Step
  = Unfold Slug Text Bool
  | Lengthen Slug Text
  | Annotate PageName
  | HideTip
  deriving stock (Show, Eq)

untouched :: Syllabus
untouched = Syllabus {parts = Map.empty, whole = Set.empty, items = Set.empty, hasTip = True}

turned :: Step -> Syllabus -> Syllabus
turned step syllabus = case step of
  Unfold slug part isOpen -> syllabus {parts = Map.insert (slug, part) isOpen syllabus.parts}
  Lengthen slug part -> syllabus {whole = flipped (slug, part) syllabus.whole}
  Annotate item -> syllabus {items = flipped item syllabus.items}
  HideTip -> syllabus {hasTip = False}

flipped :: Ord a => a -> Set a -> Set a
flipped item chosen =
  if Set.member item chosen then Set.delete item chosen else Set.insert item chosen
