module Lainbit.Mobile.Planning
  ( Planning (..)
  , Step (..)
  , unplanned
  , arranged
  , noticed
  ) where

import Data.List (find)
import Data.Maybe (fromMaybe)
import Data.Time.Calendar (Day, fromGregorian, toGregorian)
import Lainbit.Exam (Board, Change (..), Chosen (..), Plan (..))

data Planning = Planning
  { opened :: Maybe Board
  , month :: Day
  , isCustom :: Maybe Bool
  , isStuck :: Bool
  }
  deriving stock (Show, Eq)

data Step
  = Unfolding Board
  | Folding
  | Turning Day
  | DayByDay
  deriving stock (Show, Eq)

unplanned :: Day -> Planning
unplanned today = Planning {opened = Nothing, month = today, isCustom = Nothing, isStuck = False}

arranged :: Day -> Plan -> Step -> Planning -> Planning
arranged today plan step planning = case step of
  Unfolding board ->
    planning
      { opened = Just board
      , month = fromMaybe (likely today) (find ((== board) . (.board)) plan.exams >>= (.date))
      }
  Folding -> planning {opened = Nothing}
  Turning month -> planning {month}
  DayByDay -> planning {isCustom = Just True}

likely :: Day -> Day
likely today = fromGregorian (if month >= 11 then year + 1 else year) 11 1
  where
    (year, month, _) = toGregorian today

noticed :: Plan -> Change -> Planning -> Planning
noticed plan change planning = case change of
  Enrol board -> planning {opened = Nothing, isStuck = map (.board) plan.exams == [board]}
  Schedule _ _ -> planning {opened = Nothing}
  Rhythm _ -> planning {isCustom = Just False}
  Spend _ _ -> planning {isCustom = Just True}
  _ -> planning
