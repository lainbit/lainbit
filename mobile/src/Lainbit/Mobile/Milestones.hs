module Lainbit.Mobile.Milestones
  ( Milestones (..)
  , Step (..)
  , unopened
  , walked
  , dated
  ) where

import Data.Time.Calendar (Day)
import Lainbit.Dates
import Lainbit.Exam (Plan (..))

data Milestones = Milestones
  { active :: Maybe Slot
  , month :: Day
  , ahead :: Int
  }
  deriving stock (Show, Eq)

data Step
  = Opening Row
  | Folding
  | Turning Day
  | Marking Row Day
  | Warning Row Int
  | Unmarking Row
  deriving stock (Show, Eq)

unopened :: Day -> Milestones
unopened today = Milestones {active = Nothing, month = today, ahead = usualWarning}

walked :: Day -> Step -> Milestones -> Milestones
walked today step milestones = case step of
  Opening row ->
    Milestones
      { active = Just row.slot
      , month = maybe today (.deadline.day) row.found
      , ahead = maybe usualWarning (.deadline.warning) row.found
      }
  Turning month -> milestones {month}
  Warning _ ahead -> milestones {ahead}
  _ -> milestones {active = Nothing}

dated :: Int -> Step -> Plan -> Plan
dated ahead step plan = case step of
  Marking row day
    | isExamDay row -> scheduled row (Just day)
    | Dated number <- row.slot -> changing number (\one -> one {day = day})
    | otherwise -> plan {dates = plan.dates <> [added row day]}
  Warning row days | Dated number <- row.slot -> changing number (\one -> one {warning = days})
  Unmarking row
    | Dated number <- row.slot -> plan {dates = filter ((/= number) . (.number)) plan.dates}
    | otherwise -> scheduled row Nothing
  _ -> plan
  where
    scheduled row date =
      plan {exams = [if one.board == row.board then one {date} else one | one <- plan.exams]}
    changing :: Int -> (Deadline -> Deadline) -> Plan
    changing number change =
      plan {dates = [if one.number == number then change one else one | one <- plan.dates]}
    added :: Row -> Day -> Deadline
    added row day =
      Deadline
        { number = 1 + maximum (0 : map (.number) plan.dates)
        , board = row.board
        , label = row.label
        , stage = row.stage
        , day
        , warning = ahead
        }
