module Lainbit.Mobile.Copying
  ( Copying (..)
  , Kept
  , Step (..)
  , Outcome (..)
  , Due (..)
  , uncopied
  , due
  , snoozed
  , keptOf
  , recalling
  ) where

import Control.Monad (guard)
import Data.Text (Text)
import Data.Time.Calendar (Day, addDays, diffDays)

data Copying = Copying
  { since :: Day
  , quietUntil :: Maybe Day
  , latest :: Maybe (Day, Text)
  , reminder :: Maybe Int
  , hour :: Int
  , outcome :: Maybe Outcome
  }
  deriving stock (Show, Eq)

type Kept = (Day, Maybe Day, Maybe (Day, Text), Maybe Int)

data Outcome = Saved Text | Unsaved | Brought | Refused Text
  deriving stock (Show, Eq)

data Step
  = Save
  | Bring
  | Later
  | At Int
  | Remind
  | Forget
  deriving stock (Show, Eq)

data Due = Overdue Int | Never
  deriving stock (Show, Eq)

uncopied :: Day -> Copying
uncopied since =
  Copying
    { since
    , quietUntil = Nothing
    , latest = Nothing
    , reminder = Nothing
    , hour = 19
    , outcome = Nothing
    }

keptOf :: Copying -> Kept
keptOf copying = (copying.since, copying.quietUntil, copying.latest, copying.reminder)

recalling :: Kept -> Copying
recalling (since, quietUntil, latest, reminder) = (uncopied since) {quietUntil, latest, reminder}

due :: Day -> Copying -> Maybe Due
due today copying = do
  guard (maybe True (<= today) copying.quietUntil)
  case copying.latest of
    Just (day, _) -> let away = daysFrom day in Overdue away <$ guard (away >= 7)
    Nothing -> Never <$ guard (daysFrom copying.since >= 3)
  where
    daysFrom day = fromIntegral (diffDays today day) :: Int

snoozed :: Day -> Copying -> Copying
snoozed today copying = copying {quietUntil = Just (addDays 3 today)}
