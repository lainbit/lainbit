module Lainbit.Copy.Reminder (Reminder, Due(..), load, due, snooze) where

import Prelude

import Data.Maybe (Maybe(..), fromMaybe, maybe)
import Effect (Effect)
import Lainbit.Copy.Save (Latest)
import Lainbit.Exam.Days as Days
import Lainbit.Storage (Key)
import Lainbit.Storage as Store

type Reminder = { since :: String, snoozed :: Maybe String }

data Due = Overdue Int | Unsaved

savedEvery :: Int
savedEvery = 7

firstAfter :: Int
firstAfter = 3

quietFor :: Int
quietFor = 3

load :: String -> Effect Reminder
load today = Store.read storageKey >>= case _ of
  Just found -> pure found
  Nothing -> do
    let fresh = { since: today, snoozed: Nothing }
    Store.write storageKey fresh
    pure fresh

due :: Int -> Maybe Latest -> Reminder -> Maybe Due
due today latest reminder
  | maybe false (_ > today) (reminder.snoozed >>= Days.fromIso) = Nothing
  | otherwise = case latest of
      Just { day } ->
        let
          age = today - fromMaybe today (Days.fromIso day)
        in
          if age >= savedEvery then Just (Overdue age) else Nothing
      Nothing ->
        if today - fromMaybe today (Days.fromIso reminder.since) >= firstAfter then Just Unsaved else Nothing

snooze :: Int -> Reminder -> Effect Reminder
snooze today reminder = do
  let quiet = reminder { snoozed = Just (Days.toIso (today + quietFor)) }
  Store.write storageKey quiet
  pure quiet

storageKey :: Key Reminder
storageKey = Store.key "lainbit.copyReminder"
