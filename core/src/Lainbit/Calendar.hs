module Lainbit.Calendar
  ( dayOf
  , nameOf
  , titleOf
  , weekdayOf
  , shortWeekdayOf
  , dateOf
  , briefDateOf
  , shortMonthOf
  , monthYearOf
  , monthName
  , weekdayNames
  , numberOf
  , lastDays
  , Sky (..)
  , skyAt
  , greeting
  ) where

import Data.Text (Text)
import Data.Text qualified as T
import Data.Time.Calendar (Day, DayOfWeek (..), addDays, dayOfWeek, toGregorian)
import Data.Time.Format (defaultTimeLocale, parseTimeM)

dayOf :: Text -> Maybe Day
dayOf name
  | T.length name == 10 = parseTimeM False defaultTimeLocale "%Y-%m-%d" (T.unpack name)
  | otherwise = Nothing

nameOf :: Day -> Text
nameOf = T.pack . show

titleOf :: Text -> Text
titleOf name = maybe name dayTitle (dayOf name)
  where
    dayTitle day = weekdayOf day <> suffix (dayOfWeek day) <> ", " <> dateOf day
    suffix weekday
      | weekday `elem` [Saturday, Sunday] = ""
      | otherwise = "-feira"

weekdayOf :: Day -> Text
weekdayOf day = case dayOfWeek day of
  Monday -> "Segunda"
  Tuesday -> "Terça"
  Wednesday -> "Quarta"
  Thursday -> "Quinta"
  Friday -> "Sexta"
  Saturday -> "Sábado"
  Sunday -> "Domingo"

shortWeekdayOf :: Day -> Text
shortWeekdayOf = T.toLower . T.take 3 . weekdayOf

briefDateOf :: Day -> Text
briefDateOf day = T.pack (show (numberOf day)) <> " " <> shortMonthOf day

dateOf :: Day -> Text
dateOf day = T.pack (show (numberOf day)) <> " de " <> monthOf day

numberOf :: Day -> Int
numberOf day = number
  where
    (_, _, number) = toGregorian day

shortMonthOf :: Day -> Text
shortMonthOf = T.take 3 . monthOf

monthYearOf :: Day -> Text
monthYearOf day = monthOf day <> " de " <> T.pack (show year)
  where
    (year, _, _) = toGregorian day

weekdayNames :: [Text]
weekdayNames = ["Segunda", "Terça", "Quarta", "Quinta", "Sexta", "Sábado", "Domingo"]

monthName :: Int -> Text
monthName month = T.concat (take 1 (drop (month - 1) months))

monthOf :: Day -> Text
monthOf day = monthName month
  where
    (_, month, _) = toGregorian day

months :: [Text]
months =
  [ "janeiro"
  , "fevereiro"
  , "março"
  , "abril"
  , "maio"
  , "junho"
  , "julho"
  , "agosto"
  , "setembro"
  , "outubro"
  , "novembro"
  , "dezembro"
  ]

lastDays :: Int -> Day -> [Day]
lastDays count today = [addDays (fromIntegral (negate back)) today | back <- [count - 1, count - 2 .. 0]]

data Sky = Morning | Evening | Night | Late
  deriving stock (Show, Eq)

skyAt :: Int -> Sky
skyAt hour
  | hour < 5 = Late
  | hour < 12 = Morning
  | hour < 18 = Evening
  | hour < 23 = Night
  | otherwise = Late

greeting :: Int -> Text
greeting hour
  | hour < 5 = "Ainda por aqui?"
  | otherwise = case skyAt hour of
      Morning -> "Bom dia!"
      Evening -> "Boa tarde!"
      _ -> "Boa noite!"
