module Lainbit.Exam.Days
  ( Day
  , fromIso
  , toIso
  , parts
  , fromParts
  , monthLength
  , weekdayOf
  , weekdayName
  , monthName
  , monthNames
  , spoken
  , brief
  ) where

import Prelude

import Data.Array as Array
import Data.Int as Int
import Data.Maybe (Maybe(..), fromMaybe)
import Data.String (Pattern(..), length, split, take)

type Day = Int

fromIso :: String -> Maybe Day
fromIso text = case map Int.fromString (split (Pattern "-") text) of
  [ Just year, Just month, Just date ]
    | month >= 1 && month <= 12 && date >= 1 && date <= monthLength year month -> Just (fromParts { year, month, date })
  _ -> Nothing

toIso :: Day -> String
toIso day = show year <> "-" <> padded month <> "-" <> padded date
  where
  { year, month, date } = parts day
  padded number = if length (show number) == 1 then "0" <> show number else show number

type Parts = { year :: Int, month :: Int, date :: Int }

fromParts :: Parts -> Day
fromParts { year, month, date } = era * 146097 + dayOfEra - 719468
  where
  shifted = if month <= 2 then year - 1 else year
  era = shifted / 400
  yearOfEra = shifted - era * 400
  dayOfYear = (153 * (if month > 2 then month - 3 else month + 9) + 2) / 5 + date - 1
  dayOfEra = yearOfEra * 365 + yearOfEra / 4 - yearOfEra / 100 + dayOfYear

parts :: Day -> Parts
parts day = { year: if month <= 2 then year + 1 else year, month, date }
  where
  moved = day + 719468
  era = moved / 146097
  dayOfEra = moved - era * 146097
  yearOfEra = (dayOfEra - dayOfEra / 1460 + dayOfEra / 36524 - dayOfEra / 146096) / 365
  year = yearOfEra + era * 400
  dayOfYear = dayOfEra - (365 * yearOfEra + yearOfEra / 4 - yearOfEra / 100)
  slot = (5 * dayOfYear + 2) / 153
  date = dayOfYear - (153 * slot + 2) / 5 + 1
  month = if slot < 10 then slot + 3 else slot - 9

monthLength :: Int -> Int -> Int
monthLength year month
  | month == 2 = if year `mod` 4 == 0 && (year `mod` 100 /= 0 || year `mod` 400 == 0) then 29 else 28
  | Array.elem month [ 4, 6, 9, 11 ] = 30
  | otherwise = 31

weekdayOf :: Day -> Int
weekdayOf day = (day + 3) `mod` 7

weekdayName :: Int -> String
weekdayName index = fromMaybe "" (Array.index [ "Segunda", "Terça", "Quarta", "Quinta", "Sexta", "Sábado", "Domingo" ] index)

monthNames :: Array String
monthNames =
  [ "janeiro", "fevereiro", "março", "abril", "maio", "junho", "julho", "agosto", "setembro", "outubro", "novembro", "dezembro" ]

monthName :: Int -> String
monthName month = fromMaybe "" (Array.index monthNames (month - 1))

spoken :: Day -> String
spoken day = show date <> " de " <> monthName month
  where
  { month, date } = parts day

brief :: Day -> String
brief day = show date <> " " <> take 3 (monthName month)
  where
  { month, date } = parts day
