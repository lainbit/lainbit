module Lainbit.Dom.Day
  ( pageTitle
  , journalDay
  , monthTitle
  , weekday
  , lastDays
  , hour
  , spell
  ) where

import Prelude

import Data.Array as Array
import Data.Array.NonEmpty as NonEmpty
import Data.Int as Int
import Data.JSDate (JSDate)
import Data.JSDate as JSDate
import Data.Maybe (Maybe(..), maybe)
import Data.String (Pattern(..), Replacement(..), replace, toUpper)
import Data.String.CodeUnits (drop, take)
import Data.String.Regex (Regex, match)
import Data.String.Regex.Flags (noFlags)
import Data.String.Regex.Unsafe (unsafeRegex)
import Data.Traversable (traverse)
import Effect (Effect)
import Effect.Unsafe (unsafePerformEffect)
import Lainbit.Language as Language
import Lainbit.Browser (call, thing)
import Lainbit.Exam.Days (fromIso, toIso)

type Parts = { year :: Int, month :: Int, date :: Int }

partsOf :: String -> Maybe Parts
partsOf name = do
  found <- match iso name
  numbers <- traverse (_ >>= Int.fromString) (NonEmpty.tail found)
  case numbers of
    [ year, month, date ] -> Just { year, month, date }
    _ -> Nothing

iso :: Regex
iso = unsafeRegex "^(\\d{4})-(\\d{2})-(\\d{2})$" noFlags

dateOf :: String -> Maybe JSDate
dateOf name = partsOf name <#> \{ year, month, date } -> unsafePerformEffect $ JSDate.jsdateLocal
  { year: Int.toNumber year, month: Int.toNumber (month - 1), day: Int.toNumber date, hour: 0.0, minute: 0.0, second: 0.0, millisecond: 0.0 }

spoken :: forall options. { | options } -> JSDate -> String
spoken options date = unsafePerformEffect (call "toLocaleDateString" [ thing Language.tag, thing options ] (thing date))

pageTitle :: String -> String
pageTitle name = maybe name (capital <<< spoken { weekday: "long", day: "numeric", month: "long" }) (dateOf name)

monthTitle :: String -> String
monthTitle name = maybe name (capital <<< spoken { month: "long", year: "numeric" }) (dateOf name)

capital :: String -> String
capital label = toUpper (take 1 label) <> drop 1 label

journalDay :: String -> Maybe String
journalDay name = show <<< _.date <$> partsOf name

weekday :: String -> String
weekday name = maybe "" (replace (Pattern ".") (Replacement "") <<< spoken { weekday: "short" }) (dateOf name)

lastDays :: Int -> String -> Array String
lastDays count today = maybe [] (\day -> map toIso (Array.range (day - count + 1) day)) (fromIso today)

hour :: Effect Int
hour = Int.floor <$> (JSDate.now >>= JSDate.getHours)

spell :: forall options. { | options } -> String -> String
spell options name = maybe name (spoken options) (dateOf name)
