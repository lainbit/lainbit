module Lainbit.Dom.Intl (number, decimal, fixed, list, longDay, longMonth, shortWeekday, fullDate, fullDay) where


import Data.JSDate (JSDate)
import Effect.Unsafe (unsafePerformEffect)
import JS.Intl.DateTimeFormat as Dates
import JS.Intl.ListFormat as Lists
import JS.Intl.Locale (Locale)
import JS.Intl.Locale as Locale
import JS.Intl.NumberFormat as Numbers

localeOf :: String -> Locale
localeOf tag = unsafePerformEffect (Locale.new_ tag)

number :: String -> Number -> String
number tag = Numbers.format (unsafePerformEffect (Numbers.new_ [ localeOf tag ]))

decimal :: String -> Number -> String
decimal tag = Numbers.format (unsafePerformEffect (Numbers.new [ localeOf tag ] { maximumFractionDigits: 1 }))

fixed :: String -> Number -> String
fixed tag = Numbers.format (unsafePerformEffect (Numbers.new [ localeOf tag ] { minimumFractionDigits: 2, maximumFractionDigits: 2 }))

list :: String -> Array String -> String
list tag = Lists.format (unsafePerformEffect (Lists.new [ localeOf tag ] { style: "long", type: "conjunction" }))

longDay :: String -> JSDate -> String
longDay tag = Dates.format (unsafePerformEffect (Dates.new [ localeOf tag ] { weekday: "long", day: "numeric", month: "long" }))

longMonth :: String -> JSDate -> String
longMonth tag = Dates.format (unsafePerformEffect (Dates.new [ localeOf tag ] { month: "long", year: "numeric" }))

shortWeekday :: String -> JSDate -> String
shortWeekday tag = Dates.format (unsafePerformEffect (Dates.new [ localeOf tag ] { weekday: "short" }))

fullDate :: String -> JSDate -> String
fullDate tag = Dates.format (unsafePerformEffect (Dates.new [ localeOf tag ] { month: "long", day: "numeric", year: "numeric" }))

fullDay :: String -> JSDate -> String
fullDay tag = Dates.format (unsafePerformEffect (Dates.new [ localeOf tag ] { weekday: "long", month: "long", day: "numeric", year: "numeric" }))
