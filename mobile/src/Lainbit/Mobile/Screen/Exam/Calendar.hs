module Lainbit.Mobile.Screen.Exam.Calendar
  ( Calendar (..)
  , calendar
  ) where

import Data.Text qualified as T
import Data.Time.Calendar
  ( Day
  , addDays
  , addGregorianMonthsClip
  , dayOfWeek
  , fromGregorian
  , toGregorian
  )
import Lainbit.Calendar
import Lainbit.Mobile.Look
import Lainbit.Mobile.Pieces (gridOf)
import Lainbit.Mobile.Tokens
import Native.View

data Calendar msg = Calendar
  { hue :: Tone
  , today :: Day
  , month :: Day
  , chosen :: Maybe Day
  , turn :: Day -> msg
  , choose :: Day -> msg
  }

calendar :: Calendar msg -> View msg
calendar shown =
  column
    [keyed "calendar", limit 380, gap 6]
    [ row
        [keyed "head"]
        [ turning "chevron-left" (-1)
        , label
            ([keyed "month", grow, centered, ink foreground] <> body 700 16)
            (monthYearOf first)
        , turning "chevron-right" 1
        ]
    , gridOf 7 2 2 (map weekday [6, 0, 1, 2, 3, 4, 5] <> map blankDay [1 .. skipped] <> map dayCell days)
    ]
  where
    (year, month, _) = toGregorian shown.month
    first = fromGregorian year month 1
    days = takeWhile (< addGregorianMonthsClip 1 first) (iterate (addDays 1) first)
    skipped = fromEnum (dayOfWeek first) `mod` 7
    turning shape step =
      stack
        [keyed shape, width 44, height 44, onTap (shown.turn (addGregorianMonthsClip step first))]
        [icon shape 20 foreground [keyed "icon", place Middle Middle]]
    weekday index =
      label
        ([keyed ("weekday-" <> number index), grow, centered, ink muted, padding 4 0 4 0] <> body 400 13)
        (T.toLower (T.take 3 (T.concat (take 1 (drop index weekdayNames)))))
    blankDay :: Int -> View msg
    blankDay index = column [keyed ("blank-" <> number index), grow, height 44] []
    dayCell day =
      stack
        ( [ keyed (nameOf day)
          , grow
          , height 44
          , corner radius.control
          , onTap (shown.choose day)
          ]
            <> [fill shown.hue.tone | isChosen day]
            <> [stroke 2 line | day == shown.today, not (isChosen day)]
        )
        [label ([keyed "date", hug, place Middle Middle] <> dateLook day) (number (numberOf day))]
    isChosen day = shown.chosen == Just day
    dateLook day
      | isChosen day = [ink darkInk] <> body 600 16
      | day < shown.today = [ink muted] <> body 400 16
      | otherwise = [ink foreground] <> body 600 16
