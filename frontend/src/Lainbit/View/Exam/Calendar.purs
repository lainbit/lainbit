module Lainbit.View.Exam.Calendar (Props, calendar, leaf) where

import Prelude

import Data.Array as Array
import Data.Maybe (Maybe(..))
import Data.String (take)
import Effect (Effect)
import Effect.Unsafe (unsafePerformEffect)
import Foreign.Object as Object
import Lainbit.Exam.Days (Day, fromParts, monthLength, monthName, parts, weekdayName, weekdayOf)
import Lainbit.View.Icon as Icon
import React.Basic (JSX)
import React.Basic.DOM as R
import React.Basic.Events (handler_)
import React.Basic.Hooks (Component, component, useState', (/\))
import React.Basic.Hooks as React

type Props = { today :: Day, chosen :: Maybe Day, start :: Day, choose :: Day -> Effect Unit }

calendar :: Props -> JSX
calendar = unsafePerformEffect mkCalendar

mkCalendar :: Component Props
mkCalendar = component "ExamCalendar" \props -> React.do
  month /\ setMonth <- useState' props.start

  let
    shown = parts month
    first = fromParts shown { date = 1 }
    length = monthLength shown.year shown.month

    turn side title day = R.button
      { type: "button", className: "exam-calendar-turn " <> side, title, onClick: handler_ (setMonth day), children: [ Icon.chevron ] }

    weekday index = R.span { key: "weekday-" <> show index, className: "exam-calendar-weekday", children: [ R.text (take 3 (weekdayName index)) ] }

    dayButton index day = R.button
      { key: show day
      , type: "button"
      , className: "exam-calendar-day"
          <> (if day < props.today then " is-past" else "")
          <> (if day == props.today then " is-today" else "")
          <> (if props.chosen == Just day then " is-chosen" else "")
      , style: if index == 0 then R.css { gridColumnStart: (weekdayOf first + 1) `mod` 7 + 1 } else R.css {}
      , _aria: Object.fromHomogeneous
          { label: show (index + 1) <> " de " <> monthName shown.month <> " de " <> show shown.year
          , pressed: if props.chosen == Just day then "true" else "false"
          }
      , onClick: handler_ (props.choose day)
      , children: [ R.text (show (index + 1)) ]
      }

  pure $ R.div
    { className: "exam-calendar"
    , children:
        [ R.div
            { className: "exam-calendar-head"
            , children:
                [ turn "is-back" "Mês anterior" (first - 1)
                , R.strong { _aria: Object.singleton "live" "polite", children: [ R.text (monthName shown.month <> " de " <> show shown.year) ] }
                , turn "is-next" "Próximo mês" (first + length)
                ]
            }
        , R.div
            { className: "exam-calendar-days"
            , children: map weekday [ 6, 0, 1, 2, 3, 4, 5 ] <> Array.mapWithIndex dayButton (Array.range first (first + length - 1))
            }
        ]
    }

leaf :: Day -> JSX
leaf day = R.span
  { className: "deadline-leaf"
  , children: [ R.span_ [ R.text (take 3 (monthName month)) ], R.strong_ [ R.text (show date) ] ]
  }
  where
  { month, date } = parts day
