module Lainbit.View.Reminder (reminder) where

import Prelude

import Effect (Effect)
import Foreign.Object as Object
import Lainbit.Art (art)
import Lainbit.Copy.Reminder (Due(..))
import Lainbit.View.Icon as Icon
import Lainbit.Words.Copy (words)
import React.Basic (JSX)
import React.Basic.DOM as R
import React.Basic.Events (handler_)

reminder :: { due :: Due, save :: Effect Unit, later :: Effect Unit } -> JSX
reminder { due, save, later } = R.aside
  { className: "copy-reminder"
  , role: "status"
  , children:
      [ R.div { className: "copy-reminder-art", children: [ art "parcel" ] }
      , R.button
          { type: "button"
          , className: "copy-reminder-close"
          , title: words.reminder.later
          , _aria: Object.singleton "label" words.reminder.later
          , onClick: handler_ later
          , children: [ Icon.close ]
          }
      , R.div
          { className: "copy-reminder-text"
          , children:
              [ R.span { className: "copy-reminder-badge", children: [ R.text badge ] }
              , R.strong_ [ R.text title ]
              , R.p_ [ R.text words.reminder.why ]
              , R.button
                  { type: "button"
                  , className: "primary"
                  , onClick: handler_ save
                  , children: [ Icon.down, R.text words.reminder.save ]
                  }
              ]
          }
      ]
  }
  where
  title = case due of
    Overdue _ -> words.reminder.overdue
    Unsaved -> words.reminder.unsaved

  badge = case due of
    Overdue days -> words.reminder.away days
    Unsaved -> words.reminder.none
