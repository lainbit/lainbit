module Lainbit.View.Reminder (reminder) where

import Prelude

import Effect (Effect)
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
      , R.div
          { className: "copy-reminder-text"
          , children:
              [ R.span { className: "copy-reminder-tag", children: [ R.text words.reminder.tag ] }
              , R.strong_ [ R.text title ]
              , R.p_ [ R.text detail ]
              , R.div
                  { className: "copy-reminder-actions"
                  , children:
                      [ R.button
                          { type: "button"
                          , className: "primary"
                          , onClick: handler_ save
                          , children: [ Icon.down, R.text words.reminder.save ]
                          }
                      , R.button
                          { type: "button"
                          , className: "copy-reminder-later"
                          , onClick: handler_ later
                          , children: [ R.text words.reminder.later ]
                          }
                      ]
                  }
              ]
          }
      ]
  }
  where
  title = case due of
    Overdue _ -> words.reminder.overdue
    Unsaved -> words.reminder.unsaved

  detail = case due of
    Overdue days -> words.reminder.lastSaved days <> " " <> words.reminder.why
    Unsaved -> words.reminder.why
