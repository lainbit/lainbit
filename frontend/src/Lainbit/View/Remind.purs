module Lainbit.View.Remind (remind) where

import Prelude

import Data.Array as Array
import Data.Int as Int
import Data.Maybe (Maybe(..), fromMaybe)
import Data.MediaType (MediaType(..))
import Effect.Unsafe (unsafePerformEffect)
import Lainbit.Dom.Files (download)
import Lainbit.Remind (calendar, keep, load)
import Lainbit.Route (todayIso)
import Lainbit.View.Select (Align(..), select)
import Lainbit.Words.Review (words)
import React.Basic (JSX)
import React.Basic.DOM as R
import React.Basic.Events (handler_)
import React.Basic.Hooks (Component, component, useEffectOnce, useState', (/\))
import React.Basic.Hooks as React
import Web.File.Blob as Blob
import Web.HTML (window)
import Web.HTML.Location as Location
import Web.HTML.Window as Window

remind :: JSX
remind = unsafePerformEffect mkRemind unit

mkRemind :: Component Unit
mkRemind = component "Remind" \_ -> React.do
  hour /\ setHour <- useState' 19
  kept /\ setKept <- useState' Nothing
  checked /\ setChecked <- useState' false

  useEffectOnce do
    load >>= \saved -> setKept (map _.hour saved) *> setChecked true
    pure (pure unit)

  let
    add = do
      day <- todayIso
      address <- window >>= Window.location >>= Location.origin
      let text = calendar { day, hour, title: words.remind.event, text: words.remind.eventText, address }
      download words.remind.file (Blob.fromString text (MediaType "text/calendar;charset=utf-8"))
      keep { hour }
      setKept (Just hour)

    hours = map (\h -> { value: show h, label: words.remind.at h, hint: "" }) (Array.range 6 23)

  pure case checked, kept of
    false, _ -> R.div_ []
    true, Just at -> R.p { className: "remind is-set", children: [ R.text (words.remind.set at) ] }
    true, Nothing -> R.section
      { className: "remind"
      , children:
          [ R.div
              { className: "remind-text"
              , children:
                  [ R.strong_ [ R.text words.remind.title ]
                  , R.span_ [ R.text words.remind.hint ]
                  ]
              }
          , R.div
              { className: "remind-actions"
              , children:
                  [ select
                      { id: "remind-hour"
                      , className: "remind-hour"
                      , label: words.remind.hour
                      , align: End
                      , value: show hour
                      , options: hours
                      , onChange: \value -> setHour (fromMaybe hour (Int.fromString value))
                      }
                  , R.button { type: "button", className: "primary", onClick: handler_ add, children: [ R.text words.remind.add ] }
                  ]
              }
          ]
      }
