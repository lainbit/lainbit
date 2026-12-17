module Lainbit.Remind (Remind, load, keep, calendar) where

import Prelude

import Data.Maybe (Maybe)
import Data.String (joinWith, replaceAll, Pattern(..), Replacement(..))
import Effect (Effect)
import Lainbit.Storage (Key)
import Lainbit.Storage as Store

type Remind = { hour :: Int }

storageKey :: Key Remind
storageKey = Store.key "lainbit.reviewReminder"

load :: Effect (Maybe Remind)
load = Store.read storageKey

keep :: Remind -> Effect Unit
keep = Store.write storageKey

type Event = { day :: String, hour :: Int, title :: String, text :: String, address :: String }

calendar :: Event -> String
calendar { day, hour, title, text, address } = joinWith "\r\n"
  [ "BEGIN:VCALENDAR"
  , "VERSION:2.0"
  , "PRODID:-//lainbit//review//EN"
  , "CALSCALE:GREGORIAN"
  , "BEGIN:VEVENT"
  , "UID:review-reminder@lainbit.com"
  , "DTSTAMP:" <> date <> "T000000Z"
  , "DTSTART:" <> date <> "T" <> padded hour <> "0000"
  , "DURATION:PT15M"
  , "RRULE:FREQ=DAILY"
  , "SUMMARY:" <> escaped title
  , "DESCRIPTION:" <> escaped text
  , "URL:" <> address
  , "BEGIN:VALARM"
  , "ACTION:DISPLAY"
  , "DESCRIPTION:" <> escaped title
  , "TRIGGER:PT0M"
  , "END:VALARM"
  , "END:VEVENT"
  , "END:VCALENDAR"
  , ""
  ]
  where
  date = replaceAll (Pattern "-") (Replacement "") day
  padded number = (if number < 10 then "0" else "") <> show number
  escaped = replaceAll (Pattern ";") (Replacement "\\;") <<< replaceAll (Pattern ",") (Replacement "\\,") <<< replaceAll (Pattern "\\") (Replacement "\\\\")
