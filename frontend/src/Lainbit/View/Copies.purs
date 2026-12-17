module Lainbit.View.Copies (Props, copies, copyRow) where

import Prelude

import Data.Maybe (Maybe(..), fromMaybe, maybe)
import Effect (Effect)
import Lainbit.Art (art)
import Lainbit.Copy.Save (Latest)
import Lainbit.Exam.Days as Days
import Lainbit.View.Icon as Icon
import Lainbit.Words.Copy (words)
import React.Basic (JSX, empty, fragment)
import React.Basic.DOM as R
import React.Basic.Events (handler_)

type Props =
  { today :: Int
  , latest :: Maybe Latest
  , file :: Maybe String
  , save :: Effect Unit
  , bring :: Effect Unit
  }

copies :: { folder :: JSX, saving :: Boolean } -> Props -> JSX
copies { folder, saving } { today, latest, file, save, bring } = R.div
  { className: "own-notes"
  , children:
      [ R.div
          { className: "own-notes-scene"
          , children:
              [ art "parcel"
              , R.p { className: "own-notes-when", role: "status", children: [ status ] }
              ]
          }
      , if saving then empty else R.p_ (map R.text words.onlyHere)
      , R.button
          { type: "button"
          , className: "primary"
          , onClick: handler_ save
          , children: [ Icon.down, R.text words.download ]
          }
      , hint words.downloadHint
      , folder
      , R.button { type: "button", onClick: handler_ bring, children: [ R.text words.bring ] }
      , hint [ words.bringHint ]
      ]
  }
  where
  hint sentences = R.p { className: "own-notes-hint", children: map R.text sentences }

  status = case file, latest of
    Just name, _ -> R.span_
      [ R.strong_ [ R.text words.ready ]
      , R.text words.lookFor
      , R.b_ [ R.text name ]
      , R.text words.inDownloads
      ]
    _, Just at -> R.span_ [ R.text words.latest, R.strong_ [ R.text (moment at) ] ]
    _, Nothing -> R.text words.never

  moment { day, time } = case Days.fromIso day of
    Just found | today - found <= 0 -> words.todayAt time
    _ -> since today day

copyRow :: Maybe JSX -> Props -> JSX
copyRow note { today, latest, file, save } = fragment
  [ fromMaybe
      ( R.div
          { className: "local-only"
          , children:
              [ R.strong_ [ R.text words.localOnly.title ]
              , R.p_ [ R.text words.localOnly.detail ]
              ]
          }
      )
      note
  , R.button
      { type: "button"
      , className: "copy-row"
      , title: words.rowTitle
      , onClick: handler_ save
      , children:
          [ R.span { className: "exam-mark is-parcel" }
          , R.span { className: "tree-name", children: [ R.text words.rowLabel ] }
          , case file of
              Just _ -> fresh
              Nothing -> maybe empty age latest
          ]
      }
  ]
  where
  fresh = R.span
    { className: "copy-when is-fresh"
    , role: "status"
    , children: [ Icon.check, R.text words.done ]
    }
  age { day } = R.span { className: "copy-when", children: [ R.text (since today day) ] }

since :: Int -> String -> String
since today = maybe "" (ago <<< (today - _)) <<< Days.fromIso
  where
  ago days
    | days <= 0 = words.today
    | days == 1 = words.yesterday
    | days < 60 = words.daysAgo days
    | otherwise = words.monthsAgo (days / 30)
