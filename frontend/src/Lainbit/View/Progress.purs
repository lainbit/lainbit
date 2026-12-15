module Lainbit.View.Progress (mkProgress) where

import Prelude

import Data.Array as Array
import Data.Int as Int
import Data.Maybe (Maybe(..), fromMaybe)
import Data.String.CodeUnits as String
import Effect (Effect)
import Lainbit.Api as Api
import Lainbit.Art (art, edge)
import Lainbit.Look as Look
import Lainbit.Types (Course(..), DayCount, Stats, Track, courseName)
import React.Basic (JSX)
import React.Basic.DOM as R
import React.Basic.Hooks (Component, component, useEffectOnce, useState', (/\))
import React.Basic.Hooks as React
import Lainbit.Words.Study (words)

mkProgress :: Component { onError :: String -> Effect Unit }
mkProgress = component "Progress" \{ onError } -> React.do
  loaded /\ setLoaded <- useState' Nothing

  useEffectOnce do
    Api.run onError Api.stats (setLoaded <<< Just)
    pure (pure unit)

  pure case loaded of
    Nothing -> R.p { className: "muted", children: [ R.text words.loading ] }
    Just stats -> view stats

view :: Stats -> JSX
view stats = R.div
  { className: "progress"
  , children:
      [ R.header
          { className: "cover tone-orange"
          , children:
              [ edge
              , art "flame"
              , R.h1_ [ R.text (words.progress.streak stats.streak) ]
              , R.p_ [ R.text (words.progress.level stats.level (stats.levelEnd - stats.xp)) ]
              , R.div
                  { className: "level-bar"
                  , role: "img"
                  , title: show stats.xp <> " XP"
                  , children: [ R.span { style: R.css { width: show (levelShare stats) <> "%" } } ]
                  }
              ]
          }
      , R.div
          { className: "stat-cards"
          , children:
              [ statCard words.progress.reviews stats.reviews
              , statCard words.progress.due stats.dueCards
              , statCard words.progress.learning stats.learning
              , statCard words.progress.learned stats.learned
              ]
          }
      , calendar stats.heatmap
      , courseTracks Enem
      , courseTracks Computing
      ]
  }
  where
  courseTracks course = R.section
    { className: "course"
    , children: [ R.h2_ [ R.text (courseName course) ] ] <> map trackRow (Array.filter (\t -> t.course == course) stats.tracks)
    }

levelShare :: Stats -> Int
levelShare stats
  | stats.levelEnd <= stats.levelStart = 0
  | otherwise = max 0 (min 100 ((stats.xp - stats.levelStart) * 100 / (stats.levelEnd - stats.levelStart)))

statCard :: String -> Int -> JSX
statCard label value = R.div
  { className: "stat-card"
  , children: [ R.strong_ [ R.text (show value) ], R.span_ [ R.text label ] ]
  }

calendar :: Array DayCount -> JSX
calendar days = R.section
  { className: "calendar"
  , children:
      [ R.div
          { className: "calendar-head"
          , children:
              [ R.h2_ [ R.text words.progress.days ]
              , R.span { className: "muted", children: [ R.text (words.progress.studied active) ] }
              ]
          }
      , R.div
          { className: "calendar-body"
          , style: R.css { "--weeks": Array.length (everyWeek days) }
          , children:
              [ R.div
                  { className: "calendar-wrap"
                  , children:
              [ R.div
                  { className: "weekdays"
                  , children: map (\name -> R.span_ [ R.text name ]) words.progress.weekdays
                  }
              , R.div
                  { className: "calendar-grid"
                  , children:
                      [ R.div { className: "months", children: map month weeks }
                      , R.div { className: "heatmap", children: Array.mapWithIndex cell days }
                      ]
                  }
              ]
                  }
              ]
          }
      , R.div
          { className: "legend"
          , children: [ R.span_ [ R.text words.progress.less ] ] <> map (\heat -> R.span { className: "cell heat-" <> show heat }) [ 0, 1, 2, 3, 4 ] <> [ R.span_ [ R.text words.progress.more ] ]
          }
      ]
  }
  where
  active = Array.length (Array.filter (\d -> d.count > 0) days)
  weeks = Array.mapWithIndex (\index d -> { index, d }) (everyWeek days)
  month { index, d } =
    let
      current = String.slice 5 7 d.day
      previous = map (String.slice 5 7 <<< _.day) (Array.index (everyWeek days) (index - 1))
    in
      R.span_ [ R.text (if previous == Just current || index == 0 && String.slice 8 10 d.day > "07" then "" else monthName current) ]
  cell index d = R.div
    { className: "cell heat-" <> show (heatOf d.count) <> if index == Array.length days - 1 then " is-today" else ""
    , title: d.day <> ": " <> words.progress.activity d.count
    }

everyWeek :: Array DayCount -> Array DayCount
everyWeek days = Array.mapMaybe (\week -> Array.index days (week * 7)) (Array.range 0 ((Array.length days - 1) / 7))

monthName :: String -> String
monthName number = fromMaybe "" (Array.index words.progress.months (fromMaybe 12 (Int.fromString number) - 1))

heatOf :: Int -> Int
heatOf count
  | count == 0 = 0
  | count < 3 = 1
  | count < 8 = 2
  | count < 20 = 3
  | otherwise = 4

trackRow :: Track -> JSX
trackRow t = R.div
  { key: t.track
  , className: "track-row " <> (Look.track t.track).tone
  , children:
      [ R.span { className: "track-name", children: [ R.text t.name ] }
      , R.span
          { className: "segments"
          , role: "img"
          , title: count
          , children: map segment (Array.range 1 t.total)
          }
      , R.span { className: "track-count", children: [ R.text count ] }
      ]
  }
  where
  count = words.outOf t.learned t.total
  segment n = R.span { className: if n <= t.learned then "segment is-filled" else "segment", children: [] }
