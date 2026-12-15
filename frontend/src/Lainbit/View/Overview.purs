module Lainbit.View.Overview (mkOverview) where

import Prelude

import Data.Array as Array
import Data.Foldable (maximum, sum)
import Data.Int as Int
import Data.Maybe (Maybe(..), fromMaybe, maybe)
import Data.String.CodeUnits as String
import Effect (Effect)
import Foreign.Object as Object
import Lainbit.Api as Api
import Lainbit.Art (art, edge)
import Lainbit.Exam (Plan, hitsOf, isMarked, percentOf, scoreOf)
import Lainbit.Exam.Questions (Answers, loadAnswers, scores)
import Lainbit.Look as Look
import Lainbit.Route (Corner(..), Route(..), href)
import Lainbit.Types (Course(..), DayCount, Deck, Stats, Topic, Track, courseName)
import Lainbit.Words.Study (words)
import React.Basic (JSX, empty)
import React.Basic.DOM as R
import React.Basic.Hooks (Component, component, useEffectOnce, useState', (/\))
import React.Basic.Hooks as React

type Props =
  { onError :: String -> Effect Unit
  , studies :: Course -> Boolean
  , exam :: Plan
  , topics :: Array Topic
  }

mkOverview :: Component Props
mkOverview = component "Overview" \{ onError, studies, exam, topics } -> React.do
  loaded /\ setLoaded <- useState' Nothing
  answers /\ setAnswers <- useState' Nothing

  useEffectOnce do
    Api.run onError Api.stats (setLoaded <<< Just)
    when (studies Enem) (loadAnswers >>= setAnswers <<< Just)
    pure (pure unit)

  pure case loaded of
    Nothing -> R.p { className: "muted", children: [ R.text words.loading ] }
    Just stats -> view { studies, exam, topics, answers: fromMaybe Object.empty answers } stats

type Seen = { studies :: Course -> Boolean, exam :: Plan, topics :: Array Topic, answers :: Answers }

view :: Seen -> Stats -> JSX
view seen stats = R.div
  { className: "progress overview"
  , children:
      [ R.header
          { className: "cover tone-orange"
          , children:
              [ edge
              , art "flame"
              , R.h1_ [ R.text (words.overview.streak stats.streak) ]
              , R.p_ [ R.text (words.overview.level stats.level (stats.levelEnd - stats.xp)) ]
              , R.div
                  { className: "level-bar"
                  , role: "img"
                  , title: show stats.xp <> " XP"
                  , children: [ R.span { style: R.css { width: show (levelShare stats) <> "%" } } ]
                  }
              ]
          }
      , weekView stats.heatmap
      , R.div
          { className: "stat-cards"
          , children:
              [ tile (show stats.reviews) words.overview.reviews ""
              , tile (show stats.dueCards) words.overview.due ""
              , tile (show stats.learning) words.overview.learning ""
              , tile (show stats.learned) words.overview.learned ""
              ]
          }
      , case stats.deck of
          Just deck | deck.total > 0 -> deckView deck
          _ -> empty
      , if seen.studies Enem then examView seen else empty
      , calendar stats.heatmap
      , courseTracks Enem
      , courseTracks Computing
      ]
  }
  where
  courseTracks course
    | not (seen.studies course) = empty
    | otherwise = R.section
        { className: "course"
        , children: [ R.h2_ [ R.text (courseName course) ] ] <> map trackRow (Array.filter (\t -> t.course == course) stats.tracks)
        }

section :: String -> String -> Array JSX -> JSX
section title lead children = R.section
  { className: "overview-part"
  , children:
      [ R.div
          { className: "overview-head"
          , children: [ R.h2_ [ R.text title ], if lead == "" then empty else R.p { className: "muted", children: [ R.text lead ] } ]
          }
      ]
        <> children
  }

weekView :: Array DayCount -> JSX
weekView days = section words.overview.week ""
  [ R.div
      { className: "stat-cards is-pair"
      , children:
          [ tile (words.overview.ofSeven (studied recent)) words.overview.weekDays (words.overview.versus (studied recent - studied before))
          , tile (show (acts recent)) words.overview.weekActs (words.overview.versus (acts recent - acts before))
          ]
      }
  ]
  where
  total = Array.length days
  recent = Array.drop (total - 7) days
  before = Array.slice (total - 14) (total - 7) days
  studied = Array.length <<< Array.filter (\d -> d.count > 0)
  acts = sum <<< map _.count

deckView :: Deck -> JSX
deckView deck = section words.overview.memory words.overview.memoryLead
  [ R.div
      { className: "memory-grid"
      , children:
          [ R.div
              { className: "memory-card"
              , children: retention <> [ stages, R.p { className: "muted lapses", children: [ R.text (words.overview.lapses deck.lapses) ] } ]
              }
          , R.div
              { className: "memory-card"
              , children: [ R.h3_ [ R.text words.overview.forecast ], forecast deck.forecast ]
              }
          ]
      }
  ]
  where
  retention = case deck.retention of
    Just share ->
      [ R.div
          { className: "retention"
          , children: [ R.strong_ [ R.text (show share <> "%") ], R.span_ [ R.text words.overview.retention ] ]
          }
      , R.p { className: "muted", children: [ R.text words.overview.retentionNote ] }
      ]
    Nothing -> [ R.p { className: "muted", children: [ R.text words.overview.noRetention ] } ]
  stages = R.div
    { className: "stages"
    , children:
        [ R.div
            { className: "stage-bar"
            , role: "img"
            , title: Array.intercalate ", " (map (\s -> s.label <> " " <> show s.amount) parts)
            , children: map (\s -> R.span { className: "stage " <> s.kind, style: R.css { flexGrow: s.amount }, title: s.label <> ": " <> show s.amount }) (Array.filter (\s -> s.amount > 0) parts)
            }
        , R.ul
            { className: "stage-legend"
            , children: map (\s -> R.li_ [ R.span { className: "stage-dot " <> s.kind }, R.span_ [ R.text s.label ], R.strong_ [ R.text (show s.amount) ] ]) parts
            }
        ]
    }
  parts =
    [ { kind: "is-unseen", label: words.overview.unseen, amount: deck.unseen }
    , { kind: "is-young", label: words.overview.young, amount: deck.young }
    , { kind: "is-mature", label: words.overview.mature, amount: deck.mature }
    ]

forecast :: Array Int -> JSX
forecast counts = R.div
  { className: "forecast"
  , children:
      [ R.div
          { className: "forecast-bars"
          , role: "img"
          , title: Array.intercalate ", " (Array.mapWithIndex (\offset amount -> words.overview.cardsOn (dayName offset) amount) counts)
          , children: Array.mapWithIndex bar counts
          }
      , R.div
          { className: "forecast-axis"
          , children: [ R.span_ [ R.text words.overview.today ], R.span_ [ R.text (dayName (Array.length counts - 1)) ] ]
          }
      ]
  }
  where
  highest = max 1 (fromMaybe 0 (maximum counts))
  bar offset amount = R.div
    { className: "forecast-slot" <> if offset == 0 then " is-today" else ""
    , title: words.overview.cardsOn (dayName offset) amount
    , children:
        [ if amount > 0 then R.span { className: "forecast-value", children: [ R.text (show amount) ] } else empty
        , R.span { className: "forecast-bar", style: R.css { height: show (if amount == 0 then 0 else max 4 (amount * 100 / highest)) <> "%" } }
        ]
    }
  dayName offset = if offset == 0 then words.overview.today else words.overview.inDays offset

examView :: Seen -> JSX
examView { exam, topics, answers } = section words.overview.exam ""
  [ R.div
      { className: "stat-cards"
      , children:
          [ tile (show (Array.length done)) words.overview.answered ""
          , tile (if Array.null done then "–" else show (right * 100 / Array.length done) <> "%") words.overview.hitRate ""
          , tile (maybe "–" mockScore latestMock) words.overview.lastMock ""
          , tile (if Array.null marked then "–" else show (sum (map (sum <<< _.marks) marked) / Array.length marked)) words.overview.essays ""
          ]
      }
  , R.div
      { className: "weak-list"
      , children:
          [ R.h3_ [ R.text words.overview.focusOn ]
          , R.p { className: "muted", children: [ R.text (if Array.null weak then words.overview.noQuestions else words.overview.focusLead) ] }
          , R.ul_ (map weakRow weak)
          ]
      }
  ]
  where
  done = Array.fromFoldable answers
  right = Array.length (Array.filter _.right done)
  marked = Array.filter isMarked exam.essays
  latestMock = Array.last (Array.sortWith _.day (Array.filter (\m -> hitsOf m > 0) exam.mocks))
  mockScore mock = maybe (show (percentOf mock) <> "%") show (scoreOf mock)
  weak = Array.take 3 (Array.filter (\s -> s.total >= 2 && s.right < s.total) (scores answers))
  weakRow s = R.li_
    [ R.a
        { className: "weak-row"
        , href: href (Exam (Questions s.slug))
        , children:
            [ R.span { className: "weak-name", children: [ R.text (maybe s.slug _.title (Array.find (\t -> t.slug == s.slug) topics)) ] }
            , R.span
                { className: "weak-meter"
                , children: [ R.span { style: R.css { width: show (s.right * 100 / s.total) <> "%" } } ]
                }
            , R.span { className: "track-count", children: [ R.text (words.overview.hits s.right s.total) ] }
            ]
        }
    ]

levelShare :: Stats -> Int
levelShare stats
  | stats.levelEnd <= stats.levelStart = 0
  | otherwise = max 0 (min 100 ((stats.xp - stats.levelStart) * 100 / (stats.levelEnd - stats.levelStart)))

tile :: String -> String -> String -> JSX
tile value label note = R.div
  { className: "stat-card"
  , children:
      [ R.strong_ [ R.text value ], R.span_ [ R.text label ] ]
        <> if note == "" then [] else [ R.small_ [ R.text note ] ]
  }

calendar :: Array DayCount -> JSX
calendar days = R.section
  { className: "calendar"
  , children:
      [ R.div
          { className: "calendar-head"
          , children:
              [ R.h2_ [ R.text words.overview.days ]
              , R.span { className: "muted", children: [ R.text (words.overview.studied active) ] }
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
                  , children: map (\name -> R.span_ [ R.text name ]) words.overview.weekdays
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
          , children: [ R.span_ [ R.text words.overview.less ] ] <> map (\heat -> R.span { className: "cell heat-" <> show heat }) [ 0, 1, 2, 3, 4 ] <> [ R.span_ [ R.text words.overview.more ] ]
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
    , title: d.day <> ": " <> words.overview.activity d.count
    }

everyWeek :: Array DayCount -> Array DayCount
everyWeek days = Array.mapMaybe (\week -> Array.index days (week * 7)) (Array.range 0 ((Array.length days - 1) / 7))

monthName :: String -> String
monthName number = fromMaybe "" (Array.index words.overview.months (fromMaybe 12 (Int.fromString number) - 1))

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
