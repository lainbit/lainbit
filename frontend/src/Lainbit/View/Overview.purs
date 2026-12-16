module Lainbit.View.Overview (mkOverview) where

import Prelude

import Data.Array as Array
import Data.Foldable (foldl, maximum, sum)
import Data.Int as Int
import Data.Maybe (Maybe(..), fromMaybe, maybe)
import Data.String.CodeUnits as String
import Data.Tuple (Tuple(..))
import Effect (Effect)
import Foreign.Object as Object
import Lainbit.Api as Api
import Lainbit.Art (art, edge)
import Lainbit.Exam (Origin(..), Plan, finishing, hitsOf, isDone, isMarked, nextExam, percentOf, scoreOf)
import Lainbit.Exam.Days (Day, fromIso, parts, spoken, toIso, weekdayOf)
import Lainbit.Exam.Questions (Answers, loadAnswers, scores)
import Lainbit.Look as Look
import Lainbit.Route (Corner(..), Route(..), href)
import Lainbit.Types (Course(..), DayCount, Deck, Stats, Topic, Track, courseName)
import Lainbit.Words.Study (words)
import React.Basic (JSX, empty)
import React.Basic.DOM as R
import React.Basic.Hooks (Component, component, useEffectOnce, useMemo, useState', (/\))
import React.Basic.Hooks as React

type Props =
  { onError :: String -> Effect Unit
  , studies :: Course -> Boolean
  , exam :: Plan
  , topics :: Array Topic
  , examTopics :: Array Topic
  , day :: Day
  }

type Ending = { day :: Maybe Day, left :: Int }

type Seen =
  { studies :: Course -> Boolean
  , exam :: Plan
  , topics :: Array Topic
  , answers :: Answers
  , examTopics :: Array Topic
  , day :: Day
  , ending :: Maybe Ending
  }

type Weak = { slug :: String, right :: Int, total :: Int }

type Todo = { key :: String, tone :: String, picture :: JSX, title :: String, fact :: String, route :: Route }

mkOverview :: Component Props
mkOverview = component "Overview" \{ onError, studies, exam, topics, examTopics, day } -> React.do
  loaded /\ setLoaded <- useState' Nothing
  answers /\ setAnswers <- useState' Nothing

  useEffectOnce do
    Api.run onError Api.stats (setLoaded <<< Just)
    when (studies Enem) (loadAnswers >>= setAnswers <<< Just)
    pure (pure unit)

  let
    planned = studies Enem && exam.ready
    needs = { planned, day, minutes: exam.minutes, focus: exam.focus, exams: exam.exams, kept: exam.kept, essays: map _.finished exam.essays, mocks: map _.day exam.mocks, done: map (\t -> { status: t.status, goals: map _.done t.goals }) examTopics }

  ending <- useMemo needs \_ -> if planned then Just (finishing day exam examTopics) else Nothing

  pure case loaded of
    Nothing -> R.p { className: "muted", children: [ R.text words.loading ] }
    Just stats -> view { studies, exam, topics, answers: fromMaybe Object.empty answers, examTopics, day, ending } stats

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
      , todoView todos
      , if seen.studies Enem then towardView seen stats else empty
      , weekView stats.heatmap
      , case stats.deck of
          Just deck | deck.total > 0 -> deckView stats deck
          _ -> empty
      , if seen.studies Enem then questionsView seen weak else empty
      , calendar stats.heatmap
      , courseTracks Enem
      , courseTracks Computing
      ]
  }
  where
  weak = weakTopics seen
  todos = todoList seen stats weak

  courseTracks course
    | not (seen.studies course) = empty
    | otherwise =
        let
          tracks = Array.filter (\t -> t.course == course) stats.tracks
        in
          R.section
            { className: "overview-part"
            , children:
                [ R.div
                    { className: "overview-head"
                    , children:
                        [ R.h2_ [ R.text (courseName course) ]
                        , R.span { className: "muted", children: [ R.text (words.outOf (sum (map _.learned tracks)) (sum (map _.total tracks))) ] }
                        ]
                    }
                , R.div { className: "track-list", children: map (trackRow course) tracks }
                ]
            }

todoList :: Seen -> Stats -> Array Weak -> Array Todo
todoList seen stats weak = Array.catMaybes [ cards, plan, next, practice ]
  where
  cards =
    if stats.dueCards > 0 then Just
      { key: "cards", tone: "tone-purple", picture: art "cards", title: words.overview.cardsTitle, fact: words.overview.cardsWaiting stats.dueCards, route: Review }
    else Nothing

  items = case seen.exam.today of
    Just today | today.day == toIso seen.day && seen.studies Enem && seen.exam.ready -> today.items
    _ -> []

  finished = Array.length (Array.filter (isDone seen.day seen.exam seen.examTopics) items)

  plan =
    if not (Array.null items) && finished < Array.length items then Just
      { key: "plan", tone: "tone-orange", picture: art "sheet", title: words.overview.planTitle, fact: words.overview.planDone finished (Array.length items), route: Exam Today }
    else Nothing

  next =
    if Array.null items then map suggestion (Array.find (isStudied <<< trackOf <<< _.slug) stats.next)
    else Nothing

  suggestion s =
    let
      look = Look.track (trackOf s.slug)
    in
      { key: "next", tone: look.tone, picture: look.art, title: words.overview.startTopic s.title, fact: words.overview.nextTitle, route: Topic s.slug }

  practice = map drill (Array.head weak)

  drill w =
    let
      look = Look.track (trackOf w.slug)
    in
      { key: "practice", tone: look.tone, picture: look.art, title: words.overview.practiceTitle (titleOf seen w.slug), fact: words.overview.practiceLine w.right w.total, route: Exam (Questions w.slug) }

  trackOf slug = maybe "" _.track (Array.find (\t -> t.slug == slug) seen.topics)

  isStudied track = maybe false (seen.studies <<< _.course) (Array.find (\t -> t.track == track) stats.tracks)

todoView :: Array Todo -> JSX
todoView todos = section words.overview.todo
  [ if Array.null todos then R.p { className: "muted all-done", children: [ R.text words.overview.allDone ] }
    else R.ul { className: "todo-list", children: map row todos }
  ]
  where
  row todo = R.li
    { key: todo.key
    , children:
        [ R.a
            { className: "todo-row " <> todo.tone
            , href: href todo.route
            , children:
                [ R.span { className: "todo-art", children: [ todo.picture ] }
                , R.span
                    { className: "todo-text"
                    , children: [ R.strong_ [ R.text todo.title ], R.span_ [ R.text todo.fact ] ]
                    }
                ]
            }
        ]
    }

towardView :: Seen -> Stats -> JSX
towardView seen stats = section words.overview.toward
  [ R.div
      { className: "toward"
      , children:
          [ countdown
          , R.div
              { className: "syllabus"
              , children:
                  [ R.div
                      { className: "meter"
                      , role: "img"
                      , title: words.overview.syllabus learned total
                      , children: [ R.span { style: R.css { width: show (share learned total) <> "%" } } ]
                      }
                  , R.span { className: "muted", children: [ R.text (words.overview.syllabus learned total) ] }
                  ]
              }
          ]
      }
  ]
  where
  tracks = Array.filter (\t -> t.course == Enem) stats.tracks
  learned = sum (map _.learned tracks)
  total = sum (map _.total tracks)

  countdown
    | not seen.exam.ready = invite words.overview.noPlan words.overview.makePlan
    | otherwise = case nextExam seen.day seen.exam of
        Nothing -> invite words.overview.noDate words.overview.setDate
        Just exam
          | exam.day == seen.day -> R.p { className: "toward-line", children: [ R.text (words.overview.examToday exam.name) ] }
          | exam.day == seen.day + 1 -> R.p { className: "toward-line", children: [ R.text (words.overview.examTomorrow exam.name) ] }
          | otherwise ->
              let
                left = exam.day - seen.day
              in
                R.div_
                  [ R.p
                      { className: "big-figure"
                      , children:
                          [ R.strong_ [ R.text (show left) ]
                          , R.span_ [ R.text (words.overview.daysLeft left <> " " <> words.overview.untilExam exam.name (dated exam.day)) ]
                          ]
                      }
                  , maybe empty (\line -> R.p { className: "toward-line", children: [ R.text line ] }) pace
                  ]

  pace = seen.ending <#> \ending -> case ending.day of
    Just day
      | day < seen.day -> words.overview.paceDone
      | otherwise -> words.overview.paceBy (dated day)
    Nothing -> if ending.left > 0 then words.overview.paceShort ending.left else words.overview.paceLong

  dated day = spoken day <> if (parts day).year == (parts seen.day).year then "" else " de " <> show (parts day).year

  invite line label = R.div
    { className: "invite"
    , children:
        [ R.p_ [ R.text line ]
        , R.a { className: "button", href: href (Exam Setup), children: [ R.text label ] }
        ]
    }

share :: Int -> Int -> Int
share part whole = if whole <= 0 then 0 else max 0 (min 100 (part * 100 / whole))

section :: String -> Array JSX -> JSX
section title children = R.section
  { className: "overview-part"
  , children: [ R.h2_ [ R.text title ] ] <> children
  }

weekView :: Array DayCount -> JSX
weekView days = section words.overview.week
  [ R.div
      { className: "week-strip"
      , children:
          [ R.ol { className: "strip-days", children: Array.mapWithIndex dayCell recent }
          , R.p
              { className: "big-figure"
              , children:
                  [ R.strong_ [ R.text (words.overview.weekDays (studied recent)) ]
                  , R.span_ [ R.text (words.overview.versus (studied recent - studied before)) ]
                  ]
              }
          ]
      }
  ]
  where
  total = Array.length days
  recent = Array.drop (total - 7) days
  before = Array.slice (total - 14) (total - 7) days
  studied = Array.length <<< Array.filter (\d -> d.count > 0)
  dayCell index d = R.li
    { key: d.day
    , className: "strip-day" <> (if d.count > 0 then " is-done" else "") <> (if index == Array.length recent - 1 then " is-today" else "")
    , title: d.day <> ": " <> words.overview.activity d.count
    , children:
        [ R.span { className: "strip-dot" }
        , R.span { className: "strip-letter", children: [ R.text (letterOf d.day) ] }
        ]
    }
  letterOf iso = maybe "" (\day -> fromMaybe "" (Array.index words.overview.dayLetters (weekdayOf day))) (fromIso iso)

deckView :: Stats -> Deck -> JSX
deckView stats deck = section words.overview.memory
  [ R.div
      { className: "memory"
      , children:
          [ R.div
              { className: "memory-now"
              , children:
                  [ case deck.retention of
                      Just percent -> R.p
                        { className: "big-figure"
                        , children: [ R.strong_ [ R.text (show percent <> "%") ], R.span_ [ R.text words.overview.retention ] ]
                        }
                      Nothing -> R.p { className: "muted", children: [ R.text words.overview.noRetention ] }
                  , stages
                  , R.p { className: "muted", children: [ R.text (words.overview.tally stats.reviews deck.lapses) ] }
                  ]
              }
          , if sum deck.forecast > 0 then R.div { className: "memory-ahead", children: [ R.h3_ [ R.text words.overview.forecast ], forecast deck.forecast ] } else empty
          ]
      }
  ]
  where
  stages = R.div
    { className: "stages"
    , children:
        [ R.div
            { className: "stage-bar"
            , role: "img"
            , title: Array.intercalate ", " (map (\s -> s.label <> " " <> show s.amount) parts')
            , children: map (\s -> R.span { className: "stage " <> s.kind, style: R.css { flexGrow: s.amount }, title: s.label <> ": " <> show s.amount }) (Array.filter (\s -> s.amount > 0) parts')
            }
        , R.ul
            { className: "stage-legend"
            , children: map (\s -> R.li_ [ R.span { className: "stage-dot " <> s.kind }, R.span_ [ R.text s.label ], R.strong_ [ R.text (show s.amount) ] ]) parts'
            }
        ]
    }
  parts' =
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

weakTopics :: Seen -> Array Weak
weakTopics { exam, answers } = Array.take 3 (Array.sortBy weaker (Array.filter (\s -> s.total >= 2 && s.right < s.total) merged))
  where
  paper = Array.filter (\d -> d.origin == Paper) exam.drills
  merged = map (\(Tuple slug s) -> { slug, right: s.right, total: s.total }) (Object.toUnfoldable (foldl addPaper (Object.fromFoldable (map (\s -> Tuple s.slug { right: s.right, total: s.total }) (scores answers))) paper))
  addPaper found d = if d.topic == "" then found else Object.alter (\old -> Just (maybe { right: d.right, total: d.done } (\o -> { right: o.right + d.right, total: o.total + d.done }) old)) d.topic found
  weaker a b = compare (a.right * b.total) (b.right * a.total) <> compare b.total a.total

titleOf :: Seen -> String -> String
titleOf seen slug = maybe slug _.title (Array.find (\t -> t.slug == slug) seen.topics)

questionsView :: Seen -> Array Weak -> JSX
questionsView seen weak = if total == 0 && Array.null facts then empty else shown
  where
  shown = section words.overview.questions
      [ R.div
          { className: "questions"
          , children:
              [ if total == 0 then empty
                else R.p
                  { className: "big-figure"
                  , children: [ R.strong_ [ R.text (show (right * 100 / total) <> "%") ], R.span_ [ R.text (words.overview.hitRate total) ] ]
                  }
              , if Array.null facts then empty else R.dl { className: "facts", children: Array.concatMap fact facts }
              ]
          }
      , if Array.null weak then empty
        else R.div
          { className: "weak-list"
          , children: [ R.h3_ [ R.text words.overview.focusOn ], R.ul_ (map weakRow weak) ]
          }
      ]
  done = Array.fromFoldable seen.answers
  paper = Array.filter (\d -> d.origin == Paper) seen.exam.drills
  total = Array.length done + sum (map _.done paper)
  right = Array.length (Array.filter _.right done) + sum (map _.right paper)
  marked = Array.filter isMarked seen.exam.essays
  latestMock = Array.last (Array.sortWith _.day (Array.filter (\m -> hitsOf m > 0) seen.exam.mocks))
  mockScore mock = maybe (show (percentOf mock) <> "%") show (scoreOf mock)
  facts = Array.catMaybes
    [ map (\mock -> { label: words.overview.lastMock, value: mockScore mock }) latestMock
    , if Array.null marked then Nothing else Just { label: words.overview.essays, value: show (sum (map (sum <<< _.marks) marked) / Array.length marked) }
    ]
  fact f = [ R.dt_ [ R.text f.label ], R.dd_ [ R.text f.value ] ]
  weakRow s = R.li
    { key: s.slug
    , children:
        [ R.a
            { className: "weak-row"
            , href: href (Exam (Questions s.slug))
            , children:
                [ R.span { className: "weak-name", children: [ R.text (titleOf seen s.slug) ] }
                , R.span
                    { className: "weak-meter"
                    , children: [ R.span { style: R.css { width: show (s.right * 100 / s.total) <> "%" } } ]
                    }
                , R.span { className: "track-count", children: [ R.text (words.overview.hits s.right s.total) ] }
                ]
            }
        ]
    }

levelShare :: Stats -> Int
levelShare stats
  | stats.levelEnd <= stats.levelStart = 0
  | otherwise = max 0 (min 100 ((stats.xp - stats.levelStart) * 100 / (stats.levelEnd - stats.levelStart)))

calendar :: Array DayCount -> JSX
calendar days = R.section
  { className: "overview-part calendar"
  , children:
      [ R.div
          { className: "overview-head"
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

trackRow :: Course -> Track -> JSX
trackRow course t = R.a
  { key: t.track
  , className: "track-row " <> (Look.track t.track).tone
  , href: href (if course == Enem then Exam Subjects else Trail t.track)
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
