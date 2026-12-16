module Lainbit.View.Journal (mkJournal) where

import Prelude

import Control.Alternative ((<|>))
import Data.Array as Array
import Data.Int as Int
import Data.Maybe (Maybe(..), fromMaybe, maybe)
import Data.String (Pattern(..), split, stripSuffix, take)
import Lainbit.Art (art, edge)
import Lainbit.Dom (journalDay, monthTitle, pageTitle, weekday)
import Lainbit.Exam.Days as Days
import Lainbit.Look as Look
import Lainbit.View.Icon as Icon
import Lainbit.Route (Corner(..), Route(..), href)
import Lainbit.Lessons (Visits)
import Lainbit.Types (Course(..), Lesson, Stats, Status(..), Topic)
import Lainbit.View.Page (Workspace)
import Lainbit.View.Lectures (roomOf)
import Lainbit.View.Path (nextLesson, nextOnPath)
import Lainbit.View.Topic (courseTopics)
import Lainbit.Words.App (words)
import React.Basic (JSX, empty, keyed)
import React.Basic.DOM as R
import React.Basic.Events (handler_)
import React.Basic.Hooks (Component, component, useState, (/\))
import React.Basic.Hooks as React

type Props = { today :: String, sky :: Look.Sky, course :: Course, stats :: Maybe Stats, workspace :: Workspace, visits :: Visits, ready :: Boolean, chosen :: Boolean }

mkJournal :: Component Props
mkJournal = component "Journal" \{ today, sky, course, stats, workspace, visits, ready, chosen } -> React.do
  shown /\ setShown <- useState 5
  gusts /\ setGusts <- useState 0
  back /\ setBack <- useState 0

  let
    { notes, pages, plan, onError, onSaved, onRenamed, onRemoved, newPageIn, live } = workspace
    earlier = Array.reverse (Array.sort (Array.filter (_ /= today) (map _.name (Array.filter _.journal pages))))

    day tools name = keyed name $ notes
      { name, pages: map _.name pages, onError, onSaved, onRenamed, onRemoved, onNewPage: newPageIn name, live, tools, eager: tools, tone: const "", header: const empty, footer: const empty }

    pastDay name = R.section
      { key: name
      , className: "past-day"
      , children:
          [ R.h2_
              [ R.a
                  { href: href (Page name)
                  , title: pageTitle name
                  , children:
                      [ R.text (pageTitle name) ]
                  }
              ]
          , day false name
          ]
      }

    todayParts = maybe { year: 2000, month: 1, date: 1 } Days.parts (Days.fromIso today)
    shownMonth = todayParts.month - 1 - back
    year = todayParts.year + Int.floor (Int.toNumber shownMonth / 12.0)
    month = shownMonth - 12 * Int.floor (Int.toNumber shownMonth / 12.0) + 1
    first = Days.fromParts { year, month, date: 1 }
    monthDays = map (\index -> Days.toIso (first + index)) (Array.range 0 (Days.monthLength year month - 1))
    lead = (Days.weekdayOf first + 1) `mod` 7
    headers = map (\index -> take 1 (weekday (Days.toIso (first - lead + index)))) (Array.range 0 6)

    monthDay name = R.a
      { key: name
      , className: "month-day"
          <> (if name == today then " is-today" else "")
          <> (if Array.elem name earlier then " is-written" else "")
          <> (if name > today then " is-ahead" else "")
      , href: href (if name == today then Journal else Page name)
      , title: pageTitle name <> (if Array.elem name earlier then words.day.written else "")
      , children: [ R.span_ [ R.text (fromMaybe "" (journalDay name)) ] ]
      }

    calendar = R.div
      { className: "month"
      , children:
          [ R.div
              { className: "month-head"
              , children:
                  [ R.h2_ [ R.text (monthTitle first') ]
                  , R.span_ [ R.text (words.day.wroteDays (Array.length (Array.filter (\name -> Array.elem name earlier) monthDays))) ]
                  , R.button { type: "button", className: "month-turn is-back", title: words.day.previousMonth, onClick: handler_ (setBack (_ + 1)), children: [ Icon.chevron ] }
                  , R.button { type: "button", className: "month-turn", title: words.day.nextMonth, disabled: back == 0, onClick: handler_ (setBack (\b -> max 0 (b - 1))), children: [ Icon.chevron ] }
                  ]
              }
          , R.div
              { className: "month-grid"
              , children:
                  map (\letter -> R.span { className: "month-letter", children: [ R.text letter ] }) headers
                    <> map (\index -> R.span { key: "gap" <> show index, className: "month-gap" }) (if lead == 0 then [] else Array.range 1 lead)
                    <> map monthDay monthDays
              }
          ]
      }
      where
      first' = Days.toIso first

    due = maybe 0 _.dueCards stats
    topics = courseTopics course plan
    withStatus status = Array.find (\t -> t.status == status) topics
    next = if course == Computing then nextOnPath plan else withStatus Learning <|> withStatus Available
    lecture = if course == Computing then nextLesson visits plan else Nothing
    unplanned = not chosen || course /= Computing && not ready
    setUp = if chosen then { target: Exam Setup, label: words.day.setUp, hint: words.day.setUpHint } else { target: Welcome, label: words.day.begin, hint: words.day.beginHint }
    action
      | due > 0 = Just { target: Review, label: words.day.reviewCards due }
      | unplanned = Just { target: setUp.target, label: setUp.label }
      | otherwise = map watch lecture <|> map study next

  pure $ R.div
    { className: "journal"
    , children:
        [ R.header
            { className: "cover sky " <> sky.time
            , children:
                [ edge
                , R.p { className: "greeting", children: [ R.text sky.greeting ] }
                , dateTitle today (streak (maybe 0 _.streak stats))
                , maybe empty invite action
                , breeze (Array.length (Array.filter (\t -> t.status == Learned) plan.topics))
                , if gusts == 0 then empty else keyed (show gusts) gust
                , R.button { type: "button", className: "tree-shake", title: words.day.shake, onClick: handler_ (setGusts (_ + 1)) }
                ]
            }
        , R.div
            { className: "stream"
            , children:
                [ R.div
                    { className: "today"
                    , children:
                        [ calendar
                        , case lecture of
                            Just found -> lectureStep found
                            Nothing
                              | unplanned -> if due > 0 then setUpStep setUp else empty
                              | due > 0 -> maybe empty nextStep next
                              | otherwise -> empty
                        ]
                    }
                , R.section
                    { className: "past-day is-today"
                    , children:
                        [ R.h2_
                            [ R.span
                                { className: "day-name"
                                , children:
                                    [ R.text words.day.today ]
                                }
                            ]
                        , day true today
                        ]
                    }
                ]
                  <> map pastDay (Array.take shown earlier)
                  <>
                    [ if Array.length earlier > shown then R.button
                        { type: "button", onClick: handler_ (setShown (_ + 10)), children: [ R.text words.day.earlier ] }
                      else empty
                    ]
            }
        ]
    }

dateTitle :: String -> JSX -> JSX
dateTitle today extra = case split (Pattern ", ") (pageTitle today) of
  [ name, date ] -> R.h1_ [ R.text (fromMaybe name (stripSuffix (Pattern "-feira") name)), R.small_ [ R.text date, extra ] ]
  _ -> R.h1_ [ R.text (pageTitle today) ]

type Action = { target :: Route, label :: String }

study :: Topic -> Action
study topic = { target: Topic topic.slug, label: (if topic.status == Learning then words.day.continue else words.day.start) topic.title }

link :: Action -> JSX
link { target, label } = R.a { href: href target, children: [ R.text label ] }

watch :: { topic :: Topic, lesson :: Lesson, number :: Int } -> Action
watch { topic, lesson, number } = { target: roomOf topic lesson, label: words.day.watch number topic.title }

lectureStep :: { topic :: Topic, lesson :: Lesson, number :: Int } -> JSX
lectureStep { topic, lesson, number } = R.a
  { className: "lecture-ticket " <> look.tone
  , href: href (roomOf topic lesson)
  , title: topic.title
  , children:
      [ R.span
          { className: "lecture-ticket-stub"
          , children:
              [ R.strong_ [ R.text (show number) ]
              , R.span_ [ R.text (words.day.lectureTotal (Array.length topic.lessons)) ]
              ]
          }
      , R.span
          { className: "lecture-ticket-body"
          , children:
              [ R.small_ [ R.text words.day.nextLecture ]
              , R.strong_ [ R.text lesson.title ]
              , R.span_ [ R.text (words.day.lectureMinutes lesson.minutes) ]
              ]
          }
      ]
  }
  where
  look = Look.track topic.track

nextStep :: Topic -> JSX
nextStep topic = R.a
  { className: "next-step " <> look.tone
  , href: href (Topic topic.slug)
  , title: topic.title
  , children:
      [ R.span { className: "next-step-art", children: [ look.art ] }
      , R.span
          { className: "next-step-text"
          , children:
              [ R.strong_ [ R.text topic.title ]
              , R.small_ [ R.text (if topic.status == Learning then words.day.pickUp else words.day.nextTopic) ]
              ]
          }
      ]
  }
  where
  look = Look.track topic.track

setUpStep :: { target :: Route, label :: String, hint :: String } -> JSX
setUpStep { target, label, hint } = R.a
  { className: "next-step tone-orange"
  , href: href target
  , children:
      [ R.span { className: "next-step-art", children: [ art "sheet" ] }
      , R.span
          { className: "next-step-text"
          , children:
              [ R.strong_ [ R.text label ]
              , R.small_ [ R.text hint ]
              ]
          }
      ]
  }

invite :: Action -> JSX
invite action = R.div { className: "speech", children: [ link action ] }

breeze :: Int -> JSX
breeze learned = petals "breeze" (min 30 (10 + learned))

gust :: JSX
gust = petals "gust" 36

petals :: String -> Int -> JSX
petals name count = R.div { className: "petals " <> name, children: map petal (Array.range 1 count) }

petal :: Int -> JSX
petal index = R.span
  { key: show index
  , style: R.css
      { "--from": show (between 47 340) <> "px"
      , "--rise": show rise <> "px"
      , "--far": show (max 150 (600 - between 47 340) * (60 + between 31 41) / 100) <> "px"
      , "--drop": show (rise - 16 - between 29 80) <> "px"
      , "--size": show (10 + between 5 9) <> "px"
      , "--time": show (11 + between 7 9) <> "s"
      , "--delay": show (negate (between 37 20)) <> "s"
      }
  }
  where
  rise = 225 + between 41 110
  between step size = (index * step) `mod` size

streak :: Int -> JSX
streak days
  | days == 0 = empty
  | otherwise = R.a { className: "streak", href: href Overview, children: [ R.text (words.day.streak days) ] }
