module Lainbit.View.Journal (mkJournal) where

import Prelude

import Control.Alternative ((<|>))
import Data.Array as Array
import Data.Int as Int
import Data.Maybe (Maybe(..), fromMaybe, isNothing, maybe)
import Data.String (Pattern(..), split, stripSuffix, take)
import Lainbit.Art (edge)
import Lainbit.Dom (journalDay, lastDays, pageTitle, weekday)
import Lainbit.Look as Look
import Lainbit.Route (Route(..), href)
import Lainbit.Lessons (Visits)
import Lainbit.Types (Course(..), Lesson, Stats, Status(..), Topic)
import Lainbit.View.Icon as Icon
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

type Props = { today :: String, sky :: Look.Sky, course :: Course, stats :: Maybe Stats, workspace :: Workspace, visits :: Visits }

mkJournal :: Component Props
mkJournal = component "Journal" \{ today, sky, course, stats, workspace, visits } -> React.do
  shown /\ setShown <- useState 5
  gusts /\ setGusts <- useState 0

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
                  , children: [ R.strong_ [ R.text (fromMaybe "" (journalDay name)) ], R.span_ [ R.text (weekday name) ], R.span_ [ R.text (monthOf name) ] ]
                  }
              ]
          , day false name
          ]
      }

    weekDay name = R.a
      { key: name
      , className: "week-day" <> (if name == today then " is-today" else "") <> (if Array.elem name earlier then " is-written" else "")
      , href: href (if name == today then Journal else Page name)
      , title: pageTitle name <> (if Array.elem name earlier then words.day.written else "")
      , children: [ R.span_ [ R.text (if name == today then words.day.today else weekday name) ], R.strong_ [ R.text (fromMaybe "" (journalDay name)) ] ]
      }

    due = maybe 0 _.dueCards stats
    topics = courseTopics course plan
    withStatus status = Array.find (\t -> t.status == status) topics
    next = if course == Computing then nextOnPath plan else withStatus Learning <|> withStatus Available
    lecture = if course == Computing then nextLesson visits plan else Nothing
    action
      | due > 0 = Just { target: Review, label: words.day.reviewCards due }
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
                        [ R.nav { className: "week", children: map weekDay (lastDays 7 today) }
                        , case lecture of
                            Just found -> lectureStep found
                            Nothing -> if due > 0 then maybe empty nextStep next else empty
                        ]
                    }
                , day true today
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
  { className: "next-step is-lecture " <> look.tone
  , href: href (roomOf topic lesson)
  , children:
      [ R.span { className: "next-step-art", children: [ look.art ] }
      , R.span
          { className: "next-step-text"
          , children:
              [ R.span
                  { className: "next-step-top"
                  , children:
                      [ R.span { className: "next-step-kicker", children: [ R.text words.day.nextLecture ] }
                      , R.span { className: "next-step-course", children: [ R.text topic.title ] }
                      ]
                  }
              , R.strong_ [ R.text lesson.title ]
              , R.span
                  { className: "next-step-meta"
                  , children:
                      [ R.span_ [ R.text (words.day.lectureOf number total) ]
                      , R.span_ [ R.text (words.day.lectureMinutes lesson.minutes) ]
                      ]
                  }
              , R.span { className: "next-step-track", children: [ R.span { style: R.css { width: show (max 4 ((number - 1) * 100 / max 1 total)) <> "%" } } ] }
              ]
          }
      , R.span { className: "next-step-play", children: [ Icon.play ] }
      ]
  }
  where
  look = Look.track topic.track
  total = Array.length topic.lessons

nextStep :: Topic -> JSX
nextStep topic = R.a
  { className: "next-step " <> look.tone
  , href: href (Topic topic.slug)
  , children:
      [ R.span { className: "next-step-art", children: [ look.art ] }
      , R.span
          { className: "next-step-text"
          , children:
              [ R.small_ [ R.text (if topic.status == Learning then words.day.pickUp else words.day.nextTopic) ]
              , R.strong_ [ R.text topic.title ]
              ]
          }
      , Icon.arrow
      ]
  }
  where
  look = Look.track topic.track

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
  | otherwise = R.a { className: "streak", href: href Progress, children: [ R.text (words.day.streak days) ] }

monthOf :: String -> String
monthOf = take 3 <<< fromMaybe "" <<< Array.last <<< Array.filter (isNothing <<< Int.fromString) <<< split (Pattern " ") <<< pageTitle
