module Lainbit.View.Lectures
  ( Classroom
  , lectureList
  , markButtons
  , roomOf
  , duration
  ) where

import Prelude

import Data.Array as Array
import Data.Maybe (Maybe(..), maybe)
import Effect (Effect)
import Foreign.Object as Object
import Lainbit.Lessons (Mark(..), Visits, clock, markName, markOf, resumeAt, videoOf)
import Lainbit.Route (Route(..), href)
import Lainbit.Types (Lesson, Topic)
import Lainbit.View.Icon as Icon
import React.Basic (JSX, empty)
import React.Basic.DOM as R
import React.Basic.Events (handler_)
import Lainbit.Words.Study (words)

type Classroom = { visits :: Visits, mark :: Topic -> Lesson -> Maybe Mark -> Effect Unit }

lectureList :: String -> Classroom -> Topic -> Array Lesson -> JSX
lectureList kind classroom topic lessons = R.ul { className: "lectures" <> kind, children: map lecture lessons }
  where
  lecture lesson = R.li
    { key: lesson.url
    , className: if markOf classroom.visits lesson == Nothing then "lecture" else "lecture is-marked"
    , children:
        [ cover lesson
        , R.div
            { className: "lecture-text"
            , children:
                [ R.a { href: href (roomOf topic lesson), children: [ R.text lesson.title ] }
                , R.p_ [ R.text (lesson.teacher <> maybe "" (words.lectures.stoppedAt <<< clock) (resumeAt classroom.visits lesson)) ]
                ]
            }
        , markButtons classroom topic lesson
        ]
    }

  cover lesson = R.span
    { className: "lecture-cover"
    , children:
        [ R.img { src: "https://i.ytimg.com/vi/" <> videoOf lesson <> "/mqdefault.jpg", alt: "", loading: "lazy", draggable: false }
        , R.span { className: "play", children: [ Icon.play ] }
        , R.span { className: "lecture-length", children: [ R.text (duration lesson.minutes) ] }
        , maybe empty (progress lesson) (resumeAt classroom.visits lesson)
        ]
    }

  progress lesson seconds = R.span
    { className: "lecture-progress"
    , children: [ R.span { style: R.css { width: show (max 4 (seconds * 100 / max 1 (lesson.minutes * 60))) <> "%" } } ]
    }

markButtons :: Classroom -> Topic -> Lesson -> JSX
markButtons { visits, mark } topic lesson = R.div
  { className: "marks"
  , role: "group"
  , _aria: Object.singleton "label" (words.lectures.howWas lesson.title)
  , children: map button (maybe choices (\chosen -> Array.filter (\choice -> choice.mark == chosen) choices) current)
  }
  where
  current = markOf visits lesson

  choices =
    [ { mark: Watched, label: words.lectures.watched, icon: Icon.check }
    , { mark: Skipped, label: words.lectures.skipped, icon: Icon.skip }
    , { mark: Unhelpful, label: words.lectures.unhelpful, icon: Icon.thumbDown }
    ]

  button choice = R.button
    { key: markName choice.mark
    , type: "button"
    , className: "mark is-" <> markName choice.mark <> (if isChosen then " is-chosen" else "")
    , title: if isChosen then words.lectures.unmark else choice.label
    , _aria: Object.singleton "pressed" (if isChosen then "true" else "false")
    , onClick: handler_ (mark topic lesson (if isChosen then Nothing else Just choice.mark))
    , children: [ choice.icon, R.span_ [ R.text choice.label ] ]
    }
    where
    isChosen = current == Just choice.mark

roomOf :: Topic -> Lesson -> Route
roomOf topic lesson = Room { slug: topic.slug, video: videoOf lesson }

duration :: Int -> String
duration minutes
  | minutes < 60 = show minutes <> " min"
  | minutes `mod` 60 == 0 = show (minutes / 60) <> " h"
  | otherwise = show (minutes / 60) <> " h " <> (if minutes `mod` 60 < 10 then "0" else "") <> show (minutes `mod` 60)
