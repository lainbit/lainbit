module Lainbit.View.Topic
  ( topicPage
  , courseTopics
  , lectureTime
  ) where

import Prelude

import Data.Array as Array
import Data.Maybe (Maybe(..), maybe)
import Lainbit.Art (edge)
import Lainbit.Dom (startWriting)
import Lainbit.Lessons as Lessons
import Lainbit.Look as Look
import Lainbit.Route (Corner(..), Route(..), href)
import Lainbit.Stage as Stage
import Lainbit.Teachers (Teachers)
import Lainbit.Teachers as Teachers
import Lainbit.View.Icon as Icon
import Lainbit.View.Lectures (Classroom, roomOf)
import Lainbit.View.Parts (Update, goalsDone, partList, slices, looseLessons)
import Lainbit.Types (Book, Course(..), Resource, Roadmap, Status(..), Topic, courseName)
import React.Basic (JSX, empty)
import React.Basic.DOM as R
import React.Basic.Events (handler_)
import Lainbit.Words.Study (words)

courseTopics :: Course -> Roadmap -> Array Topic
courseTopics course plan = Array.filter (\t -> Array.elem t.track inCourse) plan.topics
  where
  inCourse = map _.track (Array.filter (\t -> t.course == course) plan.tracks)

lectureTime :: Array Topic -> String
lectureTime topics = spoken (Array.foldl (\total topic -> Array.foldl (\sum lesson -> sum + lesson.minutes) total topic.lessons) 0 topics)
  where
  spoken minutes
    | minutes == 0 = ""
    | minutes < 60 = ", " <> show minutes <> " min"
    | otherwise = ", " <> show ((minutes + 30) / 60) <> " h"

type Props =
  { plan :: Roadmap
  , update :: Update
  , teachers :: Teachers
  , classroom :: Classroom
  , returning :: Topic -> JSX
  , notes :: JSX
  , questions :: Int
  }

topicPage :: Props -> Topic -> JSX
topicPage { plan, update, teachers, classroom, returning, notes, questions } topic = R.article
  { className: "topic " <> look.tone
  , children:
      [ R.header
          { className: "cover"
          , children:
              [ edge
              , kicker
              , R.h1_ [ R.text topic.title ]
              , R.p_ [ R.text topic.summary ]
              , if course /= Enem && Array.length topic.lessons >= 5 then R.p { className: "topic-course", children: [ R.text (words.topic.lectures (Array.length topic.lessons) <> lectureTime [ topic ] <> courseTeacher) ] } else empty
              , R.div { className: "actions", children: actions }
              , if topic.status == Learned then returning topic else empty
              , look.art
              ]
          }
      , R.div
          { className: "topic-body"
          , children:
              [ partList { update, favourite, classroom } topic
              , R.section { id: notesId, className: "topic-notes", children: [ R.h2_ [ R.text words.topic.notes ], R.p { className: "topic-notebook", children: [ R.text words.topic.notebook ] }, notes ] }
              , practice
              , R.section
                  { className: "panel"
                  , children:
                      [ R.h2_ [ R.text words.topic.project ]
                      , R.p_ [ R.text topic.project ]
                      ] <> reading
                  }
              , neighbours words.topic.before (Array.filter (\t -> Array.elem t.slug topic.prereqs) plan.topics)
              , neighbours words.topic.after (Array.filter (\t -> Array.elem topic.slug t.prereqs) plan.topics)
              ]
          }
      ]
  }
  where
  look = Look.track topic.track

  courseTeacher = case Array.head topic.lessons of
    Just first | Array.all (\l -> l.teacher == first.teacher) topic.lessons -> words.topic.with first.teacher
    _ -> ""

  kicker
    | course == Enem = R.a { href: href (Exam Subjects), children: [ R.text (courseName course) ] }
    | course == CivilService = R.div
        { className: "topic-kicker"
        , children:
            [ R.a { href: href (Careers ""), children: [ R.text (courseName course) ] }
            , R.a { href: href (Careers topic.track), children: [ R.text trackName ] }
            ]
        }
    | otherwise = R.div
        { className: "topic-kicker"
        , children:
            [ case topic.stage of
                Just number -> R.a { href: href Path, children: [ R.text (words.path.semester number) ] }
                Nothing -> R.span_ [ R.text words.topic.elective ]
            , R.a { href: href (Trail topic.track), children: [ R.text trackName ] }
            ]
        }

  trackName = maybe (courseName course) _.name (Array.find (\t -> t.track == topic.track) plan.tracks)
  course = maybe Computing _.course (Array.find (\t -> t.track == topic.track) plan.tracks)
  learn = Stage.shower *> mark (Just "Done")
  mark value = update topic.slug { mark: value, doneGoals: goalsDone topic }

  practice
    | questions == 0 || course == Computing = empty
    | otherwise = R.section_
        [ R.h2_ [ R.text words.topic.practice ]
        , R.p_
            [ R.a
                { href: href (if course == CivilService then Drills topic.slug else Exam (Questions topic.slug))
                , children: [ R.text (words.topic.answer questions) ]
                }
            ]
        ]

  reading = shelf <> links

  shelf
    | Array.null topic.books = []
    | otherwise =
        [ R.h2_ [ R.text words.topic.books ]
        , R.ul { className: "books", children: map book topic.books }
        ]

  links
    | Array.null topic.resources = []
    | otherwise =
        [ R.h2_ [ R.text words.topic.reading ]
        , R.ul { className: "resources", children: map resource topic.resources }
        ]

  book :: Book -> JSX
  book b = R.li
    { key: b.title
    , className: "book"
    , children:
        [ R.span { className: "book-spine", children: [] }
        , R.span
            { className: "book-text"
            , children:
                [ R.a { href: b.url, target: "_blank", rel: "noreferrer", title: words.topic.amazon, children: [ R.text b.title ] }
                , R.small_ [ R.text b.author ]
                ]
            }
        , case b.free of
            Just url -> R.a { className: "book-free", href: url, target: "_blank", rel: "noreferrer", children: [ R.text words.topic.free ] }
            Nothing -> empty
        ]
    }

  favourite = Teachers.preferred teachers topic.track

  neighbours title related
    | Array.null related = empty
    | otherwise = R.section_ [ R.h2_ [ R.text title ], R.div { className: "neighbours", children: map neighbour related } ]

  neighbour t = R.a
    { key: t.slug
    , className: "neighbour " <> (Look.track t.track).tone
    , href: href (Topic t.slug)
    , children: [ (Look.track t.track).art, R.strong_ [ R.text t.title ] ]
    }

  resource :: Resource -> JSX
  resource r = R.li
    { key: r.url, children: [ R.a { href: r.url, target: "_blank", rel: "noreferrer", children: [ R.text r.title ] } ] }

  ordered = Array.concatMap (Teachers.arranged favourite <<< _.lessons) (slices topic) <> Teachers.arranged favourite (looseLessons topic)

  watch lesson = R.a
    { className: "button primary"
    , href: href (roomOf topic lesson)
    , title: lesson.title
    , children:
        [ Icon.play
        , R.text (if Lessons.resumeAt classroom.visits lesson == Nothing then words.topic.watch else words.topic.resume)
        , R.small_ [ R.text (show (Lessons.seen classroom.visits ordered) <> "/" <> show (Array.length ordered)) ]
        ]
    }

  actions = case Lessons.upcoming classroom.visits ordered of
    Just lesson -> [ watch lesson ] <> map (choice "") statusActions <> [ jot ]
    Nothing -> map (choice "primary") statusActions <> [ jot ]

  choice strong { label, isMain, effect } = button label (if isMain then strong else "quiet") effect

  jot = button words.topic.jot "quiet" (startWriting notesId)

  notesId = "topic-notes"

  statusActions = case topic.status of
    Learned -> [ { label: words.topic.studyAgain, isMain: true, effect: mark (Just "Studying") } ]
    Learning ->
      [ { label: words.topic.markLearned, isMain: true, effect: learn }
      , { label: words.topic.restart, isMain: false, effect: update topic.slug { mark: Nothing, doneGoals: [] } }
      ]
    _ ->
      [ { label: words.topic.start, isMain: true, effect: mark (Just "Studying") }
      , { label: words.topic.known, isMain: false, effect: learn }
      ]

  button label kind effect = R.button
    { className: kind, type: "button", onClick: handler_ effect, children: [ R.text label ] }
