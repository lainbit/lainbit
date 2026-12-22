module Lainbit.View.Room (Props, mkRoom, lostRoom) where

import Prelude

import Data.Array as Array
import Data.Foldable (traverse_)
import Data.Maybe (Maybe(..), fromMaybe, isNothing, maybe)
import Effect (Effect)
import Foreign.Object as Object
import Lainbit.Dom (onAltShortcut)
import Lainbit.Dom.Element (box, nearest, scrollTo, withId)
import Lainbit.Dom.Event (preventing)
import Lainbit.Lessons (Mark(..), clock, markOf, resumeAt, videoOf)
import Lainbit.Lessons as Lessons
import Lainbit.Look as Look
import Lainbit.Player as Player
import Lainbit.Route (Corner(..), Route(..), href)
import Lainbit.Stage as Stage
import Lainbit.Teachers as Teachers
import Lainbit.Types (Course(..), Lesson, Status(..), Topic)
import Lainbit.View.Icon as Icon
import Lainbit.View.Lectures (Classroom, duration, markButtons, roomOf)
import Lainbit.View.Parts (ItemNote, Update, goalList, goalsDone, looseLessons, slices)
import React.Basic (JSX, empty)
import React.Basic.DOM as R
import React.Basic.Events (EventHandler, handler_)
import React.Basic.Hooks (Component, component, readRef, useEffect, useEffectAlways, useRef, useState, useState', writeRef, (/\))
import React.Basic.Hooks as React
import Lainbit.Words.Study (words)

type Props =
  { topic :: Topic
  , lesson :: Lesson
  , classroom :: Classroom
  , update :: Update
  , favourite :: Maybe String
  , prefer :: Maybe String -> Effect Unit
  , jot :: { title :: String, video :: String, seconds :: Int } -> Effect Unit
  , notes :: JSX
  , speak :: Effect Unit
  , noteOf :: String -> ItemNote
  }

mkRoom :: Component Props
mkRoom = component "Room" \props@{ topic, lesson, classroom } -> React.do
  seconds /\ setSeconds <- useState' 0
  playing /\ setPlaying <- useState' false
  ended /\ setEnded <- useState' false
  failed /\ setFailed <- useState' Nothing
  attempt /\ setAttempt <- useState 0
  finish <- useRef (pure unit)

  let
    video = videoOf lesson
    keep at = void (Lessons.revise (Lessons.placed video at))
    stamp = props.jot { title: lesson.title, video, seconds }

  useEffectAlways do
    writeRef finish do
      setEnded true
      when (isNothing (markOf classroom.visits lesson)) do
        Stage.petalsFrom
        classroom.mark topic lesson (Just Watched)
    pure (pure unit)

  useEffect { video, attempt } do
    visits <- Lessons.load
    let start = fromMaybe 0 (resumeAt visits lesson)
    setSeconds start
    setPlaying false
    setEnded false
    setFailed Nothing
    Player.mount screenId { video, title: lesson.title, start }
      { onTick: \at -> setSeconds at *> when (at `mod` 5 == 0) (keep at)
      , onPlaying: \isPlaying -> setPlaying isPlaying *> when isPlaying (setEnded false)
      , onEnded: join (readRef finish)
      , onFailed: setFailed <<< Just
      , onLeave: keep
      }

  useEffect video do
    withId screenId \screen -> do
      { top } <- box screen
      when (top < 0.0) (nearest ".room" screen >>= traverse_ (scrollTo "start"))
    pure (pure unit)

  useEffect { video, seconds } (onAltShortcut "KeyM" stamp)
  useEffect video do
    pausing <- onAltShortcut "KeyK" Player.toggle
    back <- onAltShortcut "KeyJ" (Player.skip (-10))
    ahead <- onAltShortcut "KeyL" (Player.skip 10)
    pure (pausing *> back *> ahead)

  pure (room props { seconds, playing, ended, failed, stamp, retry: setAttempt (_ + 1) })

type Screen = { seconds :: Int, playing :: Boolean, ended :: Boolean, failed :: Maybe Boolean, stamp :: Effect Unit, retry :: Effect Unit }

room :: Props -> Screen -> JSX
room { topic, lesson, classroom, update, favourite, prefer, notes, speak, noteOf } { seconds, playing, ended, failed, stamp, retry } = R.article
  { className: "room " <> (Look.track topic.track).tone
  , children:
      [ R.a { className: "room-back", href: href (Topic topic.slug), children: [ Icon.chevron, R.text topic.title ] }
      , R.div
          { className: "room-screen"
          , children:
              [ R.div { id: screenId, className: "room-video" }
              , maybe empty failure failed
              ]
          }
      , R.div
          { className: "room-about"
          , children:
              [ R.h1_ [ R.text lesson.title ]
              , R.p
                  { className: "room-teacher"
                  , children:
                      [ R.text (lesson.teacher <> ", " <> duration lesson.minutes)
                      , R.button
                          { type: "button"
                          , className: if isFavourite then "is-favourite" else ""
                          , title: (if isFavourite then words.room.unprefer else words.room.prefer) lesson.teacher
                          , onClick: handler_ (prefer (if isFavourite then Nothing else Just lesson.teacher))
                          , children: [ Icon.heart ]
                          }
                      ]
                  }
              , R.div { className: "room-marks", children: [ markButtons classroom topic lesson, maybe finish onward next ] }
              ]
          }
      , R.section
          { className: "room-notes"
          , children:
              [ R.header_
                  [ R.h2_ [ R.text words.room.notes ]
                  , tool words.room.back Icon.back (Player.skip (-10))
                  , tool (if playing then words.room.pause else words.room.play) (if playing then Icon.pause else Icon.play) Player.toggle
                  , tool words.topic.speak Icon.microphone (when playing Player.toggle *> speak)
                  ]
              , R.button
                  { type: "button"
                  , className: "room-stamp"
                  , title: words.room.stampHint
                  , onMouseDown: keepFocus
                  , onClick: handler_ stamp
                  , children: [ Icon.pencil, R.span_ [ R.text words.room.stamp ], R.time_ [ R.text (clock seconds) ] ]
                  }
              , R.div { className: "room-paper", children: [ notes ] }
              ]
          }
      , R.div
          { className: "room-rest"
          , children:
              [ maybe empty covered (Array.find (\slice -> Array.any (\l -> l.url == lesson.url) slice.lessons) (slices topic))
              , R.section
                  { className: "room-queue"
                  , children:
                      [ R.h2_ [ R.text (words.room.lectures topic.title), R.span_ [ R.text (show (Lessons.seen classroom.visits queue) <> "/" <> show (Array.length queue)) ] ]
                      , R.ol_ (map queued queue)
                      ]
                  }
              ]
          }
      ]
  }
  where
  isFavourite = favourite == Just lesson.teacher
  queue = Array.concatMap (Teachers.arranged favourite <<< _.lessons) (slices topic) <> Teachers.arranged favourite (looseLessons topic)

  next = do
    index <- Array.findIndex (\l -> l.url == lesson.url) queue
    let waiting = Array.filter (isNothing <<< markOf classroom.visits)
    case Array.head (waiting (Array.drop (index + 1) queue)) of
      Just later -> Just later
      Nothing -> Array.head (waiting (Array.take index queue))

  onward other = R.a
    { className: if ended then "button is-next is-ready" else "button is-next"
    , href: href (roomOf topic other)
    , title: other.title
    , children: [ R.span_ [ R.text words.room.next, R.text other.title ], Icon.chevron ]
    }

  finish
    | topic.status == Learned || isNothing (markOf classroom.visits lesson) = empty
    | otherwise = R.button
        { type: "button"
        , className: "button is-next is-ready"
        , onClick: handler_ (Stage.shower *> update topic.slug { mark: Just "Done", doneGoals: goalsDone topic })
        , children: [ R.span_ [ R.text words.room.finish, R.text topic.title ], Icon.chevron ]
        }

  covered slice = R.section
    { className: "room-goals"
    , children: [ R.h2_ [ R.text slice.name ], goalList { update, noteOf: Just noteOf } topic slice.goals ]
    }

  queued other = R.li
    { key: other.url
    , children:
        [ R.a
            { href: href (roomOf topic other)
            , className: if other.url == lesson.url then "is-current" else ""
            , _aria: if other.url == lesson.url then Object.singleton "current" "true" else Object.empty
            , children:
                [ R.span { className: "queue-mark " <> maybe "" (append "is-" <<< Lessons.markName) (markOf classroom.visits other), children: [ markIcon (markOf classroom.visits other) ] }
                , R.span { className: "queue-title", children: [ R.text other.title ] }
                , R.small_ [ R.text (duration other.minutes) ]
                ]
            }
        ]
    }

  markIcon = case _ of
    Just Watched -> Icon.check
    Just Skipped -> Icon.skip
    Just Unhelpful -> Icon.thumbDown
    Nothing -> Icon.play

  tool label icon effect = R.button
    { type: "button", className: "room-tool", title: label, onMouseDown: keepFocus, onClick: handler_ effect, children: [ icon ] }

  failure isBlocked = R.div
    { className: "room-failure"
    , children:
        [ R.p_ [ R.text (if isBlocked then words.room.blocked else words.room.stuck) ]
        , if isBlocked then empty else R.button { type: "button", className: "primary", onClick: handler_ retry, children: [ R.text words.room.retry ] }
        , R.a { className: "button", href: lesson.url, target: "_blank", rel: "noreferrer", children: [ R.text words.room.youtube ] }
        ]
    }

lostRoom :: Course -> String -> JSX
lostRoom course video = R.article
  { className: "room is-lost"
  , children:
      [ R.h1_ [ R.text words.room.lost ]
      , R.div
          { className: "actions"
          , children:
              [ R.a { className: "button", href: "https://www.youtube.com/watch?v=" <> video, target: "_blank", rel: "noreferrer", children: [ R.text words.room.youtube ] }
              , R.a { className: "button", href: href (if course == Enem then Exam Subjects else Path), children: [ R.text (if course == Enem then words.room.subjects else words.room.course) ] }
              ]
          }
      ]
  }

keepFocus :: EventHandler
keepFocus = preventing (pure unit)

screenId :: String
screenId = "room-video"
