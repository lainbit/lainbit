module Lainbit.View.Parts (Update, Slice, Jotting, ItemNote, mkPartList, itemPage, notePages, jotTools, PartsProps, goalList, slices, looseLessons, goalsDone) where

import Prelude

import Data.Array as Array
import Data.Maybe (Maybe(..), fromMaybe, maybe)
import Effect (Effect)
import Foreign.Object as Object
import Lainbit.Lessons (Visits)
import Lainbit.Lessons as Lessons
import Lainbit.Stage as Stage
import Lainbit.Teachers as Teachers
import Lainbit.Types (Goal, Lesson, Status(..), Topic, TopicUpdate)
import Lainbit.View.Icon as Icon
import Lainbit.View.Lectures (Classroom, lectureList)
import React.Basic (JSX, empty)
import React.Basic.DOM as R
import React.Basic.Events (handler_)
import React.Basic.Hooks (Component, component, useLayoutEffect, useState, (/\))
import React.Basic.Hooks as React
import Lainbit.Words.Study (words)

type Update = String -> TopicUpdate -> Effect Unit

type Slice = { name :: String, goals :: Array Goal, lessons :: Array Lesson }

type Jotting = { write :: Effect Unit, snap :: Effect Unit, speak :: Effect Unit, paper :: JSX }

type ItemNote = { isOpen :: Boolean, hasNote :: Boolean, toggle :: Effect Unit, jotting :: Jotting }

itemPage :: Topic -> String -> String
itemPage topic item = topic.title <> ", " <> item

notePages :: Topic -> Array String
notePages topic = Array.cons topic.title (map (itemPage topic <<< _.text) topic.goals)

jotTools :: Jotting -> JSX
jotTools = jotToolsWith true

jotToolsWith :: Boolean -> Jotting -> JSX
jotToolsWith writes { write, snap, speak } = R.div
  { className: "jot-tools"
  , children: (if writes then [ tool words.topic.write Icon.pencil write ] else []) <> [ tool words.topic.photo Icon.camera snap, tool words.topic.speak Icon.microphone speak ]
  }
  where
  tool title icon effect = R.button { type: "button", title, onClick: handler_ effect, children: [ icon, R.span_ [ R.text title ] ] }

type PartsProps = { topic :: Topic, noteOf :: Maybe (String -> ItemNote), update :: Update, favourite :: Maybe String, classroom :: Classroom }

mkPartList :: Component PartsProps
mkPartList = component "PartList" \{ topic, noteOf, update, favourite, classroom } -> React.do
  opened /\ setOpened <- useState ([] :: Array String)
  whole /\ setWhole <- useState ([] :: Array String)

  let
    sections = map (\part -> part { lessons = Teachers.arranged favourite part.lessons }) (slices topic <> loose)

    loose = case looseLessons topic of
      [] -> []
      others -> [ { name: if Array.length others == Array.length topic.lessons then words.parts.lectures else words.parts.more, goals: [], lessons: others } ]

    current = maybe "" _.name case Lessons.upcoming classroom.visits (Array.concatMap _.lessons sections) of
      Just lesson -> Array.find (\part -> Array.any (\l -> l.url == lesson.url) part.lessons) sections
      Nothing -> Array.find (Array.any (not <<< _.done) <<< _.goals) sections

    flipped name names = if Array.elem name names then Array.delete name names else Array.cons name names

    section part = R.section
      { key: part.name
      , className: "part" <> (if isOpen then " is-open" else "") <> (if isWhole then " is-whole" else "")
      , children:
          [ R.h3_
              [ R.button
                  { type: "button"
                  , className: "part-head"
                  , _aria: Object.singleton "expanded" (if isOpen then "true" else "false")
                  , onClick: handler_ (setOpened (flipped part.name))
                  , children:
                      [ Icon.chevron
                      , R.strong_ [ R.text part.name ]
                      , if Array.null part.goals then empty else R.span_ [ R.text (show (Array.length (Array.filter _.done part.goals)) <> "/" <> show (Array.length part.goals)) ]
                      , if Array.null part.lessons || isOpen then empty else R.span { className: "part-lessons", children: [ R.text (words.parts.count (Array.length part.lessons)) ] }
                      ]
                  }
              ]
          ] <> if isOpen then [ goals, lectures ] else []
      }
      where
      isOpen = Array.elem part.name opened
      isWhole = not (Array.null part.goals) && Array.all _.done part.goals
      isLong = Array.length part.lessons > shortest
      showsAll = Array.elem part.name whole

      goals = if Array.null part.goals then empty else goalList { update, noteOf } topic part.goals

      lectures
        | Array.null part.lessons = empty
        | not isLong = lectureList "" classroom topic part.lessons
        | otherwise = React.fragment
            [ if showsAll then lectureList " is-long" classroom topic part.lessons else lectureList "" classroom topic (nearest classroom.visits part.lessons)
            , R.button
                { type: "button"
                , className: "part-more"
                , onClick: handler_ (setWhole (flipped part.name))
                , children: [ R.text (if showsAll then words.parts.fewer else words.parts.all (Array.length part.lessons)) ]
                }
            ]

  useLayoutEffect current do
    when (current /= "") (setOpened (\names -> if Array.elem current names then names else Array.cons current names))
    pure (pure unit)

  pure (R.div { className: "parts", children: map section sections })

shown :: Int
shown = 3

shortest :: Int
shortest = 4

nearest :: Visits -> Array Lesson -> Array Lesson
nearest visits lessons = Array.take shown (Array.drop start lessons)
  where
  next = fromMaybe 0 (Array.findIndex (\lesson -> Lessons.markOf visits lesson == Nothing) lessons)
  start = min next (Array.length lessons - shown)

goalList :: { update :: Update, noteOf :: Maybe (String -> ItemNote) } -> Topic -> Array Goal -> JSX
goalList { update, noteOf } topic goals = R.ul { className: "goals", children: map goal goals }
  where
  goal g = R.li
    { key: g.text
    , className: if maybe false _.isOpen note then "goal is-open" else "goal"
    , children:
        [ maybe (R.label { className: look, children: [ box g, R.span_ [ R.text g.text ] ] }) row note
        , maybe empty panel note
        ]
    }
    where
    note = noteOf <#> (_ $ g.text)
    look = if g.done then "is-done" else ""

    row { isOpen, hasNote, toggle: open } = R.div
      { className: "goal-line " <> look
      , children:
          [ box g
          , R.button
              { type: "button"
              , className: "goal-open"
              , _aria: Object.singleton "expanded" (if isOpen then "true" else "false")
              , onClick: handler_ open
              , children: [ R.span { className: "goal-name", children: [ R.text g.text ] }, state isOpen hasNote, Icon.chevron ]
              }
          ]
      }

  state isOpen hasNote
    | isOpen = empty
    | hasNote = R.span { className: "goal-state has-note", children: [ Icon.page, R.text words.topic.openNote ] }
    | otherwise = R.span { className: "goal-state", children: [ R.text words.topic.addNote ] }

  panel { isOpen, hasNote, jotting }
    | isOpen = R.div { className: "goal-jot", children: [ jotting.paper, jotToolsWith hasNote jotting ] }
    | otherwise = empty

  box g = R.input
    { type: "checkbox"
    , checked: g.done
    , _aria: Object.singleton "label" g.text
    , onChange: handler_ (toggle g *> unless g.done (if isLast g then Stage.shower else Stage.petalsFrom))
    }

  isLast g = Array.all (\other -> other.done || other.text == g.text) topic.goals
  isWhole = Array.all _.done topic.goals

  toggle g = update topic.slug
    { mark: Just (if (if g.done then topic.status == Learned && not isWhole else topic.status == Learned || isLast g) then "Done" else "Studying")
    , doneGoals: if g.done then Array.delete g.text (goalsDone topic) else Array.snoc (goalsDone topic) g.text
    }

slices :: Topic -> Array Slice
slices topic = map fromPart topic.parts <> if Array.null practice then [] else [ { name: words.parts.practice, goals: practice, lessons: [] } ]
  where
  fromPart part =
    { name: part.name
    , goals: Array.filter (\goal -> Array.elem goal.text part.goals) topic.goals
    , lessons: Array.filter (\lesson -> Array.elem lesson.url part.lessons) topic.lessons
    }
  practice = Array.filter (\goal -> not (Array.any (\part -> Array.elem goal.text part.goals) topic.parts)) topic.goals

looseLessons :: Topic -> Array Lesson
looseLessons topic = Array.filter (\lesson -> not (Array.any (\part -> Array.elem lesson.url part.lessons) topic.parts)) topic.lessons

goalsDone :: Topic -> Array String
goalsDone topic = map _.text (Array.filter _.done topic.goals)
