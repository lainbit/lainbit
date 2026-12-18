module Lainbit.View.Parts (Update, Slice, Jotting, ItemNote, partList, itemPage, notePages, jotTools, goalList, slices, looseLessons, goalsDone) where

import Prelude

import Data.Array as Array
import Data.Maybe (Maybe(..), maybe)
import Effect (Effect)
import Foreign.Object as Object
import Lainbit.Stage as Stage
import Lainbit.Teachers as Teachers
import Lainbit.Types (Goal, Lesson, Status(..), Topic, TopicUpdate)
import Lainbit.View.Icon as Icon
import Lainbit.View.Lectures (Classroom, lectureList)
import React.Basic (JSX, empty)
import React.Basic.DOM as R
import React.Basic.Events (handler_)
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

partList :: { noteOf :: Maybe (String -> ItemNote), update :: Update, favourite :: Maybe String, classroom :: Classroom } -> Topic -> JSX
partList { noteOf, update, favourite, classroom } topic = R.div { className: "parts", children: map slice (slices topic) <> [ loose ] }
  where
  slice :: Slice -> JSX
  slice { name, goals, lessons } = R.section
    { key: name
    , className: if Array.all _.done goals then "part is-whole" else "part"
    , children:
        [ R.h3_ [ R.text name, R.span_ [ R.text (show (Array.length (Array.filter _.done goals)) <> "/" <> show (Array.length goals)) ] ]
        , goalList { update, noteOf } topic goals
        , lectures lessons
        ]
    }

  loose = case looseLessons topic of
    [] -> empty
    others -> R.section
      { key: "loose-lessons"
      , className: "part"
      , children: [ R.h3_ [ R.text (if Array.length others == Array.length topic.lessons then words.parts.lectures else words.parts.more) ], lectures others ]
      }

  lectures lessons
    | Array.null lessons = empty
    | otherwise = lectureList classroom topic (Teachers.arranged favourite lessons)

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
