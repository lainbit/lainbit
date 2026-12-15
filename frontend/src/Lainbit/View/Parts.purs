module Lainbit.View.Parts (Update, Slice, partList, goalList, slices, looseLessons, goalsDone) where

import Prelude

import Data.Array as Array
import Data.Maybe (Maybe(..))
import Effect (Effect)
import Lainbit.Stage as Stage
import Lainbit.Teachers as Teachers
import Lainbit.Types (Goal, Lesson, Status(..), Topic, TopicUpdate)
import Lainbit.View.Lectures (Classroom, lectureList)
import React.Basic (JSX, empty)
import React.Basic.DOM as R
import React.Basic.Events (handler_)
import Lainbit.Words.Study (words)

type Update = String -> TopicUpdate -> Effect Unit

type Slice = { name :: String, goals :: Array Goal, lessons :: Array Lesson }

partList :: { update :: Update, favourite :: Maybe String, classroom :: Classroom } -> Topic -> JSX
partList { update, favourite, classroom } topic = R.div { className: "parts", children: map slice (slices topic) <> [ loose ] }
  where
  slice :: Slice -> JSX
  slice { name, goals, lessons } = R.section
    { key: name
    , className: if Array.all _.done goals then "part is-whole" else "part"
    , children:
        [ R.h3_ [ R.text name, R.span_ [ R.text (show (Array.length (Array.filter _.done goals)) <> "/" <> show (Array.length goals)) ] ]
        , goalList update topic goals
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

goalList :: Update -> Topic -> Array Goal -> JSX
goalList update topic goals = R.ul { className: "goals", children: map goal goals }
  where
  goal g = R.li
    { key: g.text
    , children:
        [ R.label
            { className: if g.done then "is-done" else ""
            , children:
                [ R.input { type: "checkbox", checked: g.done, onChange: handler_ (toggle g *> unless g.done (if isLast g then Stage.shower else Stage.petalsFrom)) }
                , R.span_ [ R.text g.text ]
                ]
            }
        ]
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
