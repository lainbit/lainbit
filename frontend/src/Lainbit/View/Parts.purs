module Lainbit.View.Parts (Update, partList, goalsDone, duration) where

import Prelude

import Data.Array as Array
import Data.Maybe (Maybe(..), fromMaybe)
import Data.String (Pattern(..), split)
import Effect (Effect)
import Lainbit.Stage as Stage
import Lainbit.Teachers as Teachers
import Lainbit.Types (Goal, Lesson, Status(..), Topic, TopicUpdate)
import Lainbit.View.Icon as Icon
import React.Basic (JSX, empty)
import React.Basic.DOM as R
import React.Basic.Events (handler_)

type Update = String -> TopicUpdate -> Effect Unit

type Slice = { name :: String, goals :: Array Goal, lessons :: Array Lesson }

partList :: { update :: Update, favourite :: Maybe String } -> Topic -> JSX
partList { update, favourite } topic = R.div { className: "parts", children: map slice (slices topic) }
  where
  slice :: Slice -> JSX
  slice { name, goals, lessons } = R.section
    { key: name
    , className: if Array.all _.done goals then "part is-whole" else "part"
    , children:
        [ R.h3_ [ R.text name, R.span_ [ R.text (show (Array.length (Array.filter _.done goals)) <> "/" <> show (Array.length goals)) ] ]
        , R.ul { className: "goals", children: map goal goals }
        , if Array.null lessons then empty
          else R.ul { className: "clips", children: map clip (Teachers.arranged favourite lessons) }
        ]
    }

  goal :: Goal -> JSX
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

  clip :: Lesson -> JSX
  clip lesson = R.li
    { key: lesson.url
    , children:
        [ R.a
            { href: lesson.url
            , target: "_blank"
            , rel: "noreferrer"
            , title: lesson.title <> ", com " <> lesson.teacher
            , children:
                [ Icon.play
                , R.span { className: "clip-title", children: [ R.text (short lesson.title) ] }
                , R.span { className: "clip-length", children: [ R.text (duration lesson.minutes) ] }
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
slices topic = map fromPart topic.parts <> if Array.null practice then [] else [ { name: "Na prática", goals: practice, lessons: [] } ]
  where
  fromPart part =
    { name: part.name
    , goals: Array.filter (\goal -> Array.elem goal.text part.goals) topic.goals
    , lessons: Array.filter (\lesson -> Array.elem lesson.url part.lessons) topic.lessons
    }
  practice = Array.filter (\goal -> not (Array.any (\part -> Array.elem goal.text part.goals) topic.parts)) topic.goals

goalsDone :: Topic -> Array String
goalsDone topic = map _.text (Array.filter _.done topic.goals)

short :: String -> String
short title = fromMaybe title (Array.head (split (Pattern " · ") title))

duration :: Int -> String
duration minutes
  | minutes < 60 = show minutes <> " min"
  | minutes `mod` 60 == 0 = show (minutes / 60) <> " h"
  | otherwise = show (minutes / 60) <> " h " <> (if minutes `mod` 60 < 10 then "0" else "") <> show (minutes `mod` 60)
