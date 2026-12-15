module Lainbit.View.Topic
  ( topicPage
  , courseTopics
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
import Lainbit.Types (Course(..), Resource, Roadmap, Status(..), Topic, courseName)
import React.Basic (JSX, empty)
import React.Basic.DOM as R
import React.Basic.Events (handler_)

courseTopics :: Course -> Roadmap -> Array Topic
courseTopics course plan = Array.filter (\t -> Array.elem t.track inCourse) plan.topics
  where
  inCourse = map _.track (Array.filter (\t -> t.course == course) plan.tracks)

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
              , R.a { href: href (if course == Enem then Exam Subjects else Trail topic.track), children: [ R.text (courseName course) ] }
              , R.h1_ [ R.text topic.title ]
              , R.p_ [ R.text topic.summary ]
              , R.div { className: "actions", children: actions }
              , if topic.status == Learned then returning topic else empty
              , look.art
              ]
          }
      , R.div
          { className: "topic-body"
          , children:
              [ partList { update, favourite, classroom } topic
              , R.section { id: notesId, className: "topic-notes", children: [ R.h2_ [ R.text "Suas notas" ], notes ] }
              , practice
              , R.section
                  { className: "panel"
                  , children:
                      [ R.h2_ [ R.text "Projeto" ]
                      , R.p_ [ R.text topic.project ]
                      ] <> reading
                  }
              , neighbours "Antes deste" (Array.filter (\t -> Array.elem t.slug topic.prereqs) plan.topics)
              , neighbours "Depois deste" (Array.filter (\t -> Array.elem topic.slug t.prereqs) plan.topics)
              ]
          }
      ]
  }
  where
  look = Look.track topic.track
  course = maybe Computing _.course (Array.find (\t -> t.track == topic.track) plan.tracks)
  learn = Stage.shower *> mark (Just "Done")
  mark value = update topic.slug { mark: value, doneGoals: goalsDone topic }

  practice
    | questions == 0 || course /= Enem = empty
    | otherwise = R.section_
        [ R.h2_ [ R.text "Questões deste tópico" ]
        , R.p_
            [ R.a
                { href: href (Exam (Questions topic.slug))
                , children: [ R.text (if questions == 1 then "Responder 1 questão do Enem" else "Responder " <> show questions <> " questões do Enem") ]
                }
            ]
        ]

  reading
    | Array.null topic.resources = []
    | otherwise =
        [ R.h2_ [ R.text "Para ler" ]
        , R.ul { className: "resources", children: map resource topic.resources }
        ]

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
    { className: "button"
    , href: href (roomOf topic lesson)
    , title: lesson.title
    , children:
        [ Icon.play
        , R.text (if Lessons.resumeAt classroom.visits lesson == Nothing then "Assistir" else "Continuar a aula")
        , R.small_ [ R.text (show (Lessons.seen classroom.visits ordered) <> "/" <> show (Array.length ordered)) ]
        ]
    }

  actions = statusActions <> Array.fromFoldable (watch <$> Lessons.upcoming classroom.visits ordered) <>
    [ button "Anotar" "" (startWriting notesId) ]

  notesId = "topic-notes"

  statusActions = case topic.status of
    Learned -> [ button "Voltar a estudar" "" (mark (Just "Studying")) ]
    Learning ->
      [ button "Marcar como aprendido" "primary" learn
      , button "Recomeçar" "" (update topic.slug { mark: Nothing, doneGoals: [] })
      ]
    _ ->
      [ button "Começar a estudar" "primary" (mark (Just "Studying"))
      , button "Já sei isso" "" learn
      ]

  button label kind effect = R.button
    { className: kind, type: "button", onClick: handler_ effect, children: [ R.text label ] }
