module Lainbit.View.Topic
  ( topicPage
  , courseTopics
  ) where

import Prelude

import Data.Array as Array
import Data.Maybe (Maybe(..), maybe)
import Effect (Effect)
import Lainbit.Art (edge)
import Lainbit.Dom (startWriting)
import Lainbit.Look as Look
import Lainbit.Route (Route(..), href)
import Lainbit.Stage as Stage
import Lainbit.Teachers (Teachers)
import Lainbit.Teachers as Teachers
import Lainbit.View.Icon as Icon
import Lainbit.View.Parts (Update, duration, goalsDone, partList)
import Lainbit.Types (Course(..), Lesson, Resource, Roadmap, Status(..), Topic, courseName)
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
  , prefer :: String -> Maybe String -> Effect Unit
  , returning :: Topic -> JSX
  , notes :: JSX
  }

topicPage :: Props -> Topic -> JSX
topicPage { plan, update, teachers, prefer, returning, notes } topic = R.article
  { className: "topic " <> look.tone
  , children:
      [ R.header
          { className: "cover"
          , children:
              [ edge
              , R.a { href: href (Trail course), children: [ R.text (courseName course) ] }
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
              [ partList { update, favourite } topic
              , R.section { id: notesId, className: "topic-notes", children: [ R.h2_ [ R.text "Suas notas" ], notes ] }
              , R.section
                  { className: "panel"
                  , children:
                      [ R.h2_ [ R.text "Projeto" ]
                      , R.p_ [ R.text topic.project ]
                      ] <> reading
                  }
              , lessons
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

  reading
    | Array.null topic.resources = []
    | otherwise =
        [ R.h2_ [ R.text "Para ler" ]
        , R.ul { className: "resources", children: map resource topic.resources }
        ]

  favourite = Teachers.preferred teachers topic.track

  lessons
    | Array.null others = empty
    | otherwise = R.section_
        [ R.h2_ [ R.text (if Array.length others == Array.length topic.lessons then "Aulas grátis" else "Mais aulas") ]
        , R.ul { className: "lessons", children: map lesson (Teachers.arranged favourite others) }
        ]

  others = Array.filter (\l -> not (Array.any (\part -> Array.elem l.url part.lessons) topic.parts)) topic.lessons

  lesson :: Lesson -> JSX
  lesson l = R.li
    { key: l.url
    , className: if chosen then "is-preferred" else ""
    , children:
        [ R.a
            { href: l.url
            , target: "_blank"
            , rel: "noreferrer"
            , children:
                [ R.span { className: "play", children: [ Icon.play ] }
                , R.span_ [ R.strong_ [ R.text l.title ], R.span_ [ R.text (l.teacher <> ", " <> duration l.minutes) ] ]
                ]
            }
        , R.button
            { type: "button"
            , title: (if chosen then "Não preferir mais " else "Preferir ") <> l.teacher <> " nesta matéria"
            , onClick: handler_ (prefer topic.track (if chosen then Nothing else Just l.teacher))
            , children: [ Icon.heart ]
            }
        ]
    }
    where
    chosen = favourite == Just l.teacher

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

  actions = statusActions <>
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
