module Lainbit.View.Exam.Subjects (mkSubjects) where

import Prelude

import Data.Array as Array
import Data.Maybe (Maybe(..), fromMaybe, isJust, maybe)
import Foreign.Object as Object
import Lainbit.Art (art, edge)
import Lainbit.Exam (areas, focusOf, isFinished, isOpen, reshape, weakest)
import Lainbit.Look as Look
import Lainbit.Route (Corner(..), Route(..), href)
import Lainbit.Stage as Stage
import Lainbit.Types (Status(..), Topic, Track)
import Lainbit.View.Exam.Desk (Desk, strip, waitOf)
import Lainbit.View.Icon as Icon
import Lainbit.View.Select (Align(..), select)
import React.Basic (empty)
import React.Basic.DOM as R
import React.Basic.Events (handler_)
import React.Basic.Hooks (Component, component, useState, (/\))
import React.Basic.Hooks as React

mkSubjects :: Component Desk
mkSubjects = component "ExamSubjects" \desk -> React.do
  unfolded /\ setUnfolded <- useState ([] :: Array String)

  let
    weak = weakest desk.plan
    weakName = weak >>= \id -> Array.find (\area -> area.id == id) areas

    toggle track = setUnfolded \names -> if Array.elem track names then Array.delete track names else Array.snoc names track

    focus track = select
      { id: ""
      , className: "focus-choice"
      , label: "Quanto " <> track.name <> " aparece no plano"
      , align: End
      , value: show (focusOf desk.plan track.track)
      , options:
          [ { value: "200", label: "Priorizar", hint: "" }
          , { value: "100", label: "Normal", hint: "" }
          , { value: "0", label: "Fora do plano", hint: "" }
          ]
      , onChange: \value -> desk.revise \plan -> reshape desk.day desk.topics
          (plan { focus = Object.insert track.track (if value == "200" then 200 else if value == "0" then 0 else 100) plan.focus })
      }

    learn topic = do
      unless (isFinished topic) Stage.petalsFrom
      desk.update topic.slug
        { mark: if isFinished topic then Just "Studying" else Just "Done"
        , doneGoals: if isFinished topic && Array.all _.done topic.goals then [] else map _.text (Array.filter _.done topic.goals)
        }

    subject :: Track -> _
    subject track =
      let
        look = Look.track track.track
        own = Array.filter (\topic -> topic.track == track.track) desk.topics
        isUnfolded = Array.elem track.track unfolded
      in
        R.section
          { key: track.track
          , className: "exam-course " <> look.tone <> (if isUnfolded then " is-open" else "") <> (if focusOf desk.plan track.track == 0 then " is-out" else "")
          , children:
              [ R.div
                  { className: "course-head"
                  , children:
                      [ look.art
                      , R.div
                          { className: "course-text"
                          , children:
                              [ R.h2_
                                  [ R.button
                                      { type: "button"
                                      , _aria: Object.singleton "expanded" (if isUnfolded then "true" else "false")
                                      , onClick: handler_ (toggle track.track)
                                      , children: [ R.text track.name, Icon.chevron ]
                                      }
                                  ]
                              , R.div
                                  { className: "bears"
                                  , role: "img"
                                  , _aria: Object.singleton "label" (show (Array.length (Array.filter isFinished own)) <> " de " <> show (Array.length own) <> " assuntos")
                                  , onClick: handler_ (toggle track.track)
                                  , children: map bear own
                                  }
                              ]
                          }
                      , focus track
                      ]
                  }
              , if isUnfolded then R.ul { className: "course-topics", children: map row own } else empty
              ]
          }

    bear topic = R.span { key: topic.slug, className: "bear " <> stateOf topic, title: topic.title }

    stateOf :: Topic -> String
    stateOf topic
      | isFinished topic = "is-learned"
      | topic.status == Learning || Array.any _.done topic.goals = "is-learning"
      | isOpen desk.topics topic = "is-open"
      | otherwise = "is-ahead"

    row topic = R.li
      { key: topic.slug
      , children:
          [ R.input
              { type: "checkbox"
              , checked: isFinished topic
              , _aria: Object.singleton "label" ("Já sei " <> topic.title)
              , onChange: handler_ (learn topic)
              }
          , R.a { href: href (Topic topic.slug), children: [ R.text topic.title ] }
          , noteOf topic
          ]
      }

    noteOf topic
      | isFinished topic = maybe empty note (waitOf desk topic.slug)
      | stateOf topic == "is-learning" = note "estudando"
      | otherwise = empty

    note text = R.span { className: "muted", children: [ R.text text ] }

  pure $ R.div
    { className: "exam"
    , children:
        [ R.header
            { className: "cover tone-yellow"
            , children:
                [ edge
                , art "Portuguese"
                , R.h1_ [ R.text "Matérias" ]
                , R.p_ [ R.text (if isJust weakName then "No último simulado você errou mais em " <> fromMaybe "" (_.name <$> weakName) <> ", então ela aparece mais no plano." else "Marque o que você já sabe e o plano pula.") ]
                ]
            }
        , strip Subjects
        , R.div { className: "courses", children: map subject desk.tracks }
        ]
    }
