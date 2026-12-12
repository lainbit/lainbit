module Lainbit.View.Trail (mkTrail) where

import Prelude

import Data.Array as Array
import Data.Maybe (Maybe(..), fromMaybe, maybe)
import Effect (Effect)
import Lainbit.Art (art, edge)
import Lainbit.Dom (reveal)
import Lainbit.Look as Look
import Lainbit.Route (Route(..), href)
import Lainbit.Teachers (Teachers)
import Lainbit.Teachers as Teachers
import Lainbit.Types (Course(..), Roadmap, Status(..), Topic, Track, courseName, statusClass, statusLabel)
import Lainbit.View.Icon as Icon
import Lainbit.View.Parts (Update, goalsDone, partList)
import Lainbit.View.Select (Align(..), select)
import Foreign.Object as Object
import React.Basic (JSX, empty)
import React.Basic.DOM as R
import React.Basic.Events (handler_)
import React.Basic.Hooks (Component, component, useEffect, useState, (/\))
import React.Basic.Hooks as React

type Props =
  { course :: Course
  , plan :: Roadmap
  , teachers :: Teachers
  , prefer :: String -> Maybe String -> Effect Unit
  , update :: Update
  }

mkTrail :: Component Props
mkTrail = component "Trail" \props -> React.do
  unfolded /\ setUnfolded <- useState ""

  useEffect unfolded do
    when (unfolded /= "") (reveal unfoldedId)
    pure (pure unit)

  pure (trail props unfolded \slug -> setUnfolded \current -> if current == slug then "" else slug)

unfoldedId :: String
unfoldedId = "unfolded-topic"

trail :: Props -> String -> (String -> Effect Unit) -> JSX
trail { course, plan: { topics, tracks }, teachers, prefer, update } unfolded unfold = R.div
  { className: "trail"
  , children:
      [ R.header
          { className: "cover tone-green"
          , children:
              [ edge
              , art (if course == Enem then "Geography" else "Foundations")
              , R.h1_ [ R.text (courseName course) ]
              , R.div { className: "actions", children: map courseTab [ Computing, Enem ] }
              ]
          }
      , R.div { className: "subjects", children: map subject (Array.filter (\t -> t.course == course) tracks) }
      ]
  }
  where
  courseTab other = R.a
    { className: if other == course then "choice is-active" else "choice"
    , href: href (Trail other)
    , children: [ R.text (courseName other) ]
    }

  subject :: Track -> JSX
  subject track = R.section
    { key: track.track
    , className: "subject " <> look.tone
    , children:
        [ look.art
        , R.h2_ [ R.text track.name ]
        , R.div
            { className: "subject-detail"
            , children: [ R.p_ [ R.text (show track.learned <> " de " <> show track.total) ], teacherChoice track (Teachers.available inTrack) ]
            }
        , R.ol { className: if Array.length inTrack > 5 then "stops is-long" else "stops", children: map stop inTrack }
        , maybe empty panel (Array.find (\t -> t.slug == unfolded) inTrack)
        ]
    }
    where
    look = Look.track track.track
    inTrack = Array.filter (\t -> t.track == track.track) topics

  panel topic = R.section
    { id: unfoldedId
    , key: topic.slug
    , className: "unfolded"
    , children:
        [ R.header_
            [ R.h3_ [ R.text topic.title ]
            , R.a { className: "button", href: href (Topic topic.slug), children: [ R.text "Abrir com notas" ] }
            , R.button { type: "button", title: "Fechar", onClick: handler_ (unfold topic.slug), children: [ Icon.close ] }
            , R.p_ [ R.text topic.summary ]
            ]
        , partList { update, favourite: Teachers.preferred teachers topic.track } topic
        ]
    }

  stop :: Topic -> JSX
  stop topic = R.li
    { key: topic.slug
    , children:
        [ R.button
            { type: "button"
            , className: "stop " <> statusClass topic.status <> (if topic.slug == unfolded then " is-unfolded" else "")
            , title: statusLabel topic.status
            , _aria: Object.singleton "expanded" (if topic.slug == unfolded then "true" else "false")
            , onClick: handler_ (unfold topic.slug)
            , children:
                [ R.span { className: "stop-mark", children: [ markOf topic.status ] }
                , R.span { className: "stop-name", children: [ R.text topic.title, progressOf topic ] }
                ]
            }
        ]
    }

  progressOf topic
    | topic.status == Learned || Array.null (goalsDone topic) = empty
    | otherwise = R.small_ [ R.text (show (Array.length (goalsDone topic)) <> " de " <> show (Array.length topic.goals)) ]

  teacherChoice track names
    | Array.null names = empty
    | otherwise = select
        { id: ""
        , className: "teacher-choice"
        , label: "Professor preferido em " <> track.name
        , align: Start
        , value: fromMaybe "" (Teachers.preferred teachers track.track)
        , options: [ { value: "", label: "Qualquer professor", hint: "" } ] <> map teacherOption names
        , onChange: \name -> prefer track.track (if name == "" then Nothing else Just name)
        }

  teacherOption name = { value: name, label: name, hint: "" }

markOf :: Status -> JSX
markOf = case _ of
  Learned -> Icon.check
  Learning -> art "bit"
  _ -> empty
