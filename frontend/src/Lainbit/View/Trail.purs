module Lainbit.View.Trail (mkTrail) where

import Prelude

import Control.Alt ((<|>))
import Data.Array as Array
import Data.Foldable (for_)
import Data.Maybe (Maybe(..), fromMaybe, maybe)
import Data.Nullable (toMaybe)
import Data.String (joinWith)
import Effect (Effect)
import Lainbit.Art (art, edge)
import Lainbit.Browser (Thing, call, get, page, run, thing)
import Lainbit.Dom (reveal)
import Lainbit.Look as Look
import Lainbit.Route (Route(..), href)
import Lainbit.Teachers (Teachers)
import Lainbit.Teachers as Teachers
import Lainbit.Types (Course(..), Roadmap, Status(..), Topic, Track, courseName, statusClass, statusLabel)
import Lainbit.View.Icon as Icon
import Lainbit.View.Lectures (Classroom)
import Lainbit.View.Parts (Update, goalsDone, partList)
import Lainbit.View.Select (Align(..), select)
import Foreign.Object as Object
import React.Basic (JSX, empty)
import React.Basic.DOM as R
import React.Basic.DOM.SVG as SVG
import React.Basic.Events (handler_)
import React.Basic.Hooks (Component, component, useEffect, useState, (/\))
import React.Basic.Hooks as React

type Props =
  { track :: String
  , plan :: Roadmap
  , teachers :: Teachers
  , prefer :: String -> Maybe String -> Effect Unit
  , update :: Update
  , classroom :: Classroom
  }

mkTrail :: Component Props
mkTrail = component "Trail" \props -> React.do
  unfolded /\ setUnfolded <- useState ""

  useEffect unfolded do
    when (unfolded /= "") (reveal unfoldedId)
    pure (pure unit)

  useEffect { track: props.track, isReady: not (Array.null props.plan.tracks) } do
    when (props.track /= "") do
      found <- toMaybe <$> (get "document" page >>= call "getElementById" [ thing (areaId props.track) ])
      for_ (found :: Maybe Thing) (run "scrollIntoView" [ thing { block: "start", behavior: "smooth" } ])
    pure (pure unit)

  pure (trail props unfolded \slug -> setUnfolded \current -> if current == slug then "" else slug)

unfoldedId :: String
unfoldedId = "unfolded-topic"

trail :: Props -> String -> (String -> Effect Unit) -> JSX
trail { plan: { topics, tracks }, teachers, prefer, update, classroom } unfolded unfold = R.div
  { className: "trail"
  , children:
      [ R.header
          { className: "cover tone-green"
          , children:
              [ edge
              , art "Functional"
              , R.h1_ [ R.text (courseName Computing) ]
              , R.p_ [ R.text "Comece pelos fundamentos. Cada assunto que você aprende abre os próximos." ]
              , maybe empty begin next
              ]
          }
      , R.div { className: "subjects", children: map subject own }
      ]
  }
  where
  own = Array.filter (\t -> t.course == Computing) tracks
  ours = own >>= \t -> Array.filter (\topic -> topic.track == t.track) topics
  next = Array.find (\t -> t.status == Learning) ours <|> Array.find (\t -> t.status == Available) ours

  begin topic = R.div
    { className: "actions"
    , children: [ R.a { className: "button primary", href: href (Topic topic.slug), children: [ R.text ((if topic.status == Learning then "Continuar " else "Começar por ") <> topic.title) ] } ]
    }

  subject :: Track -> JSX
  subject track = R.section
    { key: track.track
    , id: areaId track.track
    , className: "subject " <> look.tone
    , children:
        [ R.div
            { className: "area"
            , children:
                [ R.header_
                    [ R.h2_ [ R.text track.name ]
                    , R.p_ [ R.text (if track.learned == 0 then counted track.total else show track.learned <> " de " <> show track.total <> " aprendidos") ]
                    , teacherChoice track (Teachers.available inTrack)
                    ]
                , R.div
                    { className: "path"
                    , children:
                        [ across (Array.length inTrack)
                        , down (Array.length inTrack)
                        , R.ol { className: "stops", children: map stop inTrack }
                        ]
                    }
                , look.art
                ]
            }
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
            , before topic
            ]
        , partList { update, favourite: Teachers.preferred teachers topic.track, classroom } topic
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
                [ R.span { className: "stop-mark", style: R.css { "--done": show (percent topic) <> "%" }, children: [ R.span { className: "stop-bear" }, badge topic.status ] }
                , R.span { className: "stop-name", children: [ R.text topic.title, progressOf topic ] }
                ]
            }
        ]
    }

  badge = case _ of
    Learned -> R.span { className: "stop-check", children: [ Icon.check ] }
    Learning -> art "bit"
    _ -> empty

  percent topic
    | topic.status == Learned = 100
    | otherwise = Array.length (goalsDone topic) * 100 / max 1 (Array.length topic.goals)

  progressOf topic
    | topic.status == Learned || Array.null (goalsDone topic) = empty
    | otherwise = R.small_ [ R.text (show (Array.length (goalsDone topic)) <> " de " <> show (Array.length topic.goals)) ]

  before topic = case Array.filter (\t -> Array.elem t.slug topic.prereqs && t.status /= Learned) topics of
    [] -> empty
    missing -> R.p { className: "unfolded-before", children: [ R.text "Fica mais fácil depois de " ] <> Array.intercalate [ R.text ", " ] (map (\t -> [ R.a { key: t.slug, href: href (Topic t.slug), children: [ R.text t.title ] } ]) missing) }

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

counted :: Int -> String
counted total = if total == 1 then "1 assunto" else show total <> " assuntos"

areaId :: String -> String
areaId track = "area-" <> track

across :: Int -> JSX
across total = SVG.svg
  { className: "path-across"
  , viewBox: "0 0 " <> show (total * 100) <> " 130"
  , preserveAspectRatio: "none"
  , children: [ SVG.path { d: curve } ]
  }
  where
  heightAt index = if index `mod` 2 == 0 then 88 else 42
  curve = "M50 88" <> Array.foldMap bend (Array.range 1 (max 1 (total - 1)))
  bend index
    | index >= total = ""
    | otherwise = " C" <> joinWith " " (map show [ index * 100, heightAt (index - 1), index * 100, heightAt index, index * 100 + 50, heightAt index ])

down :: Int -> JSX
down total = SVG.svg
  { className: "path-down"
  , viewBox: "0 0 130 " <> show (total * 102)
  , children: [ SVG.path { d: curve } ]
  }
  where
  sideAt index = if index `mod` 2 == 0 then 38 else 76
  curve = "M38 51" <> Array.foldMap bend (Array.range 1 (max 1 (total - 1)))
  bend index
    | index >= total = ""
    | otherwise = " C" <> joinWith " " (map show [ sideAt (index - 1), index * 102, sideAt index, index * 102, sideAt index, index * 102 + 51 ])
