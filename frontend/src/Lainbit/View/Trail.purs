module Lainbit.View.Trail (mkTrail) where

import Prelude

import Control.Alt ((<|>))
import Data.Array as Array
import Data.Maybe (Maybe(..), fromMaybe, isNothing, maybe)
import Data.String (joinWith)
import Effect (Effect)
import Lainbit.Art (art, edge)
import Lainbit.Dom (reveal)
import Lainbit.Look as Look
import Lainbit.Route (Route(..), href)
import Lainbit.Teachers (Teachers)
import Lainbit.Teachers as Teachers
import Lainbit.Types (Course(..), Roadmap, Status(..), Topic, Track, statusClass, statusLabel)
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
import Lainbit.Words.Study (words)

type Props =
  { course :: Course
  , track :: String
  , plan :: Roadmap
  , teachers :: Teachers
  , prefer :: String -> Maybe String -> Effect Unit
  , update :: Update
  , classroom :: Classroom
  , questionsFor :: String -> Int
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
trail { course, track: wanted, plan: { topics, tracks }, teachers, prefer, update, classroom, questionsFor } unfolded unfold = R.div
  { className: "trail"
  , children:
      [ R.header
          { className: "cover " <> cover.tone
          , children:
              [ edge
              , art cover.art
              , R.h1_ [ R.text cover.title ]
              , R.p_ [ R.text cover.lead ]
              , maybe empty begin next
              ]
          }
      , R.nav { className: "area-tiles", style: R.css { "--columns": show (balanced (Array.length own)) }, _aria: Object.singleton "label" words.trail.areas, children: map tile own }
      , R.div { className: "subjects", children: map subject (Array.filter (\t -> t.track == chosen) own) }
      ]
  }
  where
  own = Array.filter (\t -> t.course == course) tracks
  careers = course == CivilService
  cover
    | careers = { tone: "tone-blue", art: "CivilService", title: "Concursos públicos", lead: "Comece pelas básicas, que caem em quase todo edital. Depois escolha a carreira e siga as disciplinas dela, cada uma com um curso gratuito completo." }
    | otherwise = { tone: "tone-green", art: "Foundations", title: words.trail.areas, lead: words.trail.lead (Array.length own) }
  areaRoute = if careers then Careers else Trail
  ours = own >>= \t -> Array.filter (\topic -> topic.track == t.track) topics
  inOrder = Array.sortWith (fromMaybe top <<< _.step) ours
  next = Array.find (\t -> t.status == Learning) inOrder <|> Array.find (\t -> t.status == Available) inOrder
  chosen
    | Array.any (\t -> t.track == wanted) own = wanted
    | otherwise = fromMaybe "" (map _.track next <|> map _.track (Array.head own))

  tile :: Track -> JSX
  tile track = R.a
    { key: track.track
    , className: "area-tile " <> look.tone <> (if track.track == chosen then " is-chosen" else "")
    , href: href (areaRoute track.track)
    , _aria: if track.track == chosen then Object.singleton "current" "page" else Object.empty
    , children:
        [ R.span { className: "area-tile-art", children: [ look.art ] }
        , R.span
            { className: "area-tile-text"
            , children:
                [ R.strong_ [ R.text track.name ]
                , R.small_ [ R.text (words.outOf track.learned (Array.length inTrack)) ]
                , R.span { className: "area-tile-bar", style: R.css { "--done": show (track.learned * 100 / max 1 (Array.length inTrack)) <> "%" } }
                ]
            }
        ]
    }
    where
    look = Look.track track.track
    inTrack = Array.filter (\t -> t.track == track.track) topics

  begin topic = R.div
    { className: "actions"
    , children:
        [ R.a { className: "button primary", href: href (Topic topic.slug), children: [ R.text ((if topic.status == Learning then words.path.continue else words.path.startWith) topic.title) ] }
        , if careers then R.a { className: "button", href: href (Drills ""), children: [ R.text "Treinar com questões de provas" ] } else empty
        ]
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
                    , R.p_ [ R.text (if track.learned == 0 then counted careers inTrack else words.trail.learned track.learned track.total) ]
                    , teacherChoice track (Teachers.available inTrack)
                    ]
                , R.div
                    { className: "path"
                    , style: R.css { "--rows": show (rowsOf (Array.length inTrack)) }
                    , children:
                        [ across (Array.length inTrack)
                        , down (Array.length inTrack)
                        , R.ol { className: "stops", children: Array.mapWithIndex (stop <<< placeOf (Array.length inTrack)) inTrack }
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
            , R.a { className: "button", href: href (Topic topic.slug), children: [ R.text words.trail.open ] }
            , drillButton topic
            , R.button { type: "button", title: words.close, onClick: handler_ (unfold topic.slug), children: [ Icon.close ] }
            , R.p_ [ R.text topic.summary ]
            , before topic
            ]
        , partList { noteOf: Nothing, update, favourite: Teachers.preferred teachers topic.track, classroom } topic
        ]
    }

  stop :: Place -> Topic -> JSX
  stop place topic = R.li
    { key: topic.slug
    , style: R.css { "--column": show (place.column + 1), "--row": show (place.row + 1) }
    , children:
        [ R.button
            { type: "button"
            , className: "stop " <> statusClass topic.status <> (if topic.slug == unfolded then " is-unfolded" else "")
            , title: statusLabel topic.status
            , _aria: Object.singleton "expanded" (if topic.slug == unfolded then "true" else "false")
            , onClick: handler_ (unfold topic.slug)
            , children:
                [ R.span { className: "stop-mark", style: R.css { "--done": show (percent topic) <> "%" }, children: [ R.span { className: "stop-bear" }, maybe empty numbered topic.step, badge topic.status ] }
                , R.span { className: "stop-name", children: [ R.text topic.title, optional topic, progressOf topic ] }
                ]
            }
        ]
    }

  drillButton topic = case questionsFor topic.slug of
    0 -> empty
    count -> R.a { className: "button", href: href (Drills topic.slug), children: [ R.text (if count == 1 then "1 questão" else show count <> " questões") ] }

  numbered step = R.span { className: "stop-step", children: [ R.text (show step) ] }

  optional topic = if isNothing topic.step && not careers then R.small_ [ R.text words.trail.elective ] else empty

  badge = case _ of
    Learned -> R.span { className: "stop-check", children: [ Icon.check ] }
    Learning -> art "bit"
    _ -> empty

  percent topic
    | topic.status == Learned = 100
    | otherwise = Array.length (goalsDone topic) * 100 / max 1 (Array.length topic.goals)

  progressOf topic
    | topic.status == Learned || Array.null (goalsDone topic) = empty
    | otherwise = R.small_ [ R.text (words.outOf (Array.length (goalsDone topic)) (Array.length topic.goals)) ]

  before topic = case Array.filter (\t -> Array.elem t.slug topic.prereqs && t.status /= Learned) topics of
    [] -> empty
    missing -> R.p { className: "unfolded-before", children: [ R.text words.trail.easierAfter ] <> Array.intercalate [ R.text ", " ] (map (\t -> [ R.a { key: t.slug, href: href (Topic t.slug), children: [ R.text t.title ] } ]) missing) }

  teacherChoice track names
    | Array.null names = empty
    | otherwise = select
        { id: ""
        , className: "teacher-choice"
        , label: words.trail.teacher track.name
        , align: Start
        , value: fromMaybe "" (Teachers.preferred teachers track.track)
        , options: [ { value: "", label: words.trail.anyTeacher, hint: "" } ] <> map teacherOption names
        , onChange: \name -> prefer track.track (if name == "" then Nothing else Just name)
        }

  teacherOption name = { value: name, label: name, hint: "" }

counted :: Boolean -> Array Topic -> String
counted careers topics = words.trail.subjects { total: Array.length topics, optional: if careers then 0 else Array.length (Array.filter (isNothing <<< _.step) topics) }

areaId :: String -> String
areaId track = "area-" <> track

type Place = { column :: Int, row :: Int }

rowsOf :: Int -> Int
rowsOf total = (total + 5) / 6

columnsOf :: Int -> Int
columnsOf total = (total + rowsOf total - 1) / max 1 (rowsOf total)

placeOf :: Int -> Int -> Place
placeOf total index = { row, column: if row `mod` 2 == 0 then along else columns - 1 - along }
  where
  columns = max 1 (columnsOf total)
  row = index / columns
  along = index `mod` columns

across :: Int -> JSX
across total = SVG.svg
  { className: "path-across"
  , viewBox: "0 0 " <> show (columnsOf total * 100) <> " " <> show (rowsOf total * rowHeight)
  , preserveAspectRatio: "none"
  , children: [ SVG.path { d: curve } ]
  }
  where
  rowHeight = 214
  pointAt index = { x: place.column * 100 + 50, y: place.row * rowHeight + (if index `mod` 2 == 0 then 88 else 42), row: place.row }
    where
    place = placeOf total index
  curve = "M50 88" <> Array.foldMap bend (Array.range 1 (max 1 (total - 1)))
  bend index
    | index >= total = ""
    | otherwise = " C" <> joinWith " " (map show (pull (pointAt (index - 1)) (pointAt index)))
  pull from to
    | from.row == to.row = [ (from.x + to.x) / 2, from.y, (from.x + to.x) / 2, to.y, to.x, to.y ]
    | otherwise = [ from.x + outward from, from.y, from.x + outward from, to.y, to.x, to.y ]
  outward from = if from.row `mod` 2 == 0 then 68 else -68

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

balanced :: Int -> Int
balanced count = (count + rows - 1) / rows
  where
  rows = max 1 ((count + 5) / 6)
