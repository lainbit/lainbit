module Lainbit.View.Exam.Mocks (mkMocks) where

import Prelude

import Data.Array as Array
import Data.Foldable (maximum, minimum)
import Data.Int (toNumber)
import Data.Maybe (Maybe(..), fromMaybe, maybe)
import Data.String (joinWith, trim)
import Foreign.Object as Object
import Lainbit.Art (art, edge)
import Lainbit.Dom (onEdit)
import Lainbit.Exam (Mock, Part, areas, hitsOf, percentOf, roster, totalOf)
import Lainbit.Exam.Days (brief, fromIso, toIso)
import Lainbit.Exam.Store as Store
import Lainbit.Route (Corner(..))
import Lainbit.Stage as Stage
import Lainbit.View.Exam.Desk (Desk, strip)
import Lainbit.View.Exam.Logo (logo)
import Lainbit.View.Icon as Icon
import React.Basic (JSX, empty)
import React.Basic.DOM as R
import React.Basic.DOM.Events (preventDefault)
import React.Basic.DOM.SVG as SVG
import React.Basic.Events (handler, handler_)
import React.Basic.Hooks (Component, component, useState', (/\))
import React.Basic.Hooks as React

type Draft = { name :: String, parts :: Array Part, essay :: Int }

mkMocks :: Component Desk
mkMocks = component "ExamMocks" \desk -> React.do
  chosen /\ setChosen <- useState' (maybe "enem" _.id (Array.head desk.plan.exams))
  draft /\ setDraft <- useState' (Nothing :: Maybe Draft)

  let
    { plan } = desk
    sheet = fromMaybe { id: chosen, name: chosen, parts: [], papers: Nothing } (Array.find (\one -> one.id == chosen) roster)
    mocks = Array.sortWith _.day (Array.filter (\mock -> mock.exam == chosen) plan.mocks)
    goal = fromMaybe 0 (Object.lookup chosen plan.goals)
    isEnem = chosen == "enem"

    blankDraft = { name: "", parts: map (\part -> if part.total == 0 then part { total = maybe 0 totalOf (Array.last mocks) } else part) sheet.parts, essay: 0 }

    isValid parts = Array.any (\part -> part.right > 0) parts && Array.all (\part -> part.total > 0 && part.right <= part.total) parts

    save { name, parts, essay } = do
      id <- Store.freshId
      Stage.petalsFrom
      desk.touch
      desk.revise \now -> now { mocks = Array.snoc now.mocks { id, day: toIso desk.day, exam: chosen, name: trim name, parts, essay: if essay > 0 then Just (min 1000 essay) else Nothing } }
      setDraft Nothing

    examTab exam = R.button
      { key: exam.id
      , type: "button"
      , className: "exam-chip exam-tab" <> if exam.id == chosen then " is-active" else ""
      , onClick: handler_ (setChosen exam.id *> setDraft Nothing)
      , children: [ logo exam.id, R.text exam.name ]
      }

    number label value change = R.input
      { type: "text", inputMode: "numeric", className: "number", title: label, value: if value == 0 then "" else show value, placeholder: "0", onChange: Store.onNumber change }

    partField now index part = R.li
      { key: part.area
      , className: toneOf part.area
      , children:
          [ R.span_ [ R.text (nameOf part.area) ]
          , number ("Acertos em " <> nameOf part.area) part.right (\value -> setPart now index part { right = value })
          , if isEnem then R.span { className: "muted", children: [ R.text ("de " <> show part.total) ] }
            else R.span { className: "muted", children: [ R.text "de ", number "Total de questões" part.total (\value -> setPart now index part { total = value }) ] }
          ]
      }

    setPart now index part = setDraft (Just (now { parts = fromMaybe now.parts (Array.updateAt index part now.parts) }))

    form now = R.form
      { className: "mock-form"
      , onSubmit: handler preventDefault \_ -> when (isValid now.parts) (save now)
      , children:
          [ R.input { type: "text", className: "mock-name", value: now.name, title: "Nome do simulado", placeholder: "Qual prova? Enem 2023, simulado da escola...", onChange: onEdit \edit -> setDraft (Just (now { name = edit.value })) }
          , R.ul_ (Array.mapWithIndex (partField now) now.parts <> if isEnem then [ essayField now ] else [])
          , R.div
              { className: "essay-tools"
              , children:
                  [ R.button { type: "submit", className: "primary", disabled: not (isValid now.parts), children: [ R.text "Guardar" ] }
                  , R.button { type: "button", className: "quiet", onClick: handler_ (setDraft Nothing), children: [ R.text "Deixar para lá" ] }
                  ]
              }
          ]
      }

    essayField now = R.li
      { key: "essay"
      , className: "tone-coral"
      , children:
          [ R.span_ [ R.text "Redação" ]
          , number "Nota da redação" now.essay (\value -> setDraft (Just (now { essay = value })))
          , R.span { className: "muted", children: [ R.text "de 1000" ] }
          ]
      }

    total = maybe (if isEnem then 180 else 0) totalOf (Array.last mocks)

    goalView
      | total == 0 = empty
      | otherwise = R.label
          { className: "mock-goal"
          , children:
              [ R.text "Minha meta"
              , number "Meta de acertos" goal (\value -> desk.revise \now -> now { goals = Object.insert chosen (min total value) now.goals })
              , R.span { className: "muted", children: [ R.text ("de " <> show total) ] }
              ]
          }

    mockRow mock = R.li
      { key: mock.id
      , children:
          [ R.span { className: "theme-source", children: [ R.text (maybe "" brief (fromIso mock.day)) ] }
          , R.div_
              [ R.strong_ [ R.text (if mock.name == "" then "Simulado" else mock.name) ]
              , R.div { className: "mock-parts", children: if Array.length mock.parts > 1 then map partView mock.parts <> maybe [] (\value -> [ scoreView "tone-coral" "Redação" value ]) mock.essay else [] }
              ]
          , R.span { className: "mock-hits", children: [ R.strong_ [ R.text (show (hitsOf mock)) ], R.text (" de " <> show (totalOf mock)) ] }
          , R.button { type: "button", className: "quiet", title: "Apagar " <> mock.name, onClick: handler_ (desk.revise \now -> now { mocks = Array.filter (\other -> other.id /= mock.id) now.mocks }), children: [ Icon.close ] }
          ]
      }

    partView part = scoreView (toneOf part.area) (nameOf part.area) part.right

    scoreView tone name value = R.span { key: name, className: "mock-part " <> tone, children: [ R.span { className: "plan-bear" }, R.text (name <> " " <> show value) ] }

  pure $ R.div
    { className: "exam"
    , children:
        [ R.header
            { className: "cover tone-blue"
            , children:
                [ edge
                , art "SchoolMath"
                , R.h1_ [ R.text "Simulados" ]
                , R.p_ [ R.text "Faça uma prova antiga com tempo, corrija e anote quantas acertou." ]
                , if draft == Nothing then R.div
                    { className: "actions"
                    , children: [ R.button { className: "primary", type: "button", onClick: handler_ (setDraft (Just blankDraft)), children: [ R.text "Anotar um simulado" ] } ]
                    }
                  else empty
                ]
            }
        , strip Mocks
        , R.div
            { className: "sheet tone-blue"
            , children:
                [ if Array.length plan.exams > 1 then R.div { className: "exam-chips", children: map examTab plan.exams } else empty
                , maybe empty form draft
                , if Array.null mocks then empty else climb goal total mocks
                , goalView
                , if Array.null mocks then empty else R.ul { className: "mock-list", children: map mockRow (Array.reverse mocks) }
                , maybe empty (\papers -> R.p { className: "exam-name", children: [ if Array.length plan.exams > 1 then empty else logo chosen, R.a { href: papers.url, target: "_blank", rel: "noreferrer", children: [ R.text papers.label ] } ] }) sheet.papers
                ]
            }
        ]
    }

nameOf :: String -> String
nameOf id = maybe "Acertos" _.name (Array.find (\area -> area.id == id) areas)

toneOf :: String -> String
toneOf id = maybe "tone-blue" _.tone (Array.find (\area -> area.id == id) areas)

climb :: Int -> Int -> Array Mock -> JSX
climb goal total mocks
  | Array.length mocks < 2 = empty
  | otherwise = R.figure
      { className: "climb"
      , _aria: Object.singleton "label" ("Acertos em cada simulado: " <> joinWith ", " (map (show <<< hitsOf) mocks))
      , children:
          [ SVG.svg
              { viewBox: "0 0 100 100"
              , preserveAspectRatio: "none"
              , children:
                  [ if goal == 0 then empty else SVG.line { className: "climb-goal", x1: "0", x2: "100", y1: show (yOf goalPercent), y2: show (yOf goalPercent) }
                  , SVG.polyline { className: "climb-path", points: joinWith " " (Array.mapWithIndex (\index mock -> show (xOf index) <> "," <> show (yOf (toNumber (percentOf mock)))) mocks) }
                  ]
              }
          , if goal == 0 then empty else R.span { className: "climb-label", style: R.css { top: percent (yOf goalPercent) }, children: [ R.text ("meta " <> show goal) ] }
          ] <> Array.mapWithIndex point mocks
      }
  where
  goalPercent = 100.0 * toNumber goal / toNumber (max 1 total)
  values = map (toNumber <<< percentOf) mocks <> if goal == 0 then [] else [ goalPercent ]
  low = fromMaybe 0.0 (minimum values)
  high = max (low + 10.0) (fromMaybe 100.0 (maximum values))
  yOf value = 88.0 - (value - low) / (high - low) * 68.0
  last = Array.length mocks - 1
  xOf index = 6.0 + 86.0 * toNumber index / toNumber last
  percent value = show value <> "%"

  point index mock = R.span
    { key: mock.id
    , className: "climb-point" <> if index == last then " is-last" else if index == 0 then " is-first" else ""
    , style: R.css { left: percent (xOf index), top: percent (yOf (toNumber (percentOf mock))) }
    , tabIndex: 0
    , title: mock.name
    , children: [ R.span { className: "climb-bear" }, R.span { className: "climb-value", children: [ R.text (show (hitsOf mock)) ] } ]
    }
