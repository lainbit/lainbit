module Lainbit.View.Exam.Dates (mkDates, alertList) where

import Prelude

import Data.Array as Array
import Data.Foldable (for_)
import Data.Int as Int
import Data.Maybe (maybe)
import Data.String (take)
import Lainbit.Art (art, edge)
import Lainbit.Exam (Step(..), Upcoming, alerts, roster, stepName, steps, upcoming, whenLeft)
import Lainbit.Exam.Days (Day, fromParts, monthLength, monthName, monthNames, parts, weekdayName, weekdayOf, toIso)
import Lainbit.Exam.Store as Store
import Lainbit.Route (Corner(..), Route(..), href)
import Lainbit.View.Exam.Desk (Desk, strip)
import Lainbit.View.Exam.Logo (logo)
import Lainbit.View.Icon as Icon
import Lainbit.View.Select (Align(..), select)
import React.Basic (JSX, empty)
import React.Basic.DOM as R
import React.Basic.Events (handler_)
import React.Basic.Hooks (Component, component, useState', (/\))
import React.Basic.Hooks as React

type Draft = { exam :: String, step :: Step, day :: Day, warn :: Int }

mkDates :: Component Desk
mkDates = component "ExamDates" \desk -> React.do
  draft /\ setDraft <- useState' { exam: maybe "enem" _.id (Array.head desk.plan.exams), step: Signup, day: desk.day + 30, warn: 7 }

  let
    all = upcoming desk.day desk.plan
    ahead = Array.filter (\one -> one.left >= 0) all
    gone = Array.reverse (Array.filter (\one -> one.left < 0) all)
    thisYear = (parts desk.day).year

    examName id = maybe (maybe id _.name (Array.find (\one -> one.id == id) roster)) _.name (Array.find (\one -> one.id == id) desk.plan.exams)

    add = do
      id <- Store.freshId
      desk.revise \plan -> plan { dates = Array.snoc plan.dates { id, exam: draft.exam, name: examName draft.exam, step: draft.step, day: toIso draft.day, warn: draft.warn } }

    remove id = desk.revise \plan -> plan { dates = Array.filter (\one -> one.id /= id) plan.dates }

    rewarn id warn = desk.revise \plan -> plan { dates = map (\one -> if one.id == id then one { warn = warn } else one) plan.dates }

    warnChoice label value apply = select
      { id: ""
      , className: "warn-choice"
      , label
      , align: End
      , value: show value
      , options: map (\n -> { value: show n, label: warnLabel n, hint: "" }) (Array.sort (Array.nub (Array.snoc warns value)))
      , onChange: \chosen -> for_ (Int.fromString chosen) apply
      }

    row one = R.li
      { key: one.deadline.id
      , className: "deadline" <> (if one.left >= 0 && one.left <= one.deadline.warn then " is-near" else "") <> (if one.left < 0 then " is-gone" else "")
      , children:
          [ leaf one.day
          , R.div
              { className: "deadline-text"
              , children:
                  [ R.strong_ [ R.text (stepName one.deadline.step <> ", " <> one.deadline.name) ]
                  , R.span_ [ R.text (weekdayName (weekdayOf one.day) <> ", " <> whenLeft one.left) ]
                  ]
              }
          , if not one.isOwn then R.a { className: "deadline-edit", href: href (Exam Setup), children: [ R.text "Mudar no plano" ] }
            else if one.left < 0 then empty
            else warnChoice ("Aviso de " <> stepName one.deadline.step) one.deadline.warn (rewarn one.deadline.id)
          , if one.isOwn then R.button
              { type: "button"
              , className: "deadline-drop"
              , title: "Apagar " <> stepName one.deadline.step <> ", " <> one.deadline.name
              , onClick: handler_ (remove one.deadline.id)
              , children: [ Icon.trash ]
              }
            else empty
          ]
      }

    examChip exam = R.button
      { key: exam.id
      , type: "button"
      , className: "exam-chip exam-tab" <> if draft.exam == exam.id then " is-active" else ""
      , onClick: handler_ (setDraft draft { exam = exam.id })
      , children: [ logo exam.id, R.text exam.name ]
      }

    stepChip step = R.button
      { key: stepName step
      , type: "button"
      , className: "exam-chip" <> if draft.step == step then " is-active" else ""
      , onClick: handler_ (setDraft draft { step = step })
      , children: [ R.text (stepName step) ]
      }

    now = parts draft.day
    setDay wanted = setDraft draft { day = fromParts (wanted { date = min wanted.date (monthLength wanted.year wanted.month) }) }
    numbers = map (\n -> { value: show n, label: show n, hint: "" })
    piece label value options apply = select
      { id: "", className: "date-choice", label, align: End, value: show value, options, onChange: \chosen -> for_ (Int.fromString chosen) apply }

    form = R.section
      { className: "deadline-form"
      , children:
          [ R.h2_ [ R.text "Marcar uma data" ]
          , R.div { className: "exam-chips", children: map examChip desk.plan.exams }
          , R.div { className: "exam-chips", children: map stepChip steps }
          , R.div
              { className: "date-pick"
              , children:
                  [ piece "Dia" now.date (numbers (Array.range 1 (monthLength now.year now.month))) \date -> setDay (now { date = date })
                  , piece "Mês" now.month (Array.mapWithIndex (\index name -> { value: show (index + 1), label: name, hint: "" }) monthNames) \month -> setDay (now { month = month })
                  , piece "Ano" now.year (numbers (Array.sort (Array.nub (Array.cons now.year (Array.range thisYear (thisYear + 3)))))) \year -> setDay (now { year = year })
                  , warnChoice "Quando avisar" draft.warn \warn -> setDraft draft { warn = warn }
                  ]
              }
          , R.button { type: "button", className: "primary", onClick: handler_ add, children: [ R.text ("Marcar " <> stepName draft.step <> ", " <> examName draft.exam) ] }
          , sources
          ]
      }

    sources = case Array.mapMaybe (\exam -> (\papers -> { exam, papers }) <$> (Array.find (\one -> one.id == exam.id) roster >>= _.papers)) desk.plan.exams of
      [] -> empty
      found -> R.p
        { className: "muted deadline-sources"
        , children: [ R.text "As datas mudam todo ano. Confira no site oficial: " ] <> Array.intercalate [ R.text ", " ] (map (\{ exam, papers } -> [ R.a { key: exam.id, href: papers.url, target: "_blank", rel: "noreferrer", children: [ R.text exam.name ] } ]) found) <> [ R.text "." ]
        }

  pure $ R.div
    { className: "exam dates-plan"
    , children:
        [ R.header
            { className: "cover tone-coral"
            , children:
                [ edge
                , art "alarm"
                , R.h1_ [ R.text "Datas" ]
                , R.p_ [ R.text "Inscrição, isenção, provas, resultado e chamada. O aviso aparece em Hoje antes de cada uma." ]
                ]
            }
        , strip Dates
        , R.div
            { className: "sheet tone-coral"
            , children:
                [ R.section_
                    [ R.h2_ [ R.text "Próximas" ]
                    , if Array.null ahead then R.p { className: "muted", children: [ R.text "Nenhuma data marcada ainda. Comece pela inscrição." ] }
                      else R.ol { className: "deadlines", children: map row ahead }
                    ]
                , form
                , if Array.null gone then empty else R.section_ [ R.h2_ [ R.text "Já passaram" ], R.ol { className: "deadlines", children: map row gone } ]
                ]
            }
        ]
    }

alertList :: Desk -> JSX
alertList desk = case alerts desk.day desk.plan of
  [] -> empty
  found -> R.ul { className: "deadline-alerts", children: map alert found }
  where
  alert :: Upcoming -> JSX
  alert one = R.li
    { key: one.deadline.id
    , children:
        [ R.a
            { href: href (Exam Dates)
            , children:
                [ leaf one.day
                , R.span_
                    [ R.strong_ [ R.text (stepName one.deadline.step <> ", " <> one.deadline.name) ]
                    , R.small_ [ R.text (soon one.left) ]
                    ]
                ]
            }
        ]
    }
  soon = case _ of
    0 -> "É hoje"
    1 -> "É amanhã"
    left -> "Daqui a " <> show left <> " dias"

leaf :: Day -> JSX
leaf day = R.span
  { className: "deadline-leaf"
  , children: [ R.span_ [ R.text (take 3 (monthName month)) ], R.strong_ [ R.text (show date) ] ]
  }
  where
  { month, date } = parts day

warns :: Array Int
warns = [ 0, 1, 3, 7, 14, 30 ]

warnLabel :: Int -> String
warnLabel = case _ of
  0 -> "Avisar no dia"
  1 -> "Avisar 1 dia antes"
  n -> "Avisar " <> show n <> " dias antes"
