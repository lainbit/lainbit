module Lainbit.View.Exam.Dates (mkDates, alertList) where

import Prelude

import Data.Array as Array
import Data.Foldable (for_)
import Data.Int as Int
import Data.Maybe (Maybe(..), isJust, maybe)
import Data.String (take)
import Foreign.Object as Object
import Lainbit.Art (art, edge)
import Lainbit.Exam (Chosen, Step(..), Upcoming, alerts, stageName, steps, upcoming, whenLeft)
import Lainbit.Exam.Days (Day, fromParts, monthLength, monthName, parts, toIso, weekdayName, weekdayOf)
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

type Row = { key :: String, exam :: Chosen, step :: Step, found :: Maybe Upcoming }

mkDates :: Component Desk
mkDates = component "ExamDates" \desk -> React.do
  opened /\ setOpened <- useState' ""
  month /\ setMonth <- useState' desk.day
  warn /\ setWarn <- useState' 7

  let
    all = upcoming desk.day desk.plan
    isPlanned id = Array.any (\exam -> exam.id == id) desk.plan.exams
    dropped = Array.nubByEq (\one other -> one.id == other.id)
      (Array.filter (\exam -> not (isPlanned exam.id)) (map (\one -> { id: one.exam, name: one.name, date: Nothing }) desk.plan.dates))

    close = setOpened ""

    open row = do
      setMonth (maybe desk.day _.day row.found)
      setWarn (maybe 7 _.deadline.warn row.found)
      setOpened row.key

    editDate id edit = desk.revise \plan -> plan { dates = map (\one -> if one.id == id then edit one else one) plan.dates }

    setExamDay id date = desk.revise \plan -> plan { exams = map (\exam -> if exam.id == id then exam { date = date } else exam) plan.exams }

    isExamDay row = maybe (row.step == FirstRound) (not <<< _.isOwn) row.found

    choose row day = do
      if isExamDay row then setExamDay row.exam.id (Just (toIso day))
      else case row.found of
        Just one -> editDate one.deadline.id _ { day = toIso day }
        Nothing -> do
          id <- Store.freshId
          desk.revise \plan -> plan { dates = Array.snoc plan.dates { id, exam: row.exam.id, name: row.exam.name, step: row.step, day: toIso day, warn } }
      close

    remove row one = do
      if one.isOwn then desk.revise \plan -> plan { dates = Array.filter (\other -> other.id /= one.deadline.id) plan.dates }
      else setExamDay row.exam.id Nothing
      close

    rewarn row value = do
      setWarn value
      for_ row.found \one -> editDate one.deadline.id _ { warn = value }

    emptyRow exam step = { key: "new-" <> exam.id <> "-" <> stageName exam.id step, exam, step, found: Nothing }

    rowsOf exam step = dated <> if isPlanned exam.id && Array.null dated || opened == blankRow.key then [ blankRow ] else []
      where
      blankRow = emptyRow exam step
      dated = map (\one -> { key: one.deadline.id, exam, step, found: Just one })
        (Array.filter (\one -> one.deadline.exam == exam.id && one.deadline.step == step) all)

    calendar row = R.div
      { className: "milestone-calendar"
      , children:
          [ R.div
              { className: "milestone-calendar-head"
              , children:
                  [ turn "is-back" "Mês anterior" (first - 1)
                  , R.strong { _aria: Object.singleton "live" "polite", children: [ R.text (monthName shown.month <> " de " <> show shown.year) ] }
                  , turn "is-next" "Próximo mês" (first + length)
                  ]
              }
          , R.div
              { className: "milestone-calendar-days"
              , children: map weekday [ 6, 0, 1, 2, 3, 4, 5 ] <> Array.mapWithIndex dayButton (Array.range first (first + length - 1))
              }
          ]
      }
      where
      shown = parts month
      first = fromParts shown { date = 1 }
      length = monthLength shown.year shown.month
      turn side title day = R.button
        { type: "button", className: "milestone-calendar-turn " <> side, title, onClick: handler_ (setMonth day), children: [ Icon.chevron ] }
      weekday index = R.span { key: "weekday-" <> show index, className: "milestone-calendar-weekday", children: [ R.text (take 3 (weekdayName index)) ] }
      dayButton index day = R.button
        { key: show day
        , type: "button"
        , className: "milestone-calendar-day"
            <> (if day < desk.day then " is-past" else "")
            <> (if day == desk.day then " is-today" else "")
            <> (if map _.day row.found == Just day then " is-chosen" else "")
        , style: if index == 0 then R.css { gridColumnStart: (weekdayOf first + 1) `mod` 7 + 1 } else R.css {}
        , _aria: Object.fromHomogeneous
            { label: show (index + 1) <> " de " <> monthName shown.month <> " de " <> show shown.year
            , pressed: if map _.day row.found == Just day then "true" else "false"
            }
        , onClick: handler_ (choose row day)
        , children: [ R.text (show (index + 1)) ]
        }

    options row =
      [ if isExamDay row then empty
        else select
          { id: ""
          , className: "warn-choice"
          , label: "Quando avisar"
          , align: Start
          , value: show warn
          , options: map (\n -> { value: show n, label: warnLabel n, hint: "" }) (Array.sort (Array.nub (Array.snoc warns warn)))
          , onChange: \chosen -> for_ (Int.fromString chosen) (rewarn row)
          }
      , if row.step == Call && isJust row.found then R.button
          { type: "button", className: "quiet", onClick: handler_ (open (emptyRow row.exam Call)), children: [ R.text "Marcar outra chamada" ] }
        else empty
      , maybe empty
          (\one -> R.button { type: "button", className: "quiet", onClick: handler_ (remove row one), children: [ R.text "Tirar a data" ] })
          row.found
      ]

    rowView row = R.li
      { key: row.key
      , className: "milestone" <> maybe "" mood row.found <> if isOpen then " is-open" else ""
      , children:
          [ R.button
              { type: "button"
              , className: "milestone-row"
              , onClick: handler_ (if isOpen then close else open row)
              , _aria: Object.singleton "expanded" (if isOpen then "true" else "false")
              , children:
                  [ maybe (R.span { className: "milestone-blank", children: [ Icon.plus ] }) (leaf <<< _.day) row.found
                  , R.span
                      { className: "milestone-text"
                      , children:
                          [ R.strong_ [ R.text (stageName row.exam.id row.step) ]
                          , case maybe (stageHint row.step) (\one -> weekdayName (weekdayOf one.day) <> ", " <> whenLeft one.left) row.found of
                              "" -> empty
                              line -> R.small_ [ R.text line ]
                          ]
                      }
                  , R.span { className: "milestone-act", children: [ R.text (if isOpen then "Fechar" else if isJust row.found then "Mudar" else "Escolher o dia") ] }
                  ]
              }
          , if isOpen then R.div { className: "milestone-panel", children: [ calendar row, R.div { className: "milestone-options", children: options row } ] } else empty
          ]
      }
      where
      isOpen = opened == row.key
      mood one
        | one.left < 0 = " is-gone"
        | one.left <= one.deadline.warn = " is-near"
        | otherwise = ""

    examView exam = R.section
      { key: exam.id
      , children:
          [ R.div
              { className: "milestone-exam"
              , children:
                  [ logo exam.id
                  , R.h2_ [ R.text exam.name ]
                  , maybe empty (\url -> R.a { href: url, target: "_blank", rel: "noreferrer", children: [ R.text "Ver datas no site oficial" ] }) (official exam.id)
                  ]
              }
          , R.ol { className: "milestones", children: map rowView (Array.concatMap (rowsOf exam) steps) }
          ]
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
                , R.p_ [ R.text "Toque em uma etapa e escolha o dia. Quando estiver perto, o aviso aparece em Hoje." ]
                ]
            }
        , strip Dates
        , R.div
            { className: "sheet tone-coral"
            , children: map examView (desk.plan.exams <> dropped) <>
                [ R.a { key: "setup", className: "milestone-setup", href: href (Exam Setup), children: [ R.text "Vai fazer outra prova? Adicione no plano" ] } ]
            }
        ]
    }

stageHint :: Step -> String
stageHint = case _ of
  Waiver -> "Último dia para pedir"
  Signup -> "Último dia para se inscrever"
  Results -> "Dia em que a nota sai"
  Call -> "Dia em que sai a lista de aprovados"
  _ -> ""

official :: String -> Maybe String
official = case _ of
  "enem" -> Just "https://www.gov.br/inep/pt-br/areas-de-atuacao/avaliacao-e-exames-educacionais/enem"
  "fuvest" -> Just "https://www.fuvest.br/"
  "unicamp" -> Just "https://www.comvest.unicamp.br/"
  "unesp" -> Just "https://vestibular.unesp.br/"
  _ -> Nothing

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
                    [ R.strong_ [ R.text (stageName one.deadline.exam one.deadline.step <> ", " <> one.deadline.name) ]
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
