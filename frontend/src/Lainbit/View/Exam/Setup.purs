module Lainbit.View.Exam.Setup (mkSetup) where

import Prelude

import Data.Array as Array
import Data.Foldable (for_, sum)
import Data.Maybe (Maybe(..), fromMaybe, isJust, maybe)
import Foreign.Object as Object
import Lainbit.Art (art, edge)
import Lainbit.Dom (onEdit)
import Lainbit.Exam (Chosen, blank, duration, reshape, roster, wake)
import Lainbit.Exam.Days (Day, fromIso, fromParts, parts, spoken, toIso, weekdayName)
import Lainbit.Route (Corner(..), Route(..), href, navigate)
import Lainbit.View.Exam.Calendar (calendar)
import Lainbit.View.Exam.Desk (Desk)
import Lainbit.View.Exam.Logo (logo)
import Lainbit.View.Icon as Icon
import React.Basic (empty)
import React.Basic.DOM as R
import React.Basic.Events (handler_)
import React.Basic.Hooks (Component, component, useState', (/\))
import React.Basic.Hooks as React

mkSetup :: Component Desk
mkSetup = component "ExamSetup" \desk -> React.do
  opened /\ setOpened <- useState' ""
  isCustom /\ setCustom <- useState' (not (Array.any (\one -> one.minutes == desk.plan.minutes) rhythms))
  isStuck /\ setStuck <- useState' false

  let
    { plan } = desk

    isChosen id = Array.any (\exam -> exam.id == id) plan.exams

    choose one
      | not (isChosen one.id) = do
          setStuck false
          desk.revise \now -> now { exams = Array.snoc now.exams { id: one.id, name: if one.id == "other" then "Minha prova" else one.name, date: Nothing } }
      | Array.length plan.exams < 2 = setStuck true
      | otherwise = desk.revise \now -> now { exams = Array.filter (\exam -> exam.id /= one.id) now.exams }

    change id edit = desk.revise \now -> now { exams = map (\exam -> if exam.id == id then edit exam else exam) now.exams }

    thisYear = (parts desk.day).year
    likely = fromParts { year: if (parts desk.day).month >= 11 then thisYear + 1 else thisYear, month: 11, date: 1 }

    setDate id date = do
      change id _ { date = date }
      setOpened ""

    examRow one = R.li
      { key: one.id
      , className: if isJust found then "is-chosen" else ""
      , children:
          [ R.div
              { className: "setup-exam"
              , children:
                  [ R.label_
                      [ R.input { type: "checkbox", checked: isJust found, title: one.name, onChange: handler_ (choose one) }
                      , logo one.id
                      , if isNamed then empty else R.strong_ [ R.text (if one.id == "other" then "Outra prova" else one.name) ]
                      ]
                  , case found of
                      Just exam | isNamed -> R.input { type: "text", value: exam.name, title: "Nome da prova", onChange: onEdit \edit -> change "other" _ { name = edit.value } }
                      _ -> empty
                  , maybe empty dateButton found
                  ]
              }
          , case found of
              Just exam | opened == one.id -> R.div
                { className: "setup-calendar"
                , children:
                    [ calendar { today: desk.day, chosen: dayOf exam, start: fromMaybe likely (dayOf exam), choose: setDate exam.id <<< Just <<< toIso }
                    , if dayOf exam == Nothing then empty
                      else R.button { type: "button", className: "quiet", onClick: handler_ (setDate exam.id Nothing), children: [ R.text "Tirar a data" ] }
                    ]
                }
              _ -> empty
          ]
      }
      where
      found = Array.find (\exam -> exam.id == one.id) plan.exams
      isNamed = one.id == "other" && isJust found

    dayOf :: Chosen -> Maybe Day
    dayOf exam = exam.date >>= fromIso

    dateButton exam = R.button
      { type: "button"
      , className: "setup-when" <> if isOpen then " is-open" else ""
      , onClick: handler_ (setOpened (if isOpen then "" else exam.id))
      , _aria: Object.fromHomogeneous { expanded: if isOpen then "true" else "false", label: maybe "Escolher o dia" spoken (dayOf exam) <> ", " <> exam.name }
      , children: [ Icon.day, R.text (if isOpen then "Fechar" else maybe "Escolher o dia" spoken (dayOf exam)) ]
      }
      where
      isOpen = opened == exam.id

    rhythm { label, minutes } = option
      { label
      , line: duration (fromMaybe 0 (Array.head minutes)) <> " por dia"
      , isActive: not isCustom && plan.minutes == minutes
      , act: setCustom false *> hours minutes
      }

    option { label, line, isActive, act } = R.button
      { key: label
      , type: "button"
      , className: "setup-rhythm" <> if isActive then " is-active" else ""
      , onClick: handler_ act
      , _aria: Object.singleton "pressed" (if isActive then "true" else "false")
      , children: [ R.strong_ [ R.text label ], R.small_ [ R.text line ] ]
      }

    hours minutes = desk.revise \now -> if minutes == now.minutes then now else reshape desk.day desk.topics (now { minutes = minutes })

    dayRow index = R.li
      { key: show index
      , children:
          [ R.span_ [ R.text (weekdayName index) ]
          , step "−" "Menos tempo" (Array.last (Array.filter (_ < minutes) levels))
          , R.strong { className: if minutes == 0 then "is-off" else "", _aria: Object.singleton "live" "polite", children: [ R.text (if minutes == 0 then "Folga" else duration minutes) ] }
          , step "+" "Mais tempo" (Array.find (_ > minutes) levels)
          ]
      }
      where
      minutes = fromMaybe 0 (Array.index plan.minutes index)
      step sign title next = R.button
        { type: "button"
        , title: title <> ", " <> weekdayName index
        , disabled: next == Nothing
        , onClick: handler_ (for_ next \value -> hours (fromMaybe plan.minutes (Array.updateAt index value plan.minutes)))
        , children: [ R.text sign ]
        }

    total = sum plan.minutes

    begin = do
      desk.revise \now -> wake desk.day desk.topics desk.topics now { ready = true, started = toIso desk.day }
      navigate (Exam Today)

  pure $ R.div
    { className: "exam"
    , children:
        [ R.header
            { className: "cover tone-green"
            , children:
                [ edge
                , art "bit"
                , R.h1_ [ R.text (if plan.ready then "Seu plano" else "Vamos montar seu plano") ]
                , R.p_ [ R.text (if plan.ready then "Tudo é salvo na hora, e o que você já estudou continua valendo." else "Diga a prova e o tempo que você tem. Todo dia aparece aqui o que estudar.") ]
                ]
            }
        , R.div
            { className: "sheet setup tone-green"
            , children:
                [ R.section_
                    [ R.h2_ [ R.text "Quais provas você vai fazer?" ]
                    , R.ul { className: "setup-exams", children: map examRow roster }
                    , if isStuck && Array.length plan.exams < 2 then R.p { className: "setup-stuck", role: "status", children: [ R.text "Marque outra prova antes de tirar esta." ] } else empty
                    ]
                , R.section_
                    [ R.h2_ [ R.text "Quanto tempo você tem por dia?" ]
                    , R.div
                        { className: "setup-rhythms"
                        , children: map rhythm rhythms <> [ option { label: "Do meu jeito", line: "Escolher dia por dia", isActive: isCustom, act: setCustom true } ]
                        }
                    , if isCustom then R.ul { className: "setup-week", children: map dayRow (Array.range 0 6) } else empty
                    ]
                , R.div
                    { className: "setup-finish"
                    , children:
                        [ if plan.ready then R.a { className: "button primary", href: href (Exam Today), children: [ R.text "Ver o que estudar hoje" ] }
                          else R.button { type: "button", className: "primary", onClick: handler_ begin, children: [ R.text "Montar meu plano" ] }
                        , R.p_ [ R.text (if total == 0 then "Nenhum tempo de estudo na semana" else duration total <> " de estudo por semana") ]
                        ]
                    }
                ]
            }
        ]
    }

rhythms :: Array { label :: String, minutes :: Array Int }
rhythms =
  [ { label: "Pouco", minutes: [ 30, 30, 30, 30, 30, 60, 0 ] }
  , { label: "Médio", minutes: blank.minutes }
  , { label: "Bastante", minutes: [ 180, 180, 180, 180, 180, 240, 60 ] }
  ]

levels :: Array Int
levels = [ 0, 15, 30, 45, 60, 90, 120, 150, 180, 240, 300, 360, 480 ]
