module Lainbit.View.Exam.Setup (mkSetup) where

import Prelude

import Data.Array as Array
import Data.Int as Int
import Data.Foldable (for_)
import Data.Maybe (Maybe(..), fromMaybe, isJust)
import Lainbit.Art (art, edge)
import Lainbit.Dom (onEdit)
import Lainbit.Exam (Chosen, blank, reshape, roster, wake)
import Lainbit.Exam.Days (fromIso, fromParts, monthLength, monthNames, parts, toIso, weekdayName)
import Lainbit.Route (Corner(..), Route(..), href, navigate)
import Lainbit.View.Exam.Desk (Desk, hourChoice)
import Lainbit.View.Exam.Logo (logo)
import Lainbit.View.Icon as Icon
import Lainbit.Focus (studies, toggle)
import Lainbit.Types (Course(..))
import Lainbit.View.Places (focusMarks, focusOptions)
import Lainbit.View.Select (Align(..), select)
import Foreign.Object as Object
import React.Basic (empty, fragment)
import React.Basic.DOM as R
import React.Basic.Events (handler_)
import React.Basic.Hooks (Component, component)

mkSetup :: Component Desk
mkSetup = component "ExamSetup" \desk -> React.do
  let
    { plan } = desk

    isChosen id = Array.any (\exam -> exam.id == id) plan.exams

    choose one = desk.revise \now ->
      let
        without = Array.filter (\exam -> exam.id /= one.id) now.exams
      in
        now
          { exams =
              if Array.length without == Array.length now.exams then Array.snoc now.exams { id: one.id, name: if one.id == "other" then "Minha prova" else one.name, date: Nothing }
              else if Array.null without then now.exams
              else without
          }

    chip one = R.button
      { key: one.id
      , type: "button"
      , className: "exam-chip exam-choice" <> if isChosen one.id then " is-active" else ""
      , onClick: handler_ (choose one)
      , children: [ logo one.id, R.text one.name ]
      }

    change id edit = desk.revise \now -> now { exams = map (\exam -> if exam.id == id then edit exam else exam) now.exams }

    thisYear = (parts desk.day).year

    dateRow :: Chosen -> _
    dateRow exam =
      let
        known = parts <$> (exam.date >>= fromIso)
        next = { year: if (parts desk.day).month >= 11 then thisYear + 1 else thisYear, month: 11, date: 1 }
        set wanted = change exam.id _ { date = Just (toIso (fromParts (wanted { date = min wanted.date (monthLength wanted.year wanted.month) }))) }
        piece label value options apply = select
          { id: "", className: "date-choice", label: label <> " da prova, " <> exam.name, align: End, value: show value, options, onChange: \chosen -> for_ (Int.fromString chosen) apply }
        numbers = map (\n -> { value: show n, label: show n, hint: "" })
      in
        R.li
          { key: exam.id
          , children:
              [ R.div
                  { className: "exam-name"
                  , children:
                      [ logo exam.id
                      , if exam.id == "other" then R.input { type: "text", value: exam.name, title: "Nome da prova", onChange: onEdit \edit -> change "other" _ { name = edit.value } }
                        else R.strong_ [ R.text exam.name ]
                      ]
                  }
              , case known of
                  Nothing -> R.button { type: "button", onClick: handler_ (set next), children: [ R.text "Escolher o dia" ] }
                  Just now -> R.div
                    { className: "date-pick"
                    , children:
                        [ piece "Dia" now.date (numbers (Array.range 1 (monthLength now.year now.month))) \date -> set (now { date = date })
                        , piece "Mês" now.month (Array.mapWithIndex (\index name -> { value: show (index + 1), label: name, hint: "" }) monthNames) \month -> set (now { month = month })
                        , piece "Ano" now.year (numbers (Array.sort (Array.nub (Array.cons now.year (Array.range thisYear (thisYear + 3)))))) \year -> set (now { year = year })
                        , R.button { type: "button", className: "quiet", onClick: handler_ (change exam.id _ { date = Nothing }), children: [ R.text "Ainda não sei" ] }
                        ]
                    }
              ]
          }

    rhythm { label, minutes } = R.button
      { key: label
      , type: "button"
      , className: "exam-chip" <> if plan.minutes == minutes then " is-active" else ""
      , onClick: handler_ (hours minutes)
      , children: [ R.text label ]
      }

    hours minutes = desk.revise \now -> if minutes == now.minutes then now else reshape desk.day desk.topics (now { minutes = minutes })

    hourRow index = R.li
      { key: show index
      , children:
          [ R.span_ [ R.text (weekdayName index) ]
          , hourChoice desk index \value -> hours (fromMaybe plan.minutes (Array.updateAt index value plan.minutes))
          ]
      }

    area o = R.button
      { key: o.title
      , type: "button"
      , role: "checkbox"
      , _aria: Object.singleton "checked" (if studies desk.focus o.course then "true" else "false")
      , className: "area-choice" <> if studies desk.focus o.course then " is-chosen" else ""
      , onClick: handler_ (desk.setFocus (toggle o.course desk.focus))
      , children:
          [ focusMarks o.marks
          , R.span { className: "focus-text", children: [ R.strong_ [ R.text o.title ], R.small_ [ R.text o.hint ] ] }
          , R.span { className: "focus-check", children: [ Icon.check ] }
          ]
      }

    onlyComputing = not (studies desk.focus Enem)

    begin edit = do
      desk.revise \now -> wake desk.day desk.topics desk.topics (edit now) { ready = true, started = toIso desk.day }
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
                , R.p_ [ R.text (if plan.ready then "Mude quando quiser. O que você já estudou continua valendo." else "Diz quanto tempo você tem e pronto. Aí é só abrir, ver o que caiu pra hoje (nunca é muita coisa) e ir riscando. Faltou um dia? Acontece.") ]
                ]
            }
        , R.div
            { className: "sheet setup tone-green"
            , children:
                [ R.section_
                    [ R.h2_ [ R.text "O que você vai estudar?" ]
                    , R.p { className: "setup-note", children: [ R.text "Pode marcar os dois. Dá para mudar depois na barra lateral." ] }
                    , R.div { className: "area-choices", children: map area focusOptions }
                    ]
                , if onlyComputing then R.div
                    { className: "essay-tools"
                    , children: [ R.a { className: "button primary", href: href Path, children: [ R.text "Ir para Computação" ] } ]
                    }
                  else fragment
                    [ R.section_ [ R.h2_ [ R.text "Qual prova?" ], R.div { className: "exam-choices", children: map chip roster } ]
                , R.section_ [ R.h2_ [ R.text "Quando é?" ], R.ul { className: "setup-dates", children: map dateRow plan.exams } ]
                , R.section_
                    [ R.h2_ [ R.text "Quanto tempo por dia?" ]
                    , R.div
                        { className: "exam-chips"
                        , children: map rhythm
                            [ { label: "Pouco", minutes: [ 30, 30, 30, 30, 30, 60, 0 ] }
                            , { label: "Médio", minutes: blank.minutes }
                            , { label: "Bastante", minutes: [ 180, 180, 180, 180, 180, 240, 60 ] }
                            ]
                        }
                    , R.ul { className: "setup-hours", children: map hourRow (Array.range 0 6) }
                    ]
                , R.div
                    { className: "essay-tools"
                    , children:
                        if plan.ready then [ R.a { className: "button primary", href: href (Exam Today), children: [ R.text "Pronto" ] } ]
                        else
                          [ R.button { type: "button", className: "primary", onClick: handler_ (begin identity), children: [ R.text "Montar meu plano" ] }
                          , if isJust (Array.find (isJust <<< _.date) plan.exams) || plan.minutes /= blank.minutes then empty
                            else R.button { type: "button", className: "quiet", onClick: handler_ (begin identity), children: [ R.text "Pular" ] }
                          ]
                    }
                    ]
                ]
            }
        ]
    }
