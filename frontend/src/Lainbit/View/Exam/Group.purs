module Lainbit.View.Exam.Group (mkGroup) where

import Prelude

import Data.Array as Array
import Data.Maybe (Maybe(..))
import Effect (Effect)
import Foreign.Object as Object
import Lainbit.Storage as Storage
import Lainbit.Exam (nextExam)
import Lainbit.Exam.Days (spoken)
import Lainbit.Route (Corner(..), Route(..), href)
import Lainbit.View.Exam.Desk (Desk, pending)
import Lainbit.View.Exam.Timer (mkTimer)
import Lainbit.View.Icon as Icon
import React.Basic (empty)
import React.Basic.DOM as R
import React.Basic.Events (handler_)
import React.Basic.Hooks (Component, component, useState', (/\))
import React.Basic.Hooks as React

mkGroup :: Component { desk :: Desk, route :: Route }
mkGroup = do
  timer <- mkTimer
  saved <- Storage.readText foldedKey
  component "ExamGroup" \{ desk, route } -> React.do
    folded /\ setFolded <- useState' (saved == Just "sim")

    let
      left = Array.length (pending desk)

      fold :: Effect Unit
      fold = do
        Storage.writeText foldedKey (if folded then "nao" else "sim")
        setFolded (not folded)

      count = if left == 0 then empty else R.span { className: "exam-count", title: if left == 1 then "Falta 1 coisa hoje" else "Faltam " <> show left <> " coisas hoje", children: [ R.text (show left) ] }

      countdown = case nextExam desk.day desk.plan of
        Just exam -> R.a
          { className: "exam-days"
          , href: href (Exam Setup)
          , title: exam.name <> ", " <> spoken exam.day
          , children: [ R.text (if exam.day == desk.day then "é hoje" else if exam.day == desk.day + 1 then "é amanhã" else show (exam.day - desk.day) <> " dias") ]
          }
        Nothing -> R.a { className: "exam-days is-quiet", href: href (Exam Setup), title: "Mudar o plano", children: [ Icon.sliders ] }

      isAt corner = case route, corner of
        Exam (EssayOn _), Essays -> true
        Exam (Questions _), Questions _ -> true
        Exam (Sitting _), Mocks -> true
        Exam Setup, Today | not desk.plan.ready -> true
        Exam here, _ -> here == corner
        _, _ -> false

      entry { corner, label, mark } = R.li
        { key: label
        , children:
            [ R.a
                { className: "tree-row exam-row" <> if isAt corner then " is-active" else ""
                , href: href (Exam corner)
                , children:
                    [ R.span { className: "exam-mark " <> mark }
                    , R.span { className: "tree-name", children: [ R.text label ] }
                    , if corner == Today then count else empty
                    ]
                }
            ]
        }

    pure $ R.section
      { className: "exam-group"
      , children:
          [ R.div
              { className: "exam-head"
              , children:
                  [ R.button
                      { type: "button"
                      , className: if folded then "exam-fold" else "exam-fold is-open"
                      , _aria: Object.singleton "expanded" (if folded then "false" else "true")
                      , onClick: handler_ fold
                      , children: [ R.text "Vestibular", Icon.chevron ]
                      }
                  , if folded then count else countdown
                  ]
              }
          , if folded then empty
            else R.ul_
              ( map entry
                  [ { corner: Today, label: "Hoje", mark: "is-flame" }
                  , { corner: Week, label: "Semana", mark: "is-calendar" }
                  , { corner: Subjects, label: "Matérias", mark: "is-book" }
                  , { corner: Essays, label: "Redação", mark: "is-pencil" }
                  , { corner: Mocks, label: "Simulados", mark: "is-pie" }
                  , { corner: Sisu, label: "Sisu", mark: "is-cap" }
                  , { corner: Dates, label: "Datas", mark: "is-alarm" }
                  , { corner: Questions "", label: "Questões", mark: "is-sheet" }
                  , { corner: Anatomy, label: "Corpo humano", mark: "is-cell" }
                  ]
              )
          , timer unit
          ]
      }

foldedKey :: String
foldedKey = "lainbit.exam.folded"
