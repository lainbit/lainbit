module Lainbit.View.Exam.Week (mkWeek) where

import Prelude

import Data.Array as Array
import Data.Maybe (Maybe(..), fromMaybe, maybe)
import Data.String (take, toLower)
import Lainbit.Art (art, edge)
import Lainbit.Exam (Kind(..), finishing, forecast, isDone, nextExam, reshape)
import Lainbit.Exam.Days (parts, monthName, spoken, weekdayName, weekdayOf)
import Lainbit.Route (Corner(..), href)
import Lainbit.View.Exam.Desk (Desk, counted, faceOf, hourChoice, strip)
import React.Basic.DOM as R
import React.Basic.Hooks (Component, component, useMemo)
import React.Basic.Hooks as React

mkWeek :: Component Desk
mkWeek = component "ExamWeek" \desk -> React.do
  let needs = { minutes: desk.plan.minutes, focus: desk.plan.focus, exams: desk.plan.exams, kept: desk.plan.kept, today: desk.plan.today, essays: map _.finished desk.plan.essays, mocks: map _.day desk.plan.mocks, done: map (\t -> { status: t.status, goals: map _.done t.goals }) desk.topics }
  days <- useMemo needs \_ -> forecast 7 desk.day desk.plan desk.topics
  ending <- useMemo needs \_ -> finishing desk.day desk.plan desk.topics

  let
    pace = case ending.day, nextExam desk.day desk.plan of
      Just day, _
        | day < desk.day -> "Você já passou por todos os assuntos. Agora é revisar e treinar."
        | otherwise -> "Nesse ritmo, você vê todos os assuntos até " <> spoken day <> yearOf day <> "."
      Nothing, Just exam -> "Até a prova de " <> spoken exam.day <> ", " <> counted ending.left "assunto ficaria" "assuntos ficariam" <> " de fora. Um pouco mais de tempo por dia resolve."
      Nothing, Nothing -> "Com esse tempo, o plano passa de dois anos. Tente um pouco mais por dia."

    yearOf day = if (parts day).year == (parts desk.day).year then "" else " de " <> show (parts day).year

    changeHours weekday minutes = desk.revise \plan ->
      let
        after = plan { minutes = fromMaybe plan.minutes (Array.updateAt weekday minutes plan.minutes) }
      in
        if weekday == weekdayOf desk.day then reshape desk.day desk.topics after else after

    dayRow { day, items } = R.section
      { key: show day
      , className: "plan-day" <> if day == desk.day then " is-today" else ""
      , children:
          [ R.h2_
              [ R.strong_ [ R.text (show (parts day).date) ]
              , R.span_ [ R.text (if day == desk.day then "hoje" else if day == desk.day + 1 then "amanhã" else toLower (weekdayName (weekdayOf day))) ]
              , R.span_ [ R.text (take 3 (monthName (parts day).month)) ]
              ]
          , R.div
              { className: "plan-items"
              , children: if Array.null items then [ R.p { className: "muted", children: [ R.text (if isExam day then "Dia de prova" else "Descanso") ] } ] else map (line day) items
              }
          , hourChoice desk (weekdayOf day) (changeHours (weekdayOf day))
          ]
      }

    isExam day = maybe false (\exam -> exam.day == day) (nextExam desk.day desk.plan)

    line day item =
      let
        face = faceOf desk item
        done = day == desk.day && isDone desk.day desk.plan desk.topics item
      in
        R.a
          { key: face.title <> face.label
          , className: "plan-line " <> face.look.tone <> if done then " is-complete" else ""
          , href: href face.target
          , children:
              [ R.span { className: "plan-bear" }
              , R.span_ [ R.text (if item.kind == Recall then "Revisar " <> face.title else face.title) ]
              ]
          }

  pure $ R.div
    { className: "exam week-plan"
    , children:
        [ R.header
            { className: "cover tone-pink"
            , children: [ edge, art "journal", R.h1_ [ R.text "Semana" ], R.p_ [ R.text pace ] ]
            }
        , strip Week
        , R.div { className: "plan-days", children: map dayRow days }
        , R.p { className: "exam-foot muted", children: [ R.text "O que não der tempo volta sozinho no dia seguinte. O tempo escolhido vale para toda semana." ] }
        ]
    }
