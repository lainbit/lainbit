module Lainbit.View.Exam.Today (today) where

import Prelude

import Data.Array as Array
import Data.Foldable (sum)
import Data.Maybe (Maybe(..), maybe)
import Effect (Effect)
import Lainbit.Art (art, edge)
import Lainbit.Exam (Item, Kind(..), drilledOn, duration, extra, forecast, forget, isDone, nextExam)
import Lainbit.Exam.Clock as Clock
import Lainbit.Exam.Days (fromIso, spoken)
import Lainbit.Route (Corner(..), Route(..), href, navigate)
import Lainbit.View.Exam.Dates (alertList)
import Lainbit.View.Exam.Desk (Desk, andList, counted, faceOf, pending, strip, tick, waitOf)
import Lainbit.View.Exam.Logo (logo)
import Lainbit.View.Exam.Tally (tally)
import React.Basic (JSX, empty)
import React.Basic.DOM as R
import React.Basic.Events (handler_)
import Foreign.Object as Object

today :: JSX -> Desk -> JSX
today timer desk = R.div
  { className: "exam today-plan"
  , children:
      [ cover desk (pending desk)
      , strip Today
      , timer
      , exams
      , alertList desk
      , notice
      , R.ol { className: "errands", children: Array.mapWithIndex (errand desk) items }
      , R.div { className: "exam-foot", children: [ cards, tomorrow ] }
      ]
  }
  where
  items = maybe [] _.items desk.plan.today

  exams = R.ul { className: "today-exams", children: map ahead desk.plan.exams }

  ahead exam = R.li
    { key: exam.id
    , children:
        [ R.a
            { href: href (Exam Setup)
            , children:
                [ logo exam.id
                , R.span_ [ R.strong_ [ R.text exam.name ], R.small_ [ R.text (maybe "Escolher o dia" countdown (exam.date >>= fromIso)) ] ]
                ]
            }
        ]
    }

  countdown date = case date - desk.day of
    0 -> "é hoje"
    1 -> "é amanhã"
    left -> if left < 0 then "já passou" else "faltam " <> show left <> " dias"

  passed = Array.filter (\exam -> maybe false (_ < desk.day) (exam.date >>= fromIso)) desk.plan.exams

  notice = case Array.head passed, nextExam desk.day desk.plan of
    Just exam, Nothing -> R.p
      { className: "exam-notice"
      , children:
          [ R.text ("A prova já passou (" <> maybe "" spoken (exam.date >>= fromIso) <> "). ")
          , R.a { href: href (Exam Setup), children: [ R.text "Marcar a próxima" ] }
          ]
      }
    _, _ -> empty

  cards
    | desk.due == 0 = empty
    | otherwise = R.a { href: href Review, children: [ R.text (counted desk.due "cartão espera" "cartões esperam" <> " em Revisar") ] }

  tomorrow = case Array.index (forecast 2 desk.day desk.plan desk.topics) 1 of
    _ | map (\exam -> exam.day - desk.day) (nextExam desk.day desk.plan) == Just 1 -> empty
    Just { items: [] } -> R.a { href: href (Exam Week), children: [ R.text "Amanhã é folga" ] }
    Just next -> R.a { href: href (Exam Week), children: [ R.text ("Amanhã: " <> andList (Array.take 3 (map (_.title <<< faceOf desk) next.items))) ] }
    Nothing -> empty

cover :: Desk -> Array Item -> JSX
cover desk left = case Array.head left of
  Just item ->
    let
      face = faceOf desk item
    in
      scene face.look.tone face.look.art (still <> ", " <> duration (sum (map _.minutes left))) face.title (andList (Array.take 1 face.lines))
        [ R.button { className: "primary", type: "button", onClick: handler_ (begin item), children: [ R.text face.act ] } ]
  Nothing
    | isExamDay -> scene "tone-yellow" (art "flame") "É hoje" "Boa prova!" "Documento, caneta e água. O resto você já estudou." []
    | isEve && Array.null items -> scene "tone-purple" (art "sleep") "A prova é amanhã" "Durma cedo" "Hoje não tem nada novo para estudar." []
    | Array.null items -> scene "tone-purple" (art "sleep") "Hoje" "Dia de folga" "Descansar também ajuda a lembrar." [ more "Estudar um pouco" ]
    | otherwise -> scene "tone-purple" (art "sleep") (counted (Array.length items) "coisa feita" "coisas feitas") "Pronto por hoje" "Agora é descansar." [ more "Estudar mais um pouco" ]
  where
  items = maybe [] _.items desk.plan.today
  daysLeft = (\exam -> exam.day - desk.day) <$> nextExam desk.day desk.plan
  isExamDay = daysLeft == Just 0
  isEve = daysLeft == Just 1
  still
    | Array.length left == Array.length items = counted (Array.length left) "coisa" "coisas" <> " para hoje"
    | Array.length left == 1 = "Falta 1"
    | otherwise = "Faltam " <> show (Array.length left)

  scene tone picture greeting title text actions = R.header
    { className: "cover " <> tone
    , children:
        [ edge
        , picture
        , R.p { className: "greeting", children: [ R.text greeting ] }
        , R.h1_ [ R.text title ]
        , if text == "" then empty else R.p_ [ R.text text ]
        , if Array.null actions then empty else R.div { className: "actions", children: actions }
        ]
    }

  begin :: Item -> Effect Unit
  begin item = do
    let face = faceOf desk item
    when (Array.elem item.kind [ Study, Recall, Practice ]) (Clock.start face.title (href face.target) item.minutes)
    navigate face.target

  more label = case extra desk.day desk.plan desk.topics of
    Nothing -> empty
    Just item -> R.button
      { className: "primary"
      , type: "button"
      , onClick: handler_ (desk.revise \plan -> plan { today = plan.today <#> \now -> now { items = Array.snoc now.items item } })
      , children: [ R.text label ]
      }

errand :: Desk -> Int -> Item -> JSX
errand desk index item = R.li
  { key: show index <> item.slug
  , className: "errand " <> face.look.tone <> (if done then " is-complete" else "")
  , children:
      [ R.a
          { className: "errand-view"
          , href: href face.target
          , children:
              [ face.look.art
              , R.span
                  { className: "errand-text"
                  , children:
                      [ R.span { className: "errand-label", children: [ R.text (face.label <> ", " <> duration item.minutes) ] }
                      , R.strong_ [ R.text face.title ]
                      ] <> map (\line -> R.span { key: line, className: "errand-line", children: [ R.text line ] }) lines
                  }
              ]
          }
      , if item.kind == Recall && not done then R.button
          { className: "errand-forgot"
          , type: "button"
          , title: "Não lembrei de " <> face.title
          , onClick: handler_ (desk.touch *> desk.revise (forget desk.day item.slug))
          , children: [ R.text "Não lembrei" ]
          }
        else empty
      , R.input
          { type: "checkbox"
          , checked: done
          , _aria: Object.singleton "label" (if item.kind == Recall then "Lembrei de " <> face.title else "Feito: " <> face.title)
          , onChange: handler_ (tick desk index item)
          }
      , if item.kind == Practice then tally { desk, track: item.track } else empty
      ]
  }
  where
  face = faceOf desk item
  done = isDone desk.day desk.plan desk.topics item
  lines = case item.kind of
    Recall | done -> maybe [] (\text -> [ "Este assunto " <> text <> "." ]) (waitOf desk item.slug)
    Practice | not (Array.null (drilledOn desk.day item.track desk.plan)) -> []
    _ -> face.lines
