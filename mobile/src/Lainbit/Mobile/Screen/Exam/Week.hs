module Lainbit.Mobile.Screen.Exam.Week
  ( weekPlan
  ) where

import Data.Text qualified as T
import Data.Time.Calendar (Day, toGregorian)
import Lainbit.Calendar (dateOf, numberOf, shortMonthOf, weekdayOf)
import Lainbit.Exam (Agenda (..), Chosen (..), Ending (..), Item (..), Task (..))
import Lainbit.Exam qualified as Exam
import Lainbit.Mobile.Look
import Lainbit.Mobile.Model
import Lainbit.Mobile.Pieces (leadingTo)
import Lainbit.Mobile.Screen.Exam.Desk
import Lainbit.Mobile.Tokens
import Native.View

weekPlan :: Model -> View Msg
weekPlan model =
  column
    [keyed "exam-week", padding 0 0 120 0]
    [ opening pink (drawing "journal") Nothing "Semana" pace []
    , strip Week
    , column
        [keyed "days", margin 0 20 0 20, gap 8]
        (map (dayRow model) (Exam.forecast 7 model.today model.progress model.exam))
    , label
        ([keyed "foot", margin 40 20 0 20, ink muted] <> copyText)
        "O que não der tempo volta sozinho no dia seguinte. O tempo escolhido vale para toda semana."
    ]
  where
    pace = case Exam.finishing model.today model.progress model.exam of
      Covered day
        | day < model.today -> "Você já passou por todos os assuntos. Agora é revisar e treinar."
        | otherwise -> "Nesse ritmo, você vê todos os assuntos até " <> dateOf day <> yearOf day <> "."
      Missing left -> case Exam.nextExam model.today model.exam >>= (.date) of
        Just day ->
          "Até a prova de "
            <> dateOf day
            <> ", "
            <> counted left "assunto ficaria" "assuntos ficariam"
            <> " de fora. Um pouco mais de tempo por dia resolve."
        Nothing -> "Com esse tempo, o plano passa de dois anos. Tente um pouco mais por dia."
    yearOf day
      | year day == year model.today = ""
      | otherwise = " de " <> T.pack (show (year day))
    year day = let (y, _, _) = toGregorian day in y

dayRow :: Model -> Agenda -> View Msg
dayRow model agenda =
  column
    [keyed (T.pack (show day)), padding 12 0 12 0, gap 10]
    [ row
        [keyed "head", gap 10]
        [ label
            ( [ keyed "number"
              , ink (if day == model.today then legible accent else foreground)
              , leading 30
              , tracking (-0.03)
              ]
                <> display 700 30
            )
            (number (numberOf day))
        , column
            [keyed "names", grow]
            [ label ([keyed "weekday", ink muted] <> small) weekday
            , label ([keyed "month", ink muted] <> small) (shortMonthOf day)
            ]
        , hourChoice model (Exam.weekdayOf day)
        ]
    , column
        [keyed "items", gap 8]
        (if null agenda.items then [rest] else zipWith entry [0 ..] agenda.items)
    ]
  where
    day = agenda.day
    small = body 500 14 <> [leading 16.8]
    weekday
      | day == model.today = "hoje"
      | day == succ model.today = "amanhã"
      | otherwise = T.toLower (weekdayOf day)
    rest = label ([keyed "rest", ink muted] <> copyText) (if isExam day then "Dia de prova" else "Descanso")
    isExam :: Day -> Bool
    isExam date = (Exam.nextExam model.today model.exam >>= (.date)) == Just date
    entry :: Int -> Item -> View Msg
    entry index item =
      row
        [keyed (number index), gap 11, onTap (leadingTo shown.target)]
        [ mask "bear" 18 shown.hue.tone [keyed "bear", place Start Start, margin 3 0 0 0]
        , label
            ( [keyed "title", grow, ink (if done then muted else foreground)]
                <> [struck | done]
                <> body 400 17
                <> [leading 23.8]
            )
            (named shown.title)
        ]
      where
        shown = errandOf model item
        done = day == model.today && Exam.isDone day model.progress model.exam item
        named title = case item.task of
          Recall {} -> "Revisar " <> title
          _ -> title
