module Lainbit.Mobile.Screen.Exam.Today
  ( todayPlan
  ) where

import Data.List (find)
import Data.Maybe (isNothing, maybeToList)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Time.Calendar (diffDays)
import Lainbit.Calendar (dateOf)
import Lainbit.Exam (Agenda (..), Change (..), Chosen (..), Item (..), Task (..))
import Lainbit.Exam qualified as Exam
import Lainbit.Mobile.Look
import Lainbit.Mobile.Model
import Lainbit.Mobile.Pieces
import Lainbit.Mobile.Screen.Exam.Dates (alertList)
import Lainbit.Mobile.Screen.Exam.Desk
import Lainbit.Mobile.Screen.Exam.Timer (timer)
import Lainbit.Mobile.Session (Session (..))
import Lainbit.Mobile.Tokens
import Lainbit.Study qualified as Study
import Native.View

todayPlan :: Model -> View Msg
todayPlan model =
  column
    [keyed "exam-today", padding 0 0 120 0]
    ( [banner model, strip Today]
        <> [timer panel [margin 0 20 24 20] clock | clock <- maybeToList model.clock]
        <> [examDates model]
        <> maybeToList (alertList model)
        <> maybeToList (passedNotice model)
        <> [ column
               [keyed "errands", margin 0 20 0 20, gap 26]
               (zipWith (errand model) [0 ..] (Exam.itemsOf model.exam))
           , column [keyed "foot", margin 40 20 0 20, gap 10] (cardsWaiting model <> tomorrow model)
           ]
    )

banner :: Model -> View Msg
banner model = case Exam.pending model.today model.progress model.exam of
  item : rest ->
    let shown = errandOf model item
        left = length rest + 1
        still
          | left == length items = counted left "coisa" "coisas" <> " para hoje"
          | left == 1 = "Falta 1"
          | otherwise = "Faltam " <> number left
        time = Study.duration (sum (map (.minutes) (item : rest)))
     in opening
          shown.hue
          shown.picture
          (Just (still <> ", " <> time))
          shown.title
          (T.concat (take 1 shown.notes))
          [primary shown.hue "begin" shown.act (beginning item shown)]
  []
    | daysLeft == Just 0 ->
        opening
          yellow
          (drawing "flame")
          (Just "É hoje")
          "Boa prova!"
          "Documento, caneta e água. O resto você já estudou."
          []
    | daysLeft == Just 1 && null items ->
        asleep "A prova é amanhã" "Durma cedo" "Hoje não tem nada novo para estudar." []
    | null items ->
        asleep "Hoje" "Dia de folga" "Descansar também ajuda a lembrar." (more "Estudar um pouco")
    | otherwise ->
        asleep
          (counted (length items) "coisa feita" "coisas feitas")
          "Pronto por hoje"
          "Agora é descansar."
          (more "Estudar mais um pouco")
  where
    items = Exam.itemsOf model.exam
    daysLeft = Exam.daysUntil model.today model.exam
    asleep = opening purple (drawing "sleep") . Just
    more content =
      [ primary purple "more" content (Replan StudyMore)
      | Just _ <- [Exam.extra model.today model.progress model.exam]
      ]

beginning :: Item -> Errand -> Msg
beginning item shown = case item.task of
  Compose -> leadingTo shown.target
  Rehearse -> leadingTo shown.target
  _ -> Tackle shown.title shown.target item.minutes

examDates :: Model -> View Msg
examDates model = column [keyed "exams", margin 0 20 28 20, gap 14] (map ahead model.exam.exams)
  where
    ahead one =
      row
        [keyed (T.pack (show one.board)), hug, gap 12, onTap (Go (Vestibular Setup))]
        [ logo one.board 68 40
        , column
            [keyed "words", hug]
            [ label ([keyed "name", ink foreground] <> actionText) one.label
            , label ([keyed "left", ink muted] <> body 400 14) (maybe "Escolher o dia" countdown one.date)
            ]
        ]
    countdown date = case fromIntegral (diffDays date model.today) :: Int of
      0 -> "é hoje"
      1 -> "é amanhã"
      left
        | left < 0 -> "já passou"
        | otherwise -> "faltam " <> number left <> " dias"

passedNotice :: Model -> Maybe (View Msg)
passedNotice model
  | isNothing (Exam.nextExam model.today model.exam) =
      notice <$> (find isPast model.exam.exams >>= (.date))
  | otherwise = Nothing
  where
    isPast one = maybe False (< model.today) one.date
    notice date =
      prose
        [keyed "notice", margin 0 20 28 20]
        4.2
        [ Words ([ink muted] <> copyText) ("A prova já passou (" <> dateOf date <> ").")
        , Words ([ink foreground, onTap (Go (Vestibular Setup))] <> actionText) "Marcar a próxima"
        ]

cardsWaiting, tomorrow :: Model -> [View Msg]
cardsWaiting model =
  [ footnote (counted due "cartão espera" "cartões esperam" <> " em Revisar") (Tab Review)
  | let due = length model.session.queue
  , due > 0
  ]
tomorrow model = case drop 1 (Exam.forecast 2 model.today model.progress model.exam) of
  next : _
    | Exam.daysUntil model.today model.exam /= Just 1 ->
        [footnote (promised next.items) (Go (Vestibular Week))]
  _ -> []
  where
    promised [] = "Amanhã é folga"
    promised items = "Amanhã: " <> andList (map ((.title) . errandOf model) (take 3 items))

footnote :: Text -> Msg -> View Msg
footnote content msg = label ([keyed content, ink muted, onTap msg] <> body 500 16) content

errand :: Model -> Int -> Item -> View Msg
errand model index item =
  column
    [keyed (number index <> shown.title)]
    ( [ row
          [keyed "main", gap 12]
          [ row
              [keyed "view", grow, gap 14, onTap (leadingTo shown.target)]
              [ scenery
                  [place Start Start, corner radius.card, alpha (if done then 0.45 else 1)]
                  shown.hue
                  shown.picture
                  76
                  64
              , column
                  [keyed "words", grow, gap 2, place Start Start]
                  ( [ label
                        ([keyed "kind", ink (legible shown.hue.tone)] <> captionText)
                        (shown.kind <> ", " <> Study.duration item.minutes)
                    , label
                        ( [ keyed "title"
                          , ink (if done then muted else foreground)
                          , leading 25.2
                          , tracking (-0.015)
                          ]
                            <> [struck | done]
                            <> display 700 21
                        )
                        shown.title
                    ]
                      <> [label ([keyed note, ink muted] <> body 400 16 <> [leading 22.4]) note | note <- notes]
                  )
              ]
          , mask
              (if done then "box-done" else "box")
              36
              (if done then shown.hue.tone else rim)
              [keyed "check", onTap (Replan (Tick index))]
          ]
      ]
        <> [ label
               ( [keyed "forgot", hug, margin 0 0 0 80, padding 8 10 8 10, ink muted, onTap (Replan (Forget slug))]
                   <> body 500 15
               )
               "Não lembrei"
           | not done
           , Recall _ slug _ <- [item.task]
           ]
    )
  where
    shown = errandOf model item
    done = Exam.isDone model.today model.progress model.exam item
    notes = case item.task of
      Recall _ slug _
        | done ->
            ["Este assunto " <> wait <> "." | wait <- maybeToList (waitOf model.today slug model.exam)]
      _ -> shown.notes
