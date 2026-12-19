module Lainbit.Mobile.Screen.Exam.Setup
  ( setup
  ) where

import Data.List (find)
import Data.Maybe (fromMaybe, isJust, listToMaybe)
import Data.Text (Text)
import Lainbit.Calendar (dateOf, weekdayNames)
import Lainbit.Exam (Board (..), Change (..), Chosen (..), Plan (..))
import Lainbit.Exam qualified as Exam
import Lainbit.Mobile.Look
import Lainbit.Mobile.Model
import Lainbit.Mobile.Pieces
import Lainbit.Mobile.Planning
import Lainbit.Mobile.Screen.Exam.Calendar
import Lainbit.Mobile.Screen.Exam.Desk
import Lainbit.Mobile.Tokens
import Lainbit.Study qualified as Study
import Native.View

setup :: Model -> View Msg
setup model =
  column
    [keyed "exam-setup", padding 0 0 120 0]
    [ opening green (drawing "bit") Nothing title text []
    , column
        [keyed "sheet", margin 0 gutter 0 gutter, gap 48]
        [ section
            "Quais provas você vai fazer?"
            ( listed "exams" (map (examRow model) [minBound .. maxBound])
                : [ label
                      ([keyed "stuck", ink muted, margin 12 0 0 0] <> copyText)
                      "Marque outra prova antes de tirar esta."
                  | model.planning.isStuck
                  , length plan.exams < 2
                  ]
            )
        , section
            "Quanto tempo você tem por dia?"
            ( gridOf 2 10 10 (map (rhythm plan isCustom) Exam.rhythms <> [dayByDay isCustom])
                : [ column
                      [keyed "custom", margin 10 0 0 0]
                      [listed "week" (zipWith3 dayRow [0 ..] weekdayNames plan.week)]
                  | isCustom
                  ]
            )
        , finish plan
        ]
    ]
  where
    plan = model.exam
    isCustom = fromMaybe (plan.week `notElem` map snd Exam.rhythms) model.planning.isCustom
    (title, text)
      | isJust plan.started =
          ("Seu plano", "Tudo é salvo na hora, e o que você já estudou continua valendo.")
      | otherwise =
          ( "Vamos montar seu plano"
          , "Diga a prova e o tempo que você tem. Todo dia aparece aqui o que estudar."
          )
    section name content =
      column
        [keyed name]
        (label ([keyed "heading", ink foreground, margin 0 0 16 0] <> headingText) name : content)

listed :: Text -> [View msg] -> View msg
listed name rows = column [keyed name, corner radius.bar, fill panel] (zipWith lined [0 ..] rows)
  where
    lined :: Int -> View msg -> View msg
    lined index shown =
      column
        [keyed (number index)]
        ([column [keyed "line", wide, height 1, fill line] [] | index > 0] <> [shown])

examRow :: Model -> Board -> View Msg
examRow model board =
  column
    [keyed "exam"]
    ( case found of
        Just exam
          | board == Other ->
              [ row
                  [keyed "main", padding 5 10 0 0, gap 8]
                  [row [keyed "mark", hug, padding 10 0 10 12, gap 10, toggle] mark, named exam]
              , row
                  [keyed "under", padding 12 10 12 10]
                  [column [keyed "space", grow] [], dateButton exam isOpen]
              ]
          | otherwise -> [whole [dateButton exam isOpen]]
        Nothing -> [whole []]
        <> [planner model exam | isOpen, exam <- foldMap pure found]
    )
  where
    found = find ((== board) . (.board)) model.exam.exams
    isChosen = isJust found
    isOpen = isChosen && model.planning.opened == Just board
    toggle = onTap (Replan (Enrol board))
    whole trailing =
      row
        [keyed "main", least 72, padding 0 10 0 0, gap 8]
        ( row [keyed "mark", grow, padding 18 0 18 12, gap 10, toggle] (mark <> [name])
            : trailing
        )
    mark =
      [ mask
          (if isChosen then "box-done" else "box")
          26
          (if isChosen then green.tone else rim)
          [keyed "box", margin 0 (-2) 0 (-2)]
      , logo board 54 36
      ]
    name =
      label
        ( [keyed "name", grow, ink (if isChosen then foreground else muted)]
            <> body (if isChosen then 650 else 500) 17
        )
        (if board == Other then "Outra prova" else Exam.boardName board)
    named exam =
      field
        ( [ keyed "field"
          , grow
          , corner 14
          , padding 11 16 11 16
          , fill raised
          , ink foreground
          , tint accent
          , onType (\content _ -> Replan (Entitle content))
          ]
            <> copyText
        )
        exam.label

dateButton :: Chosen -> Bool -> View Msg
dateButton exam isOpen =
  button
    ( [ keyed "when"
      , hug
      , single
      , padding 11.15 12 11.15 12
      , corner radius.card
      , fill raised
      , ink foreground
      , onTap (Arranging (if isOpen then Folding else Unfolding exam.board))
      ]
        <> captionText
    )
    (if isOpen then "Fechar" else maybe "Escolher o dia" dateOf exam.date)

planner :: Model -> Chosen -> View Msg
planner model exam =
  column
    [keyed "planner", padding 4 14 18 14, gap 8]
    ( calendar
        Calendar
          { hue = green
          , today = model.today
          , month = model.planning.month
          , chosen = exam.date
          , turn = Arranging . Turning
          , choose = Replan . Schedule exam.board . Just
          }
        : [ row
              [keyed "unmark"]
              [ label
                  ( [ keyed "text"
                    , grow
                    , centered
                    , padding 10 16 10 16
                    , ink muted
                    , onTap (Replan (Schedule exam.board Nothing))
                    ]
                      <> entryText
                  )
                  "Tirar a data"
              ]
          | isJust exam.date
          ]
    )

rhythm :: Plan -> Bool -> (Text, [Int]) -> View Msg
rhythm plan isCustom (name, week) =
  pace
    name
    (Study.duration (fromMaybe 0 (listToMaybe week)) <> " por dia")
    (not isCustom && plan.week == week)
    (Replan (Rhythm week))

dayByDay :: Bool -> View Msg
dayByDay isCustom = pace "Do meu jeito" "Escolher dia por dia" isCustom (Arranging DayByDay)

pace :: Text -> Text -> Bool -> Msg -> View Msg
pace name about isActive msg =
  column
    [ keyed name
    , grow
    , tall
    , padding 14 16 14 16
    , corner radius.bar
    , fill (if isActive then green.tone else panel)
    , gap 2
    , onTap msg
    ]
    [ label
        ( [keyed "name", ink (if isActive then darkInk else foreground)]
            <> display 700 18
            <> [leading 22.5]
        )
        name
    , label ([keyed "about", ink (if isActive then darkInk else muted)] <> body 500 14) about
    ]

dayRow :: Int -> Text -> Int -> View Msg
dayRow weekday name minutes =
  row
    [keyed "day", height 60, padding 8 14 8 18, gap 6]
    [ label ([keyed "name", grow, ink foreground] <> copyText) name
    , step "less" "−" (listToMaybe (reverse (takeWhile (< minutes) Exam.levels)))
    , label
        ( [keyed "time", width 84, centered, ink (if minutes == 0 then muted else foreground)]
            <> body 650 16
        )
        (spentOn minutes)
    , step "more" "+" (find (> minutes) Exam.levels)
    ]
  where
    step key sign next =
      fading (isJust next) $
        stack
          ( [keyed key, width 44, height 44, corner radius.card, fill raised]
              <> [onTap (Replan (Spend weekday value)) | Just value <- [next]]
          )
          [ label ([keyed "sign", hug, place Middle Middle, ink foreground] <> body 600 22 <> [leading 22]) sign
          ]

finish :: Plan -> View Msg
finish plan =
  column
    [keyed "finish", gap 12]
    [ button
        ( [ keyed "ready"
          , hug
          , padding 14 26 14 26
          , corner radius.bar
          , fill accent
          , ink darkInk
          , onTap act
          ]
            <> body 600 17
        )
        content
    , label
        ([keyed "total", ink muted] <> copyText)
        ( if total == 0
            then "Nenhum tempo de estudo na semana"
            else Study.duration total <> " de estudo por semana"
        )
    ]
  where
    total = sum plan.week
    (content, act)
      | isJust plan.started = ("Ver o que estudar hoje", Tab (Vestibular Today))
      | otherwise = ("Montar meu plano", Replan Begin)
