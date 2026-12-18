module Lainbit.Mobile.Screen.Exam.Setup
  ( setup
  ) where

import Data.Maybe (isJust)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Time.Calendar (Day, fromGregorian, toGregorian)
import Lainbit.Calendar (monthName, weekdayNames)
import Lainbit.Exam (Board (..), Change (..), Chosen (..), Plan (..))
import Lainbit.Exam qualified as Exam
import Lainbit.Mobile.Look
import Lainbit.Mobile.Menu (trigger)
import Lainbit.Mobile.Model
import Lainbit.Mobile.Pieces
import Lainbit.Mobile.Screen.Exam.Desk
import Lainbit.Mobile.Tokens
import Native.View

setup :: Model -> View Msg
setup model =
  column
    [keyed "exam-setup", padding 0 0 120 0]
    [ opening green (drawing "bit") Nothing title text []
    , column
        [keyed "sheet", margin 0 20 0 20, gap 48]
        [ section "Qual prova?" [gridOf 3 10 10 (map (boardChoice plan) [minBound .. maxBound])]
        , section "Quando é?" (map (examDate model) plan.exams)
        , section
            "Quanto tempo por dia?"
            [ flow [keyed "rhythms", margin 0 (-8) (-8) 0, gap 8] (map (rhythm plan) Exam.rhythms)
            , column [keyed "hours", margin 18 0 0 0] (zipWith (hourRow model) [0 ..] weekdayNames)
            ]
        , ready
        ]
    ]
  where
    plan = model.exam
    isReady = isJust plan.started
    title = if isReady then "Seu plano" else "Vamos montar seu plano"
    text
      | isReady = "Mude quando quiser. O que você já estudou continua valendo."
      | otherwise =
          "Diz quanto tempo você tem e pronto. Aí é só abrir, ver o que caiu pra hoje (nunca é muita coisa) e ir riscando. Faltou um dia? Acontece."
    section name content =
      column
        [keyed name]
        (label ([keyed "heading", ink foreground, margin 0 0 16 0] <> headingText) name : content)
    ready =
      button
        ( [ keyed "ready"
          , hug
          , padding 14 26 14 26
          , corner radius.bar
          , fill accent
          , ink darkInk
          , onTap (if isReady then Tab (Vestibular Today) else Replan Begin)
          ]
            <> body 600 17
        )
        (if isReady then "Pronto" else "Montar meu plano")

chip :: Text -> Bool -> [Attr Msg] -> [Attr Msg]
chip name active attrs =
  [ keyed name
  , corner 14
  , fill (if active then green.tone else panel)
  , ink (if active then darkInk else foreground)
  ]
    <> attrs

boardChoice :: Plan -> Board -> View Msg
boardChoice plan board =
  column
    (chip name active [grow, padding 8 8 10 8, gap 8, onTap (Replan (Enrol board))])
    [ stack [keyed "frame", wide, height 68] [logo board 88 60 `placed` place Middle Middle]
    , label
        ([keyed "name", wide, centered, ink (if active then darkInk else foreground)] <> actionText)
        name
    ]
  where
    name = Exam.boardName board
    active = any ((== board) . (.board)) plan.exams
    placed view attr = column [keyed "center", hug, attr] [view]

rhythm :: Plan -> (Text, [Int]) -> View Msg
rhythm plan (name, week) =
  button
    (chip name (plan.week == week) [padding 10 18 10 18, onTap (Replan (Rhythm week))] <> actionText)
    name

hourRow :: Model -> Int -> Text -> View Msg
hourRow model index name =
  row
    [keyed name, height 44]
    [label ([keyed "name", grow, ink foreground] <> copyText) name, hourChoice model index]

examDate :: Model -> Chosen -> View Msg
examDate model one =
  column
    [keyed (T.pack (show one.board)), padding 5 0 5 0, gap 4]
    ( row
        [keyed "name", gap 14]
        [logo one.board 68 40, named]
        : case one.date of
          Nothing ->
            [ button
                ( [ keyed "choose"
                  , hug
                  , margin 6 0 0 0
                  , padding 9 16 9 16
                  , corner radius.card
                  , fill panel
                  , ink foreground
                  , onTap (Replan (Schedule one.board (Just usual)))
                  ]
                    <> controlText
                )
                "Escolher o dia"
            ]
          Just day -> [pieces day]
    )
  where
    named
      | one.board == Other =
          field
            ( [ keyed "field"
              , grow
              , corner 14
              , padding 11 16 11 16
              , fill panel
              , ink foreground
              , tint accent
              , onType (\content _ -> Replan (Entitle content))
              ]
                <> copyText
            )
            one.label
      | otherwise = label ([keyed "text", ink foreground] <> body 700 18) one.label
    usual = fromGregorian (if month >= 11 then year + 1 else year) 11 1
    (year, month, _) = toGregorian model.today
    pieces :: Day -> View Msg
    pieces day =
      let (chosenYear, chosenMonth, date) = toGregorian day
          piece name content choice = trigger name foreground [] content (Choose . ExamMenu choice)
       in flow
            [keyed "pieces", margin 0 0 0 (-12)]
            [ piece "day" (number date) (DayOf one.board day)
            , piece "month" (monthName chosenMonth) (MonthOf one.board day)
            , piece "year" (T.pack (show chosenYear)) (YearOf one.board day)
            , label
                ( [keyed "unknown", hug, padding 8 10 8 10, ink muted, onTap (Replan (Schedule one.board Nothing))]
                    <> body 500 15
                )
                "Ainda não sei"
            ]
