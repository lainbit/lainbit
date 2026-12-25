module Lainbit.Mobile.Screen.Facts
  ( facts
  ) where

import Data.List (nub, sortOn)
import Data.Maybe (isNothing)
import Data.Ord qualified as Ord
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import Data.Time.Calendar (Day, addDays)
import Lainbit.Calendar (weekdayOf)
import Lainbit.Facts (dueBy, dueFacts, freshFacts, quick, solved, streakOf)
import Lainbit.Mobile.Look
import Lainbit.Mobile.Model hiding (Choice (..))
import Lainbit.Mobile.Pieces hiding (lookOf)
import Lainbit.Mobile.Reckoning
import Lainbit.Mobile.Screen.Facts.Board
import Lainbit.Mobile.Screen.Facts.Play
import Lainbit.Mobile.Screen.Facts.Setup
import Lainbit.Mobile.Tokens
import Lainbit.Round (Result (..), best)
import Native.Runtime (Window (..))
import Native.View

facts :: Model -> View Msg
facts model =
  column
    [keyed "facts", padding 0 0 120 0]
    ( [ cover
          yellow
          (Just (drawing "Mathematics"))
          30
          118
          []
          [ headline yellow "Contas de cabeça"
          , lead yellow "Treine tabuada e contas rápidas um pouquinho por dia, até saber tudo de cabeça."
          ]
      | not isAnswering
      ]
        <> [sheet]
    )
  where
    now = model.reckoning
    across = model.window.across - 2 * gutter
    isAnswering = case now.stage of
      Answering _ -> True
      _ -> False
    sheet =
      column
        [keyed "sheet", margin (if isAnswering then 12 else 0) gutter 0 gutter, gap 28]
        ( case now.stage of
            Choosing -> [todayCard model, setup across now, tips now.operation, board across now]
            Answering round' -> [play across now.elapsed round']
            Finished results isDaily ->
              [finished across results isDaily]
                <> [todayCard model | isDaily]
                <> [board across now]
        )

todayCard :: Model -> View Msg
todayCard model =
  column
    [keyed "today", padding 24 22 24 22, corner radius.sheet, fill yellow.ground]
    [ row
        [keyed "streak", hug, gap 12]
        [ image [keyed "art", width 84, height 70, contain] (drawing (if isWaiting then "flame" else "sleep"))
        , row
            [keyed "count", hug, padding 7 16 7 16, corner 18, fill paper, gap 5, place Start Middle]
            [ label ([keyed "number", ink darkInk] <> display 800 18 <> [leading 22]) (number streak)
            , label
                ([keyed "unit", ink darkInk] <> body 600 14 <> [leading 22])
                (if streak == 1 then "dia seguido" else "dias seguidos")
            ]
        ]
    , caption yellow.tone "Treino de hoje"
    , label
        ([keyed "title", balance, ink paper, margin 4 0 20 0] <> display 800 30 <> [leading 32])
        (if isWaiting then waiting else "Feito por hoje")
    , if isWaiting
        then forward "start" (Reckon BeginToday) "Começar"
        else
          label
            ([keyed "tomorrow", ink (faded paper 0.85), margin (-8) 0 0 0] <> body 400 17 <> [leading 26])
            tomorrow
    , row
        [keyed "week", hug, gap 10, margin 26 0 0 0, unclip]
        ([dot (addDays (negate ago) today) | ago <- [6, 5 .. 0]])
    ]
  where
    today = model.today
    now = model.reckoning
    reviews = length (dueFacts today now.progress)
    fresh = length (freshFacts today now.progress (poolOf now))
    isWaiting = reviews + fresh > 0
    streak = streakOf today now.days
    waiting
      | reviews == 0 = several fresh "conta nova" "contas novas"
      | fresh == 0 = several reviews "conta para revisar" "contas para revisar"
      | otherwise = number reviews <> " para revisar e " <> several fresh "nova" "novas"
    tomorrow = case dueBy (addDays 1 today) now.progress of
      0 -> "Amanhã não tem revisão, só contas novas."
      count -> "Amanhã " <> several count "conta volta" "contas voltam" <> "."
    dot :: Day -> View Msg
    dot day =
      column
        [keyed (T.pack (show day)), hug, gap 5, unclip]
        [ stack
            ( [keyed "dot"]
                <> circle 30
                <> [fill (if isDone then yellow.tone else faded paper 0.14)]
                <> [stroke 2 paper | day == today]
            )
            [icon "check-heavy" 16 darkInk [keyed "check", place Middle Middle] | isDone]
        , label
            ( [keyed "name", width 30, centered, ink (faded paper (if day == today then 1 else 0.7))]
                <> body 700 12
                <> [leading 15]
            )
            (T.take 1 (weekdayOf day))
        ]
      where
        isDone = day `Set.member` now.days

finished :: Double -> [Result] -> Bool -> View Msg
finished across results isDaily =
  panelOf
    "done"
    [ row
        [keyed "top", gap 18, margin 0 0 24 0]
        [ image [keyed "art", width 88, height 74, contain] (drawing (if share >= 90 then "flame" else "bit"))
        , column
            [keyed "words", grow, gap 6]
            [ label ([keyed "cheer", balance, ink foreground] <> display 800 30 <> [leading 33]) cheer
            , label
                ([keyed "after", ink muted] <> body 400 17 <> [leading 25])
                (if share >= 70 then "Amanhã tem mais." else "As que você errou voltam amanhã.")
            ]
        ]
    , row
        [keyed "stats", gap 10, margin 0 0 26 0]
        [ stat (rgb 0x84dfb8) (number right <> "/" <> number total) "acertos"
        , stat (rgb 0x8cc8ff) (secondsOf average) "por conta, em média"
        , stat (rgb 0xffd04f) (number (best results)) "seguidas, no máximo"
        ]
    , listed
        "Erradas"
        (Just shaky)
        (nub [solved result.fact | result <- reverse results, not result.correct])
    , listed
        "Mais demoradas"
        Nothing
        [solved result.fact <> ", " <> secondsOf result.millis | result <- slowest]
    , row
        [keyed "actions", hug, gap 16]
        ( if isDaily
            then [forward "back" (Reckon Leave) "Voltar"]
            else
              [ forward "again" (Reckon Begin) "Outra rodada"
              , button
                  ([keyed "back", hug, padding 14 10 14 10, ink muted, onTap (Reckon Leave)] <> controlText)
                  "Voltar"
              ]
        )
    ]
  where
    total = length results
    hits = filter (.correct) results
    right = length hits
    share = right * 100 `div` max 1 total
    average = sum (map (.millis) hits) `div` max 1 right
    slowest = take 3 (sortOn (Ord.Down . (.millis)) (filter ((> quick) . (.millis)) hits))
    cheer
      | share == 100 = "Gabaritou!"
      | share >= 90 = "Mandou muito bem"
      | share >= 70 = "Boa!"
      | otherwise = "Faz parte"
    stat :: Color -> Text -> Text -> View Msg
    stat color value name =
      column
        [keyed name, grow, tall, pad 12, corner 20, fill color, gap 2]
        [ label ([keyed "value", ink darkInk, numeric, single] <> display 800 22 <> [leading 25]) value
        , label ([keyed "name", ink (faded darkInk 0.75)] <> body 600 13 <> [leading 17]) name
        ]
    listed name edge items
      | null items = column [keyed name, height 0] []
      | otherwise =
          column
            [keyed name, margin 0 0 22 0, gap 10]
            [ caption muted name
            , flow [keyed "items", margin 0 (-8) (-8) 0] (map (chip edge) items)
            ]
    chip edge content =
      row
        [keyed content, hug, limit (across - 44), margin 0 8 8 0, corner radius.control, fill bg]
        ( [column [keyed "edge", width 4, tall, fill color] [] | Just color <- [edge]]
            <> [ label
                   ( [keyed "text", ink foreground, numeric, padding 8 14 8 (if isNothing edge then 14 else 10)]
                       <> body 650 16
                   )
                   content
               ]
        )
