module Lainbit.Mobile.Screen.Facts.Board
  ( board
  ) where

import Data.Text (Text)
import Lainbit.Facts
import Lainbit.Mobile.Look
import Lainbit.Mobile.Model hiding (Choice (..))
import Lainbit.Mobile.Reckoning
import Lainbit.Mobile.Screen.Facts.Setup (panelOf, title)
import Lainbit.Mobile.Tokens
import Native.View

board :: Double -> Reckoning -> View Msg
board across now =
  panelOf
    "board"
    [ title "O que já grudou"
    , label
        ([keyed "count", ink muted] <> body 600 15)
        (number (count Known) <> " de " <> number (length every) <> " fixadas")
    , row
        [keyed "bar", height 12, margin 14 0 24 0, corner 6, fill bg]
        [ column
            [keyed (levelName level), stretch (portion (count level)), height 12, fill (fst (paintFor level))]
            []
        | level <- [Known, Growing, Shaky, Unseen]
        , count level > 0
        ]
    , column [keyed "grid", gap 5] (map line' (rowsOf operation))
    , flow [keyed "legend", margin 20 (-20) (-8) 0] (map legend [minBound .. maxBound])
    , label
        ([keyed "hint", ink muted, margin 10 0 0 0] <> body 400 14 <> [leading 21])
        "As verdes você já sabe e só voltam daqui a algumas semanas."
    ]
  where
    operation = now.operation
    every = factsOf operation (rowsOf operation)
    chosen = chosenRows operation now.rows
    count level = length (filter ((== level) . levelOf now.progress) every)
    portion some = fromIntegral some / fromIntegral (max 1 (length every))
    (head', points) = if isTable operation then (34, 15) else (76, 12.5)
    side = (across - 36 - head' - 45) / 10
    line' one =
      row
        [keyed (number one), hug, gap 0]
        ( label
            ( [keyed "head", width head', single, ink (if one `elem` chosen then foreground else muted)]
                <> display 700 points
                <> [leading 28]
            )
            (rowLabel operation one)
            : map cell (factsOf operation [one])
        )
    cell fact =
      label
        ( [ keyed (number fact.step)
          , width side
          , height 28
          , margin 0 (if fact.step == 10 then 0 else 5) 0 0
          , corner 7
          , centered
          , single
          , numeric
          , fill ground
          , ink letters
          ]
            <> body 650 (if answerOf fact > 999 then 8 else if answerOf fact > 99 then 10 else 11)
            <> [leading 28]
        )
        (number (answerOf fact))
      where
        (ground, letters) = paintFor (levelOf now.progress fact)
    legend level =
      row
        [keyed (levelName level), hug, gap 8, margin 0 20 8 0]
        [ column [keyed "swatch", width 14, height 14, corner 5, fill (fst (paintFor level))] []
        , label ([keyed "name", ink muted] <> body 400 14) (levelName level)
        ]

paintFor :: Level -> (Color, Color)
paintFor = \case
  Unseen -> (bg, faded muted 0.7)
  Shaky -> (rgb 0xff8468, darkInk)
  Growing -> (rgb 0x8cc8ff, darkInk)
  Known -> (rgb 0x84dfb8, darkInk)

levelName :: Level -> Text
levelName = \case
  Unseen -> "Ainda não vista"
  Shaky -> "Errou da última vez"
  Growing -> "Aprendendo"
  Known -> "Fixada"
