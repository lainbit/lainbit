module Lainbit.Mobile.Screen.Facts.Play
  ( play
  , secondsOf
  , shaky
  ) where

import Data.Text (Text)
import Data.Text qualified as T
import Lainbit.Facts
import Lainbit.Mobile.Look
import Lainbit.Mobile.Model hiding (Choice (..))
import Lainbit.Mobile.Reckoning
import Lainbit.Mobile.Tokens
import Lainbit.Round
import Lainbit.Tips (tipFor)
import Native.View

shaky :: Color
shaky = rgb 0xff8468

play :: Double -> Int -> Round -> View Msg
play across elapsed now =
  column
    [keyed "play", gap 20]
    [ row
        [keyed "progress", gap 14]
        [ row
            [keyed "track", grow, height 10, corner 5, fill raised]
            [ column [keyed "done", stretch portion, height 10, corner 5, fill accent] []
            , column [keyed "left", stretch (1 - portion), height 10] []
            ]
        , label
            ([keyed "count", hug, ink muted, single] <> captionText)
            (number (now.asked + 1) <> " de " <> number now.total)
        , button
            ([keyed "stop", hug, padding 6 10 6 10, ink muted, onTap (Reckon Leave)] <> controlText)
            "Parar"
        ]
    , stack
        ( [keyed "card", corner 30, fill yellow.ground]
            <> [ motion
                   [ Tween
                       { axis = Across
                       , values = [0, -8, 8, -8, 8, 0]
                       , seconds = 0.36
                       , elapsed = 0
                       , curve = easing
                       , cycle = Once
                       }
                   ]
               | now.fixing
               ]
        )
        ( [ column
              [keyed "inside", wide, padding 84 20 36 20]
              ([question across now] <> [correction now.fact | now.fixing])
          ]
            <> [ stack
                   ( [keyed "bear", width 46, height 46, corner 15, place Start Start, margin 18 0 0 20]
                       <> [fill (if now.fixing then shaky else faded paper 0.14)]
                   )
                   [icon face' 30 (if now.fixing then darkInk else paper) [keyed "face", place Middle Middle]]
               ]
            <> (if now.fixing then [] else [chip, drain])
            <> [ row
                   [ keyed ("combo-" <> number run)
                   , hug
                   , place End Start
                   , margin 22 22 0 0
                   , padding 6 14 6 14
                   , corner 18
                   , fill yellow.tone
                   , gap 5
                   ]
                   [ label ([keyed "run", ink darkInk] <> display 800 18 <> [leading 22]) (number run)
                   , label ([keyed "unit", ink darkInk] <> body 650 14 <> [leading 22]) "seguidas"
                   ]
               | run >= 2
               ]
        )
    ]
  where
    portion = fromIntegral now.asked / fromIntegral (max 1 now.total)
    run = combo now.results
    isLate = elapsed > quick
    face'
      | now.fixing = "bear-lost"
      | run >= 5 = "bear-happy"
      | otherwise = "bear-calm"
    chip =
      label
        ( [ keyed "clock"
          , hug
          , place Middle Start
          , margin 28 0 0 0
          , padding 4 12 4 12
          , corner 14
          , fill (if isLate then shaky else faded paper 0.14)
          , ink (if isLate then darkInk else paper)
          , numeric
          ]
            <> body 700 14
            <> [leading 19]
        )
        (secondsOf elapsed)
    drain =
      column
        [ keyed ("drain-" <> number now.asked)
        , wide
        , height 8
        , place Start End
        , fill (if isLate then shaky else yellow.tone)
        , motion
            [ Tween
                { axis = Across
                , values = [0, negate across]
                , seconds = fromIntegral quick / 1000
                , elapsed = 0
                , curve = linear
                , cycle = Once
                }
            ]
        ]
        []

question :: Double -> Round -> View Msg
question across now
  | points < 32 =
      column
        [keyed "question", place Middle Start, hug, gap 12]
        [said 38 "before" prompt.before, column [keyed "slot", place Middle Start, hug] [answer 44]]
  | otherwise =
      row
        [keyed "question", place Middle Start, hug, gap 10]
        ( [said points "before" prompt.before, answer points]
            <> [said points "after" prompt.after | not (T.null prompt.after)]
        )
  where
    prompt = promptOf now.fact
    letters = fromIntegral (T.length prompt.before + T.length prompt.after) :: Double
    points = min 52 ((across - 76) / (0.56 * letters + 2.04))
    said scale name =
      label
        ( [keyed name, hug, single, centered, ink paper, numeric, tracking (-0.02)]
            <> display 800 scale
            <> [leading (scale * 1.1)]
        )
    answer scale =
      field
        ( [ keyed "answer"
          , width (scale * 2.04 + 16)
          , height (scale * 1.25)
          , corner 20
          , fill paper
          , ink darkInk
          , tint darkInk
          , numeric
          , centered
          , hint (if now.fixing then number (answerOf now.fact) else "?")
          , caret 0 (2 * now.asked + fromEnum now.fixing)
          , onType (\content _ -> Reckon (Enter content))
          ]
            <> [stroke 4 shaky | now.fixing]
            <> display 800 scale
            <> [leading (scale * 1.1)]
        )
        now.typed

correction :: Fact -> View Msg
correction fact =
  column
    [keyed "correction", margin 28 0 0 0, gap 10]
    [ label ([keyed "solved", wide, centered, ink paper] <> display 700 28 <> [leading 34]) (solved fact)
    , column
        [keyed "tip", wide, padding 14 18 14 18, corner radius.bar, fill paper, gap 2]
        [ label
            ([keyed "kind", ink (mix yellow.ground darkInk 0.8), tracking 0.06] <> body 800 12 <> [leading 16])
            "MACETE"
        , label ([keyed "text", ink darkInk] <> body 400 16 <> [leading 23.2]) (tipFor fact)
        ]
    , label
        ([keyed "how", wide, centered, ink (faded paper 0.75)] <> body 400 17 <> [leading 25])
        "Digite a resposta certa para seguir"
    ]

secondsOf :: Int -> Text
secondsOf millis = number (tenths `div` 10) <> "," <> number (tenths `mod` 10) <> " s"
  where
    tenths = (millis + 50) `div` 100
