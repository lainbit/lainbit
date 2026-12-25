module Lainbit.Mobile.Screen.Facts.Setup
  ( setup
  , tips
  , panelOf
  , caption
  , title
  , forward
  ) where

import Data.Text (Text)
import Data.Text qualified as T
import Lainbit.Facts
import Lainbit.Mobile.Look
import Lainbit.Mobile.Model hiding (Choice (..))
import Lainbit.Mobile.Pieces (gridOf)
import Lainbit.Mobile.Reckoning
import Lainbit.Mobile.Tokens
import Lainbit.Round qualified as Round
import Lainbit.Tips (samples, tipFor)
import Native.View

panelOf :: Text -> [View Msg] -> View Msg
panelOf name = column [keyed name, padding 22 18 24 18, corner radius.sheet, fill panel]

caption :: Color -> Text -> View Msg
caption color content =
  label
    ([keyed ("caption-" <> content), ink color, tracking 0.04] <> body 700 13 <> [leading 20])
    (T.toUpper content)

title :: Text -> View Msg
title = label ([keyed "title", balance, ink foreground, margin 0 0 6 0] <> headingText)

forward :: Text -> Msg -> Text -> View Msg
forward name msg =
  button
    ( [ keyed name
      , hug
      , centered
      , padding 15 42 15 42
      , corner radius.bar
      , fill accent
      , ink darkInk
      , onTap msg
      ]
        <> body 600 17
        <> [leading 22]
    )

setup :: Double -> Reckoning -> View Msg
setup across now =
  panelOf
    "setup"
    [ title "Treino livre"
    , label
        ([keyed "hint", ink muted, margin 0 0 26 0] <> copyText)
        "Treine o que quiser. As contas novas do treino de hoje saem do que estiver marcado aqui."
    , group "Tabuadas" tables
    , group "Outros treinos" others
    , caption muted (if isTable now.operation then "Tabuadas" else "Grupos")
    , flow
        [keyed "rows", margin 10 (-8) 20 0, width (across - 28)]
        ( map chip (rowsOf now.operation)
            <> [ button
                   ( [ keyed "every"
                     , hug
                     , height 48
                     , padding 0 14 0 14
                     , margin 0 8 8 0
                     , ink muted
                     , onTap (Reckon EveryRow)
                     ]
                       <> captionText
                       <> [leading 48]
                   )
                   "Todas"
               ]
        )
    , row
        [keyed "begin", gap 16]
        [ if null chosen
            then column [keyed "off", hug, alpha 0.4] [forward "start" (Reckon Begin) "Começar"]
            else forward "start" (Reckon Begin) "Começar"
        , label
            ([keyed "size", grow, ink muted] <> copyText <> [leading 21])
            (number Round.size <> " contas por rodada")
        ]
    ]
  where
    chosen = chosenRows now.operation now.rows
    group name operations =
      column
        [keyed name, margin 0 0 24 0, gap 10]
        [caption muted name, gridOf 2 8 8 (map kind operations)]
    kind operation =
      row
        [ keyed (T.pack (show operation))
        , grow
        , padding 9 6 9 9
        , gap 10
        , corner radius.bar
        , fill (if isActive then foreground else bg)
        , onTap (Reckon (Training operation))
        ]
        [ stack
            ( [keyed "symbol", width 38, height 38, corner 13, fill (toneFor operation).tone]
                <> [turned (-6) | isActive]
            )
            [ label
                ([keyed "sign", place Middle Middle, ink darkInk, single] <> display 800 18 <> [leading 22])
                (symbolOf operation)
            ]
        , column
            [keyed "words", grow]
            [ label
                ([keyed "name", single, ink (if isActive then bg else foreground)] <> body 700 14.5 <> [leading 18])
                (nameOf operation)
            , label
                ( [keyed "example", single, ink (if isActive then faded bg 0.7 else muted)]
                    <> body 500 13
                    <> [leading 16]
                )
                (exampleOf operation)
            ]
        ]
      where
        isActive = operation == now.operation
    chip row' =
      button
        ( [ keyed (number row')
          , height 48
          , centered
          , margin 0 8 8 0
          , corner 15
          , fill (if isOn then yellow.tone else bg)
          , ink (if isOn then darkInk else foreground)
          , onTap (Reckon (Toggling row'))
          ]
            <> ( if isTable now.operation
                   then [width 48] <> display 700 19
                   else [hug, padding 0 14 0 14] <> display 700 15
               )
            <> [leading 48]
        )
        (rowLabel now.operation row')
      where
        isOn = row' `elem` chosen

tips :: Operation -> View Msg
tips operation =
  column
    [keyed "tips", gap 10]
    (title ("Macetes de " <> T.toLower (nameOf operation)) : map tipCard (samples operation))
  where
    tipCard fact =
      row
        [keyed (solved fact), corner 22, fill panel]
        [ column [keyed "edge", width 4, tall, fill yellow.tone] []
        , column
            [keyed "words", grow, padding 18 20 18 16, gap 6]
            [ label ([keyed "solved", ink foreground] <> display 800 20 <> [leading 25]) (solved fact)
            , label ([keyed "tip", ink muted] <> body 400 15 <> [leading 21.75]) (tipFor fact)
            ]
        ]

nameOf, exampleOf, symbolOf :: Operation -> Text
nameOf = \case
  Multiply -> "Multiplicação"
  Add -> "Adição"
  Subtract -> "Subtração"
  Divide -> "Divisão"
  Squares -> "Quadrados"
  Roots -> "Raízes"
  Powers -> "Potências"
  Complements -> "Completar"
  Doubles -> "Dobros"
  Halves -> "Metades"
  Percents -> "Porcentagem"
exampleOf = \case
  Multiply -> "6 × 7"
  Add -> "7 + 8"
  Subtract -> "15 − 8"
  Divide -> "42 ÷ 6"
  Squares -> "13²"
  Roots -> "√144"
  Powers -> "2⁸, 4³"
  Complements -> "64 + ? = 100"
  Doubles -> "dobro de 37"
  Halves -> "metade de 74"
  Percents -> "25% de 48"
symbolOf = \case
  Multiply -> "×"
  Add -> "+"
  Subtract -> "−"
  Divide -> "÷"
  Squares -> "x²"
  Roots -> "√"
  Powers -> "xⁿ"
  Complements -> "?"
  Doubles -> "2×"
  Halves -> "½"
  Percents -> "%"

toneFor :: Operation -> Tone
toneFor = \case
  Multiply -> coral
  Add -> green
  Subtract -> blue
  Divide -> purple
  Squares -> orange
  Roots -> pink
  Powers -> lime
  Complements -> sand
  Doubles -> blue
  Halves -> green
  Percents -> coral
