module Lainbit.Mobile.Screen.Finish
  ( finish
  , returning
  ) where

import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Lainbit.Exam (Plan (..))
import Lainbit.Exam qualified as Exam
import Lainbit.Mobile.Lessons (nextAfter)
import Lainbit.Mobile.Look
import Lainbit.Mobile.Model
import Lainbit.Mobile.Pieces (gridOf)
import Lainbit.Mobile.Screen.Review.Grade (wait)
import Lainbit.Mobile.Tokens
import Lainbit.Roadmap (Topic (..))
import Lainbit.Srs (Grade (..))
import Native.View

finish :: Model -> Topic -> View Msg
finish model topic =
  stack
    [keyed "finish", wide, place Middle End, margin 0 12 84 12, corner 28, fill raised]
    [ column
        [keyed "inside", wide]
        [ stack
            [keyed "scene", height 104, fill hue.ground]
            [image [keyed "art", width 84, height 84, contain, place Middle Middle] (art topic.track)]
        , column
            [keyed "words", pad 18, gap 12]
            ( [ label
                  ( [keyed "heading", balance, ink foreground, padding 0 36 0 0, leading 28.8, tracking (-0.015)]
                      <> display 700 24
                  )
                  ("Terminou " <> topic.title)
              , label
                  ([keyed "how", ink muted] <> copyText)
                  "Como foi? Isso decide quando ele volta em Revisar."
              , gridOf 2 8 8 (map choice choices)
              ]
                <> [onward next | not isExam, Just next <- [nextAfter model topic]]
            )
        ]
    , stack
        [ keyed "close"
        , width 38
        , height 38
        , place End Start
        , margin 14 14 0 0
        , corner radius.card
        , fill raised
        , onTap Dismiss
        ]
        [icon "close" 20 muted [keyed "icon", place Middle Middle]]
    ]
  where
    hue = toneOf topic.track
    isExam = case model.screens of
      Vestibular _ : _ -> True
      _ -> False
    choice (name, grade) =
      stack
        [ keyed name
        , grow
        , height 60
        , corner radius.card
        , fill (if isChosen then hue.tone else line)
        , onTap (Settle topic grade)
        ]
        [ column
            [keyed "words", wide, place Middle Middle, gap 2]
            ( label ([keyed "name", centered, single, ink letters] <> body 600 15 <> [leading 18]) name
                : [ label
                      ([keyed "wait", centered, single, ink letters, alpha 0.8] <> body 600 14 <> [leading 16.8])
                      (wait days)
                  | Just days <- [Exam.waitFor model.today topic.slug settled]
                  ]
            )
        ]
      where
        settled = Exam.settleAs grade model.today topic.slug model.exam
        isChosen = Map.lookup topic.slug settled.kept == Map.lookup topic.slug model.exam.kept
        letters = if isChosen then darkInk else foreground
    onward next =
      button
        ( [ keyed "next"
          , hug
          , padding 11 20 11 20
          , corner radius.card
          , fill line
          , ink foreground
          , onTap (Go (Discipline next.slug))
          ]
            <> actionText
        )
        ("Próximo: " <> next.title)

choices :: [(Text, Maybe Grade)]
choices =
  [ ("Foi difícil", Just Hard)
  , ("Foi bem", Just Good)
  , ("Já sabia", Just Easy)
  , ("Não voltar", Nothing)
  ]

returning :: Model -> Topic -> [View Msg]
returning model topic
  | Map.notMember topic.slug model.exam.kept = []
  | otherwise =
      [ row [keyed "returning", margin 14 0 0 0, gap 4] $
          case Exam.waitFor model.today topic.slug model.exam of
            Nothing ->
              [ told 500 [] "Fora da revisão."
              , told 600 [underline, onTap (Settle topic (Just Good))] "Voltar a revisar"
              ]
            Just days
              | days <= 0 -> [told 600 [underline, onTap (Tab Review)] "Está na hora de revisar"]
              | days == 1 -> [told 500 [] "Volta em Revisar amanhã"]
              | otherwise -> [told 500 [] ("Volta em Revisar em " <> wait days)]
      ]
  where
    front = (toneOf topic.track).front
    told weight attrs content =
      label ([keyed content, hug, ink front] <> attrs <> body weight 16 <> [leading 25.6]) content
