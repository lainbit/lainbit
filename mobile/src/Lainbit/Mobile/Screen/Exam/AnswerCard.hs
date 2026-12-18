module Lainbit.Mobile.Screen.Exam.AnswerCard
  ( Cell (..)
  , answerCard
  ) where

import Data.Maybe (maybeToList)
import Data.Text (Text)
import Lainbit.Mobile.Look qualified as Look
import Lainbit.Mobile.Pieces (gridOf)
import Lainbit.Mobile.Tokens
import Native.View

data Cell msg = Cell
  { number :: Int
  , letter :: Maybe Text
  , ground :: Color
  , front :: Color
  , isFlagged :: Bool
  , isCurrent :: Bool
  , msg :: msg
  }

answerCard :: Double -> Double -> [Cell msg] -> View msg
answerCard room narrowest = gridOf across between between . zipWith cellOf [0 ..]
  where
    across = floor ((room + between) / (narrowest + between))
    between = 6

cellOf :: Int -> Cell msg -> View msg
cellOf index cell =
  stack
    [keyed ("cell-" <> Look.number index), grow, height 42, onTap cell.msg]
    ( [ column
          [keyed "ground", wide, tall, corner radius.control, fill cell.ground, centered]
          ( label
              ([keyed "number", wide, centered, ink cell.front] <> body 700 14 <> [leading 14])
              (Look.number cell.number)
              : [ label
                    ([keyed "letter", wide, centered, ink cell.front, alpha 0.8] <> body 700 11 <> [leading 13])
                    letter
                | letter <- maybeToList cell.letter
                ]
          )
      ]
        <> [ column
               ([keyed "flag", place End Start, margin 4 4 0 0, fill accent] <> circle 7)
               []
           | cell.isFlagged
           ]
        <> [ column
               [keyed "current", wide, tall, margin (-4) (-4) (-4) (-4), corner radius.card, stroke 3 foreground]
               []
           | cell.isCurrent
           ]
    )
