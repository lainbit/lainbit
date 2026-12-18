module Lainbit.Mobile.Writing.Lettering
  ( Lettering (..)
  , letteringOf
  , rowHeight
  , leadingOf
  , spaceAbove
  , slackBelow
  , lettered
  , written
  ) where

import Data.Text (Text)
import Lainbit.Format (Kind (..))
import Lainbit.Mobile.Look (Paint (..))
import Lainbit.Mobile.Settings (Settings, textSize)
import Lainbit.Mobile.Tokens
import Native.View

data Lettering = Lettering
  { family :: Text
  , weight :: Double
  , scale :: Double
  , stretch :: Double
  , tracking :: Double
  , above :: Double
  }

lineStretch :: Double
lineStretch = 1.65

letteringOf :: Kind -> Lettering
letteringOf = \case
  Title ->
    Lettering
      { family = "display"
      , weight = 700
      , scale = 1.7
      , stretch = 1.25
      , tracking = -0.02
      , above = 0.5
      }
  Subtitle ->
    Lettering
      { family = "display"
      , weight = 700
      , scale = 1.3
      , stretch = 1.35
      , tracking = -0.015
      , above = 0.4
      }
  Heading ->
    Lettering
      { family = "display"
      , weight = 700
      , scale = 1.1
      , stretch = 1.5
      , tracking = -0.01
      , above = 0.3
      }
  Quote -> prose 1.04
  _ -> prose 1
  where
    prose scale =
      Lettering
        { family = "body"
        , weight = 400
        , scale
        , stretch = lineStretch
        , tracking = 0
        , above = 0
        }

rowHeight :: Settings -> Double
rowHeight settings = textSize settings * lineStretch

pointsOf :: Settings -> Kind -> Double
pointsOf settings kind = textSize settings * (letteringOf kind).scale

leadingOf, spaceAbove, slackBelow :: Settings -> Kind -> Double
leadingOf settings kind = pointsOf settings kind * (letteringOf kind).stretch
spaceAbove settings kind = pointsOf settings kind * (letteringOf kind).above
slackBelow settings kind = pointsOf settings kind * (lineStretch - (letteringOf kind).stretch)

lettered :: Settings -> Paint -> Kind -> [Attr msg]
lettered settings paint kind =
  [ face style.family style.weight
  , size (pointsOf settings kind)
  , leading (leadingOf settings kind)
  , ink color
  ]
    <> [tracking style.tracking | style.tracking /= 0]
    <> [struck | kind == Done]
  where
    style = letteringOf kind
    color = case kind of
      Done -> muted
      Quote | paint == Bare -> mix foreground muted 0.88
      _ -> written paint

written :: Paint -> Color
written = \case
  Inked color -> mix color foreground 0.82
  _ -> foreground
