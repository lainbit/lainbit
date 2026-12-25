module Lainbit.Mobile.Petals
  ( Flight
  , drifting
  , gusting
  , petalOf
  , shower
  ) where

import Data.Text (Text)
import Lainbit.Mobile.Look
import Native.View

shower :: Text -> View msg
shower name =
  stack
    [keyed ("shower-" <> name), wide, tall, unclip]
    (map (petalOf (rgb 0xf7b4d6) gusting) [1 .. 36])

data Flight = Flight
  { pace :: Double
  , ahead :: Double
  , flow' :: Curve
  , lasting :: Cycle
  }

drifting, gusting :: Flight
drifting = Flight {pace = 1, ahead = 1, flow' = linear, lasting = Looping}
gusting = Flight {pace = 4.5, ahead = 0, flow' = Curve 0.2 0.7 0.4 1, lasting = Once}

petalOf :: Color -> Flight -> Int -> View msg
petalOf color flight index =
  stack
    [ keyed (number index)
    , place End End
    , margin 0 (8 + (from - 20) * zoom) (rise * zoom) 0
    , motion
        [ travel Across [0, negate far]
        , travel Down [0, fall]
        , travel Opacity ([0] <> replicate 12 1 <> [0])
        ]
    ]
    [ image
        [ keyed "petal"
        , width across
        , height (across * 0.66)
        , contain
        , tint color
        , motion [flutter Down [-11, 11], flutter Turn [-30, 150], flutter Squeeze [1, 0.6]]
        ]
        "icons/petal.png"
    ]
  where
    zoom = 0.8
    between every size' = fromIntegral ((index * every) `mod` size') :: Double
    from = between 47 340
    rise = 225 + between 41 110
    across = 10 + between 5 9
    far = max 150 (600 - from) * (60 + between 31 41) / 100
    fall = rise - 16 - between 29 80
    time = (11 + between 7 9) / flight.pace
    travel axis values =
      Tween
        { axis
        , values
        , seconds = time
        , elapsed = between 37 20 * flight.ahead
        , curve = flight.flow'
        , cycle = flight.lasting
        }
    flutter axis values = Tween {axis, values, seconds = time / 5, elapsed = 0, curve = easing, cycle = Returning}
