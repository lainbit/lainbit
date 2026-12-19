module Lainbit.Mobile.Screen.Exam.Timer
  ( timer
  ) where

import Lainbit.Mobile.Clock
import Lainbit.Mobile.Model
import Lainbit.Mobile.Pieces (leadingTo)
import Lainbit.Mobile.Tokens
import Native.View

timer :: Color -> [Attr Msg] -> Clock Destination -> View Msg
timer resting attrs clock =
  column
    ([keyed "timer", padding 10 6 8 10, corner 14, fill ground] <> attrs)
    [ column
        [keyed "facing", onTap (leadingTo clock.place)]
        [ label
            ([keyed "left", ink front] <> display 700 24 <> [leading 26.4])
            (if isOver clock then "Acabou o tempo" else remaining clock)
        , label ([keyed "name", single, ink back] <> body 400 14) clock.name
        ]
    , row
        [keyed "actions", margin 0 0 0 (-8), gap 2]
        ( [ action "toggle" (if isRunning clock then "Pausar" else "Continuar") ToggleClock | not (isOver clock)
          ]
            <> [action "stop" (if isOver clock then "Fechar" else "Parar") StopClock]
        )
    ]
  where
    (ground, front, back)
      | isOver clock = (accent, darkInk, darkInk)
      | otherwise = (resting, foreground, muted)
    action key name msg =
      label ([keyed key, hug, padding 6 8 6 8, ink back, onTap msg] <> body 600 14) name
