module Lainbit.Mobile.Screen.Review.Options
  ( optionList
  ) where

import Data.Text qualified as T
import Lainbit.Flashcard (Option (..))
import Lainbit.Mobile.Look
import Lainbit.Mobile.Model
import Lainbit.Mobile.Rich (runs)
import Lainbit.Mobile.Session
import Lainbit.Mobile.Tokens
import Native.View

optionList :: Session -> Color -> [Option] -> View Msg
optionList session links options =
  column
    [keyed ("options-" <> number (length session.past)), margin 16 0 0 0, gap 8]
    (zipWith3 optionRow [0 ..] ['A' ..] options)
  where
    optionRow index letter option =
      row
        ( [ keyed (number index)
          , padding 12 18 12 12
          , corner radius.bar
          , gap 14
          , fill ground
          ]
            <> [onTap (Pick index) | not session.revealed]
        )
        [ stack
            [ keyed "letter"
            , width 36
            , height 36
            , corner radius.control
            , fill (if plainLook then raised else darkInk)
            ]
            [badge]
        , rich
            ([keyed "text", grow, ink color] <> body 500 18 <> [leading 25.2])
            (runs "body" links option.text)
        ]
      where
        picked = session.chosen == Just index
        plainLook = not session.revealed || not (option.right || picked)
        (ground, color)
          | not session.revealed = (panel, foreground)
          | option.right = (green.tone, darkInk)
          | picked = (danger, darkInk)
          | otherwise = (panel, muted)
        badge
          | plainLook =
              label
                ( [ keyed "name"
                  , place Middle Middle
                  , ink color
                  ]
                    <> body 700 18
                )
                (T.singleton letter)
          | otherwise =
              icon
                (if option.right then "check-heavy" else "close")
                24
                paper
                [ keyed "verdict"
                , place Middle Middle
                ]
