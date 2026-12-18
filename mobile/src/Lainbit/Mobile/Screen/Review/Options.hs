module Lainbit.Mobile.Screen.Review.Options
  ( optionList
  ) where

import Data.Text qualified as T
import Lainbit.Flashcard (Option (..))
import Lainbit.Mobile.Choices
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
      choiceRow
        (number index)
        mark
        (if session.revealed then Nothing else Just (Pick index))
        badge
        ( rich
            ([keyed "text", grow, ink (choiceInk mark)] <> body 500 18 <> [leading 25.2])
            (runs "body" links option.text)
        )
      where
        mark
          | not session.revealed = Untried
          | option.right = Correct
          | session.chosen == Just index = Mistaken
          | otherwise = Dimmed
        badge
          | mark `elem` [Correct, Mistaken] =
              icon
                (if mark == Correct then "check-heavy" else "close")
                24
                paper
                [keyed "verdict", place Middle Middle]
          | otherwise =
              label
                ([keyed "name", place Middle Middle, ink (choiceInk mark)] <> body 700 18)
                (T.singleton letter)
