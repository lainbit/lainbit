module Lainbit.Mobile.Screen.Review.Grade
  ( GradeLook (..)
  , gradeLook
  , wait
  ) where

import Data.Text (Text)
import Lainbit.Mobile.Look
import Lainbit.Mobile.Tokens
import Lainbit.Srs (Grade (..))
import Native.View

data GradeLook = GradeLook
  { name :: Text
  , bear :: Text
  , color :: Color
  }

gradeLook :: Grade -> GradeLook
gradeLook = \case
  Again -> GradeLook {name = "Errei", bear = "bear-lost", color = danger}
  Hard -> GradeLook {name = "Difícil", bear = "bear-unsure", color = yellow.tone}
  Good -> GradeLook {name = "Bom", bear = "bear-calm", color = green.tone}
  Easy -> GradeLook {name = "Fácil", bear = "bear-happy", color = blue.tone}

wait :: Int -> Text
wait days
  | days <= 0 = "hoje"
  | days == 1 = "amanhã"
  | days < 31 = number days <> " dias"
  | days < 365 = several (per 30.4) "mês" "meses"
  | otherwise = several (per 365) "ano" "anos"
  where
    per :: Double -> Int
    per unit = round (fromIntegral days / unit)
    several amount one many = number amount <> " " <> if amount == 1 then one else many
