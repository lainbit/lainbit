module Lainbit.Mobile.Screen.Review.Grade
  ( GradeLook (..)
  , gradeLook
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
