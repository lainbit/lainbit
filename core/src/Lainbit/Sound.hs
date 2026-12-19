module Lainbit.Sound
  ( fromText
  ) where

import Control.Monad (guard)
import Data.Text (Text)
import Data.Text qualified as T
import Lainbit.Picture (Picture (..))
import Lainbit.Picture qualified as Picture

fromText :: Text -> Maybe Picture
fromText text = do
  found <- Picture.fromText text
  guard ("sound:" `T.isPrefixOf` found.source)
  pure found
