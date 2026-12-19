module Lainbit.Picture
  ( Picture (..)
  , fromText
  , toText
  , tidy
  ) where

import Control.Monad (guard)
import Data.Char (isSpace)
import Data.Text (Text)
import Data.Text qualified as T

data Picture = Picture
  { source :: Text
  , caption :: Text
  }
  deriving stock (Show, Eq)

fromText :: Text -> Maybe Picture
fromText text = do
  (caption, rest) <- T.breakOn "](" <$> T.stripPrefix "![" (T.strip text)
  source <- T.stripSuffix ")" =<< T.stripPrefix "](" rest
  guard (not (T.null source) && T.all fitsSource source && T.all fitsCaption caption)
  pure Picture {source, caption}
  where
    fitsSource letter = not (isSpace letter) && letter `notElem` ("()" :: String)
    fitsCaption letter = letter `notElem` ("]\n" :: String)

toText :: Picture -> Text
toText picture = "![" <> picture.caption <> "](" <> picture.source <> ")"

tidy :: Text -> Text
tidy = T.map $ \case
  ']' -> ')'
  '\n' -> ' '
  letter -> letter
