module Lainbit.Moment
  ( Moment (..)
  , marker
  , address
  , fromAddress
  , leading
  , clock
  , mentions
  ) where

import Control.Monad (guard)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Read (decimal)

data Moment = Moment
  { video :: Text
  , seconds :: Int
  }
  deriving stock (Show, Eq)

marker :: Moment -> Text
marker moment = "[" <> clock moment.seconds <> "](" <> address moment <> ") "

address :: Moment -> Text
address moment = site <> moment.video <> at <> number moment.seconds

fromAddress :: Text -> Maybe Moment
fromAddress source = do
  (video, rest) <- T.breakOn at <$> T.stripPrefix site source
  Right (seconds, "") <- decimal <$> T.stripPrefix at rest
  guard (not (T.null video))
  pure Moment {video, seconds}

leading :: Text -> Maybe (Text, Moment)
leading source = do
  (label, rest) <- T.breakOn "](" <$> T.stripPrefix "[" source
  (target, after) <- T.breakOn ")" <$> T.stripPrefix "](" rest
  moment <- fromAddress target
  guard (label == clock moment.seconds && not (T.null after))
  let spaced = if ") " `T.isPrefixOf` after then 2 else 1
  pure (T.take (T.length source - T.length after + spaced) source, moment)

mentions :: Text -> Text -> Bool
mentions video = T.isInfixOf (site <> video <> at)

clock :: Int -> Text
clock total
  | total >= 3600 = number hours <> ":" <> padded minutes <> ":" <> padded seconds
  | otherwise = number (total `div` 60) <> ":" <> padded seconds
  where
    (hours, rest) = total `divMod` 3600
    (minutes, seconds) = rest `divMod` 60
    padded = T.justifyRight 2 '0' . number

number :: Int -> Text
number = T.pack . show

site, at :: Text
site = "https://youtu.be/"
at = "?t="
