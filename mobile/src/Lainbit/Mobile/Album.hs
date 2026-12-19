module Lainbit.Mobile.Album
  ( Album
  , Shot (..)
  , gathered
  , addressOf
  , sourceAt
  , homeOf
  ) where

import Data.Char (isAlphaNum)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Text qualified as T
import Data.Time.Clock (UTCTime)
import Data.Time.Clock.POSIX (utcTimeToPOSIXSeconds)
import Lainbit.Notes (PageName)
import Lainbit.Picture (Picture (..))
import Lainbit.Store (Media (..), Store, mediaNames, mediaPath)
import Numeric (showIntAtBase)

type Album = Map Text FilePath

data Shot = Shot
  { page :: PageName
  , spot :: Maybe Int
  , holder :: Maybe PageName
  , source :: Text
  , path :: FilePath
  }
  deriving stock (Show, Eq)

schemeOf :: Media -> Text
schemeOf = \case
  Pictures -> "picture:"
  Sounds -> "sound:"

gathered :: Media -> Store -> IO Album
gathered media store = do
  names <- mediaNames store media
  pure (Map.fromList [(schemeOf media <> name, mediaPath store media name) | name <- names])

addressOf :: Album -> Picture -> Maybe Text
addressOf album picture
  | any (`T.isPrefixOf` picture.source) ["https://", "http://"] = Just picture.source
  | otherwise = ("file:" <>) . T.pack <$> Map.lookup picture.source album

homeOf :: Media -> Store -> Text -> FilePath
homeOf media store = mediaPath store media . T.filter isAlphaNum . T.drop (T.length (schemeOf media))

sourceAt :: Media -> Store -> UTCTime -> (Text, FilePath)
sourceAt media store now = (schemeOf media <> name, mediaPath store media name)
  where
    name = T.pack (showIntAtBase 36 (digits !!) ticks "")
    ticks = floor (utcTimeToPOSIXSeconds now * 1_000_000_000) :: Integer
    digits = ['0' .. '9'] <> ['a' .. 'z']
