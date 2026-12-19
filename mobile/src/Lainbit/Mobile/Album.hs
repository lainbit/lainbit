module Lainbit.Mobile.Album
  ( Album
  , Shot (..)
  , gathered
  , addressOf
  , sourceAt
  ) where

import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Text qualified as T
import Data.Time.Clock (UTCTime)
import Data.Time.Clock.POSIX (utcTimeToPOSIXSeconds)
import Lainbit.Notes (PageName)
import Lainbit.Picture (Picture (..))
import Lainbit.Store (Store, pictureNames, picturePath)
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

scheme :: Text
scheme = "picture:"

gathered :: Store -> IO Album
gathered store = do
  names <- pictureNames store
  pure (Map.fromList [(scheme <> name, picturePath store name) | name <- names])

addressOf :: Album -> Picture -> Maybe Text
addressOf album picture
  | any (`T.isPrefixOf` picture.source) ["https://", "http://"] = Just picture.source
  | otherwise = ("file:" <>) . T.pack <$> Map.lookup picture.source album

sourceAt :: Store -> UTCTime -> (Text, FilePath)
sourceAt store now = (scheme <> name, picturePath store name)
  where
    name = T.pack (showIntAtBase 36 (digits !!) ticks "")
    ticks = floor (utcTimeToPOSIXSeconds now * 1_000_000_000) :: Integer
    digits = ['0' .. '9'] <> ['a' .. 'z']
