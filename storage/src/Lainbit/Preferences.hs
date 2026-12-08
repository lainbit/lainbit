module Lainbit.Preferences
  ( Preferences (..)
  , standard
  , loadPreferences
  , savePreferences
  ) where

import Data.Aeson (FromJSON, ToJSON, decodeStrict, encode)
import Data.ByteString qualified as BS
import Data.ByteString.Lazy qualified as LBS
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import GHC.Generics (Generic)
import Lainbit.Notes (PageName)
import Lainbit.Roadmap (Course (Computing))
import System.Directory (doesFileExist)

data Preferences = Preferences
  { course :: Course
  , sidebarHidden :: Bool
  , unfolded :: [PageName]
  , recent :: [PageName]
  , teachers :: Map Text Text
  }
  deriving stock (Show, Eq, Generic)
  deriving anyclass (FromJSON, ToJSON)

standard :: Preferences
standard =
  Preferences
    { course = Computing
    , sidebarHidden = False
    , unfolded = []
    , recent = []
    , teachers = Map.empty
    }

loadPreferences :: FilePath -> IO Preferences
loadPreferences path = do
  exists <- doesFileExist path
  if exists then fromMaybe standard . decodeStrict <$> BS.readFile path else pure standard

savePreferences :: FilePath -> Preferences -> IO ()
savePreferences path = BS.writeFile path . LBS.toStrict . encode
