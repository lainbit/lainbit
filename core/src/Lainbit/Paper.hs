module Lainbit.Paper
  ( Area (..)
  , areaCode
  , areaName
  , tracksOf
  , Language (..)
  , oneOf
  ) where

import Data.Aeson (FromJSON (..), FromJSONKey, ToJSON (..), ToJSONKey, Value (String), withText)
import Data.Aeson.Types (Parser)
import Data.Text (Text)
import Data.Text qualified as T
import GHC.Generics (Generic)
import Lainbit.Roadmap (Track (..))

data Area = Letters | Humanities | Nature | Numeracy
  deriving stock (Show, Eq, Ord, Enum, Bounded, Generic)
  deriving anyclass (ToJSONKey, FromJSONKey)

instance FromJSON Area where
  parseJSON = oneOf [(areaCode area, area) | area <- [minBound .. maxBound]]

instance ToJSON Area where
  toJSON = String . areaCode

areaCode :: Area -> Text
areaCode = \case
  Letters -> "languages"
  Humanities -> "humanities"
  Nature -> "sciences"
  Numeracy -> "math"

areaName :: Area -> Text
areaName = \case
  Letters -> "Linguagens"
  Humanities -> "Humanas"
  Nature -> "Natureza"
  Numeracy -> "Matemática"

tracksOf :: Area -> [Track]
tracksOf = \case
  Letters -> [Portuguese]
  Humanities -> [History, Geography, Society]
  Nature -> [Physics, Chemistry, Biology]
  Numeracy -> [SchoolMath]

data Language = English | Spanish
  deriving stock (Show, Read, Eq, Enum, Bounded)

instance FromJSON Language where
  parseJSON = oneOf [(languageCode language, language) | language <- [minBound .. maxBound]]

instance ToJSON Language where
  toJSON = String . languageCode

languageCode :: Language -> Text
languageCode = \case
  English -> "en"
  Spanish -> "es"

oneOf :: [(Text, a)] -> Value -> Parser a
oneOf names = withText "name" $ \name ->
  maybe (fail ("unknown name " <> T.unpack name)) pure (lookup name names)
