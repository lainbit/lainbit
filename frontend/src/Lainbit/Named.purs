module Lainbit.Named
  ( encodeNamed
  , decodeNamed
  ) where

import Prelude

import Data.Argonaut.Core (Json)
import Data.Argonaut.Decode (JsonDecodeError(..), decodeJson)
import Data.Argonaut.Encode (encodeJson)
import Data.Array as Array
import Data.Either (Either, note)

encodeNamed :: forall value. (value -> String) -> value -> Json
encodeNamed name = encodeJson <<< name

decodeNamed :: forall value. Array value -> (value -> String) -> Json -> Either JsonDecodeError value
decodeNamed values name json = do
  text <- decodeJson json
  note (UnexpectedValue json) (Array.find (\value -> name value == text) values)
