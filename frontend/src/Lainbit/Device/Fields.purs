module Lainbit.Device.Fields
  ( record
  , value
  , text
  , number
  , whole
  , list
  ) where

import Prelude

import Control.Alternative (empty)
import Data.Argonaut.Core (Json, isNull, toArray, toNumber, toString)
import Data.Argonaut.Core as Json
import Data.Int as Int
import Data.Maybe (Maybe, fromMaybe)
import Data.Tuple (Tuple)
import Foreign.Object (Object)
import Foreign.Object as Object

record :: Array (Tuple String Json) -> Json
record = Json.fromObject <<< Object.fromFoldable

value :: String -> Object Json -> Maybe Json
value key from = Object.lookup key from >>= \json -> if isNull json then empty else pure json

text :: String -> Object Json -> Maybe String
text key from = Object.lookup key from >>= toString

number :: String -> Object Json -> Maybe Number
number key from = Object.lookup key from >>= toNumber

whole :: String -> Object Json -> Maybe Int
whole key from = number key from >>= Int.fromNumber

list :: String -> Object Json -> Array Json
list key from = fromMaybe [] (Object.lookup key from >>= toArray)
