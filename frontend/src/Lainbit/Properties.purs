module Lainbit.Properties
  ( Properties
  , fromText
  , toText
  , takeTrailing
  , addTrailing
  ) where

import Prelude

import Data.Array as Array
import Data.Maybe (Maybe(..))
import Data.String (Pattern(..), joinWith, split, trim)
import Data.String.CodeUnits (drop, indexOf, take)
import Data.Traversable (traverse)
import Data.Tuple (Tuple(..))
import Foreign.Object (Object)
import Foreign.Object as Object

type Properties = Object String

known :: Array String
known = [ "icone", "cor", "capa", "fixada", "dentro", "ordem", "cover" ]

fromText :: String -> Maybe Properties
fromText text = Object.fromFoldable <$> traverse property (split (Pattern "\n") text)

toText :: Properties -> String
toText properties = joinWith "\n" (map line (Object.toUnfoldable properties))

line :: Tuple String String -> String
line (Tuple key value) = key <> ":: " <> value

property :: String -> Maybe (Tuple String String)
property text = do
  at <- indexOf (Pattern ":: ") text
  let
    key = take at text
    value = trim (drop (at + 3) text)
  if Array.elem key known && value /= "" then Just (Tuple key value) else Nothing

takeTrailing :: String -> String -> { text :: String, value :: Maybe String }
takeTrailing key text = case Array.unsnoc (split (Pattern "\n") text) of
  Just { init, last } | not (Array.null init), Just (Tuple found value) <- property last, found == key ->
    { text: joinWith "\n" init, value: Just value }
  _ -> { text, value: Nothing }

addTrailing :: String -> Maybe String -> String -> String
addTrailing key value text = case value of
  Just v -> text <> "\n" <> line (Tuple key v)
  Nothing -> text
