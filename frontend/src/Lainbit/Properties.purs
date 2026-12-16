module Lainbit.Properties
  ( Properties
  , Property(..)
  , lookup
  , has
  , set
  , singleton
  , flag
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

data Property = Icon | Color | Scene | Pinned | Parent | Order | CoverShown

derive instance Eq Property

nameOf :: Property -> String
nameOf = case _ of
  Icon -> "icone"
  Color -> "cor"
  Scene -> "capa"
  Pinned -> "fixada"
  Parent -> "dentro"
  Order -> "ordem"
  CoverShown -> "cover"

known :: Array String
known = map nameOf [ Icon, Color, Scene, Pinned, Parent, Order, CoverShown ]

lookup :: Property -> Properties -> Maybe String
lookup property = Object.lookup (nameOf property)

has :: Property -> Properties -> Boolean
has property = Object.member (nameOf property)

set :: Property -> Maybe String -> Properties -> Properties
set property value = Object.alter (const value) (nameOf property)

singleton :: Property -> String -> Properties
singleton property = Object.singleton (nameOf property)

flag :: Boolean -> Maybe String
flag isOn = if isOn then Just "sim" else Nothing

fromText :: String -> Maybe Properties
fromText text = Object.fromFoldable <$> traverse entry (split (Pattern "\n") text)

toText :: Properties -> String
toText properties = joinWith "\n" (map line (Object.toUnfoldable properties))

line :: Tuple String String -> String
line (Tuple key value) = key <> ":: " <> value

entry :: String -> Maybe (Tuple String String)
entry text = do
  at <- indexOf (Pattern ":: ") text
  let
    key = take at text
    value = trim (drop (at + 3) text)
  if Array.elem key known && value /= "" then Just (Tuple key value) else Nothing

takeTrailing :: Property -> String -> { text :: String, value :: Maybe String }
takeTrailing wanted text = case Array.unsnoc (split (Pattern "\n") text) of
  Just { init, last } | not (Array.null init), Just (Tuple found value) <- entry last, found == nameOf wanted ->
    { text: joinWith "\n" init, value: Just value }
  _ -> { text, value: Nothing }

addTrailing :: Property -> Maybe String -> String -> String
addTrailing property value text = case value of
  Just v -> text <> "\n" <> line (Tuple (nameOf property) v)
  Nothing -> text
