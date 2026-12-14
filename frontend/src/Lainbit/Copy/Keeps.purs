module Lainbit.Copy.Keeps (Keeps, isKept, pick, join) where

import Prelude hiding (join)

import Data.Argonaut.Core (stringify)
import Data.Argonaut.Decode (decodeJson, parseJson)
import Data.Argonaut.Encode (encodeJson)
import Data.Array as Array
import Data.Either (hush)
import Data.Maybe (Maybe(..), isJust)
import Data.String (Pattern(..), joinWith, split, stripPrefix)
import Foreign.Object (Object)
import Foreign.Object as Object

type Keeps = Object String

isKept :: String -> Boolean
isKept key = isListed || isFold
  where
  isListed = Array.elem key (choices <> lists <> places)
  isFold = isJust (stripPrefix (Pattern "lainbit.folded.") key)

pick :: Keeps -> Keeps
pick = Object.filterKeys isKept

join :: Keeps -> Keeps -> Keeps
join own saved = Object.mapWithKey merged (Object.filterWithKey usable (pick saved))
  where
  merged key = joined key (Object.lookup key own)

usable :: String -> String -> Boolean
usable key text = not (Array.elem key choices) || isJust (choicesIn text)

joined :: String -> Maybe String -> String -> String
joined key own saved = case own of
  Nothing -> saved
  Just text
    | Array.elem key choices -> joinedChoices text saved
    | Array.elem key lists -> joinedLines text saved
    | otherwise -> text

joinedChoices :: String -> String -> String
joinedChoices own saved = stringify (encodeJson (Object.unions known))
  where
  known = Array.mapMaybe choicesIn [ own, saved ]

joinedLines :: String -> String -> String
joinedLines own saved = joinWith "\n" (Array.nub (linesIn own <> linesIn saved))
  where
  linesIn = Array.filter (_ /= "") <<< split (Pattern "\n")

choicesIn :: String -> Maybe (Object String)
choicesIn text = hush (parseJson text >>= decodeJson)

choices :: Array String
choices = [ "lainbit.settings", "lainbit.teachers" ]

lists :: Array String
lists = [ "lainbit.open", "lainbit.recent" ]

places :: Array String
places = [ "lainbit.course", "lainbit.sidebar", "lainbit.areas.open", "lainbit.exam.folded" ]
