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
isKept key = Array.elem key (choices <> lists <> places) || isJust (stripPrefix (Pattern "lainbit.folded.") key)

pick :: Keeps -> Keeps
pick = Object.filterKeys isKept

join :: Keeps -> Keeps -> Keeps
join own saved = Object.mapWithKey (\key text -> joined key (Object.lookup key own) text) (Object.filterWithKey usable (pick saved))

usable :: String -> String -> Boolean
usable key text = not (Array.elem key choices) || isJust (choicesIn text)

joined :: String -> Maybe String -> String -> String
joined key own saved = case own of
  Nothing -> saved
  Just text
    | Array.elem key choices -> stringify (encodeJson (Object.unions (Array.catMaybes [ choicesIn text, choicesIn saved ])))
    | Array.elem key lists -> joinWith "\n" (Array.nub (Array.filter (_ /= "") (split (Pattern "\n") text <> split (Pattern "\n") saved)))
    | otherwise -> text

choicesIn :: String -> Maybe (Object String)
choicesIn text = hush (parseJson text >>= decodeJson)

choices :: Array String
choices = [ "lainbit.settings", "lainbit.teachers" ]

lists :: Array String
lists = [ "lainbit.open", "lainbit.recent" ]

places :: Array String
places = [ "lainbit.course", "lainbit.sidebar", "lainbit.areas.open", "lainbit.exam.folded" ]
