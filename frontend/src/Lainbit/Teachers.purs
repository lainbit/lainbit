module Lainbit.Teachers
  ( Teachers
  , load
  , save
  , prefer
  , preferred
  , arranged
  , available
  ) where

import Prelude

import Data.Argonaut.Core (stringify)
import Data.Argonaut.Decode (decodeJson, parseJson)
import Data.Argonaut.Encode (encodeJson)
import Data.Array as Array
import Data.Either (hush)
import Data.Maybe (Maybe, fromMaybe)
import Effect (Effect)
import Foreign.Object (Object)
import Foreign.Object as Object
import Lainbit.Dom (store, stored)
import Lainbit.Types (Lesson, Topic)

type Teachers = Object String

load :: Effect Teachers
load = do
  saved <- stored storageKey
  pure (fromMaybe Object.empty (saved >>= \text -> hush (parseJson text >>= decodeJson)))

save :: Teachers -> Effect Unit
save = store storageKey <<< stringify <<< encodeJson

prefer :: String -> Maybe String -> Teachers -> Teachers
prefer track teacher = Object.alter (const teacher) track

preferred :: Teachers -> String -> Maybe String
preferred teachers track = Object.lookup track teachers

arranged :: Maybe String -> Array Lesson -> Array Lesson
arranged favourite lessons = chosen.yes <> chosen.no
  where
  chosen = Array.partition (\lesson -> pure lesson.teacher == favourite) lessons

available :: Array Topic -> Array String
available = Array.nub <<< map _.teacher <<< Array.concatMap _.lessons

storageKey :: String
storageKey = "lainbit.teachers"
