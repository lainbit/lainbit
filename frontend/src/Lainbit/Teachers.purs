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

import Data.Array as Array
import Data.Maybe (Maybe, fromMaybe)
import Effect (Effect)
import Foreign.Object (Object)
import Foreign.Object as Object
import Lainbit.Storage (Key)
import Lainbit.Storage as Storage
import Lainbit.Types (Lesson, Topic)

type Teachers = Object String

load :: Effect Teachers
load = fromMaybe Object.empty <$> Storage.read storageKey

save :: Teachers -> Effect Unit
save = Storage.write storageKey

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

storageKey :: Key Teachers
storageKey = Storage.key "lainbit.teachers"
