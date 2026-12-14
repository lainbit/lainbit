module Lainbit.Lessons
  ( Mark(..)
  , Visit
  , Visits
  , load
  , revise
  , marked
  , placed
  , markOf
  , markName
  , resumeAt
  , videoOf
  , upcoming
  , seen
  , clock
  ) where

import Prelude

import Control.Alt ((<|>))
import Data.Argonaut.Core (stringify)
import Data.Argonaut.Decode (decodeJson, parseJson)
import Data.Argonaut.Encode (encodeJson)
import Data.Array as Array
import Data.Either (hush)
import Data.Maybe (Maybe(..), fromMaybe, isJust, isNothing)
import Data.String (Pattern(..), split)
import Effect (Effect)
import Foreign.Object (Object)
import Foreign.Object as Object
import Lainbit.Dom (store, stored)
import Lainbit.Types (Lesson)

data Mark = Watched | Skipped | Unhelpful

derive instance Eq Mark

type Visit = { mark :: Maybe String, seconds :: Int }

type Visits = Object Visit

load :: Effect Visits
load = do
  saved <- stored storageKey
  pure (fromMaybe Object.empty (saved >>= \text -> hush (parseJson text >>= decodeJson)))

revise :: (Visits -> Visits) -> Effect Visits
revise change = do
  before <- load
  let after = change before
  when (after /= before) (store storageKey (stringify (encodeJson after)))
  pure after

marked :: String -> Maybe Mark -> Visits -> Visits
marked video mark = alter video \visit -> visit { mark = map markName mark }

placed :: String -> Int -> Visits -> Visits
placed video seconds = alter video \visit -> visit { seconds = seconds }

alter :: String -> (Visit -> Visit) -> Visits -> Visits
alter video change = Object.alter (kept <<< change <<< fromMaybe { mark: Nothing, seconds: 0 }) video
  where
  kept visit = if visit.mark == Nothing && visit.seconds == 0 then Nothing else Just visit

markOf :: Visits -> Lesson -> Maybe Mark
markOf visits lesson = Object.lookup (videoOf lesson) visits >>= _.mark >>= markNamed

markName :: Mark -> String
markName = case _ of
  Watched -> "watched"
  Skipped -> "skipped"
  Unhelpful -> "unhelpful"

markNamed :: String -> Maybe Mark
markNamed name = Array.find (\mark -> markName mark == name) [ Watched, Skipped, Unhelpful ]

resumeAt :: Visits -> Lesson -> Maybe Int
resumeAt visits lesson = do
  visit <- Object.lookup (videoOf lesson) visits
  if isNothing visit.mark && visit.seconds >= 15 && visit.seconds < lesson.minutes * 60 - 20 then Just visit.seconds else Nothing

videoOf :: Lesson -> String
videoOf lesson = fromMaybe "" (Array.last (split (Pattern "v=") lesson.url))

upcoming :: Visits -> Array Lesson -> Maybe Lesson
upcoming visits lessons = started <|> Array.find (isNothing <<< markOf visits) lessons
  where
  started = Array.find (isJust <<< resumeAt visits) lessons

seen :: Visits -> Array Lesson -> Int
seen visits = Array.length <<< Array.filter (isJust <<< markOf visits)

clock :: Int -> String
clock total =
  if total >= 3600 then show (total / 3600) <> ":" <> padded (total `mod` 3600 / 60) <> ":" <> padded (total `mod` 60)
  else show (total / 60) <> ":" <> padded (total `mod` 60)
  where
  padded n = (if n < 10 then "0" else "") <> show n

storageKey :: String
storageKey = "lainbit.lessons"
