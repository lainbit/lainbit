module Lainbit.Exam.Sisu
  ( Table
  , College
  , Offer
  , Choices
  , edition
  , loadTable
  , keyOf
  , weighted
  , shortOf
  , misses
  , folded
  , loadChoices
  , saveChoices
  , latestScores
  ) where

import Prelude

import Control.Alt ((<|>))
import Data.Argonaut.Core (stringify)
import Data.Argonaut.Decode (decodeJson, parseJson)
import Data.Argonaut.Encode (encodeJson)
import Data.Array as Array
import Data.Either (hush)
import Data.Foldable (sum)
import Data.Int (toNumber)
import Data.Maybe (Maybe(..), fromMaybe)
import Data.String as String
import Data.String.Regex as Regex
import Data.String.Regex.Flags as Flags
import Data.String.Regex.Unsafe (unsafeRegex)
import Effect (Effect)
import Effect.Aff (Aff)
import Effect.Unsafe (unsafePerformEffect)
import Foreign.Object as Object
import Lainbit.Browser (call, thing)
import Lainbit.Dom (store, stored)
import Lainbit.Exam (Plan, isMarked)
import Lainbit.Exam.Questions (fetchJson)

type College = { short :: String, name :: String, state :: String }

type Offer =
  { college :: Int
  , campus :: String
  , city :: String
  , course :: String
  , degree :: String
  , shift :: String
  , seats :: Int
  , weights :: Array Number
  , minimums :: Array Number
  , cutoff :: Number
  }

type Table = { edition :: String, source :: String, cutoffKind :: String, colleges :: Array College, offers :: Array Offer }

type Choices = { targets :: Array String, mine :: Maybe (Array Int) }

edition :: String
edition = "2026"

loadTable :: Aff Table
loadTable = fetchJson ("sisu/" <> edition <> ".json")

shortOf :: Table -> Offer -> College
shortOf table offer = fromMaybe { short: "", name: "", state: "" } (Array.index table.colleges offer.college)

keyOf :: Table -> Offer -> String
keyOf table offer = String.joinWith "|" [ (shortOf table offer).short, offer.campus, offer.course, offer.degree, offer.shift ]

weighted :: Array Number -> Array Int -> Number
weighted weights scores = if total == 0.0 then 0.0 else sum (Array.zipWith (\w s -> w * toNumber s) weights scores) / total
  where
  total = sum (Array.take (Array.length scores) weights)

misses :: Offer -> Array Int -> Array Int
misses offer scores = Array.catMaybes (Array.mapWithIndex below scores)
  where
  below index score = case Array.index offer.minimums index of
    Just least | least > 0.0 && toNumber score < least -> Just index
    _ -> Nothing

folded :: String -> String
folded text = String.toLower (Regex.replace marks "" decomposed)
  where
  decomposed = unsafePerformEffect (call "normalize" [ thing "NFD" ] (thing text))
  marks = unsafeRegex "[\\u0300-\\u036f]" Flags.global

latestScores :: Plan -> Array Int
latestScores plan = map latestIn [ "languages", "humanities", "sciences", "math" ] <> [ essay ]
  where
  enem = Array.reverse (Array.sortWith _.day (Array.filter (\mock -> mock.exam == "enem") plan.mocks))
  latestIn area = fromMaybe 0 (Array.findMap (\mock -> mock.scores >>= Object.lookup area) enem)
  fromMocks = Array.findMap _.essay enem
  marked = map (\one -> sum one.marks) (Array.last (Array.sortWith (fromMaybe "" <<< _.finished) (Array.filter isMarked plan.essays)))
  essay = fromMaybe 0 (fromMocks <|> marked)

loadChoices :: Effect Choices
loadChoices = do
  saved <- stored storageKey
  pure (fromMaybe { targets: [], mine: Nothing } (saved >>= \text -> hush (parseJson text >>= decodeJson)))

saveChoices :: Choices -> Effect Unit
saveChoices choices = store storageKey (stringify (encodeJson choices))

storageKey :: String
storageKey = "lainbit.sisu"
