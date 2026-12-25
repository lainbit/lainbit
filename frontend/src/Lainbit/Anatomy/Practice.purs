module Lainbit.Anatomy.Practice (Book, Entry, Miss, round, load, today, zoneKey, partKey, record, grade, restore, due, pick, isCard, cards) where

import Prelude

import Data.Array as Array
import Data.Foldable (foldl, sum)
import Data.Maybe (Maybe(..), fromMaybe, maybe)
import Data.String (Pattern(..), split, stripPrefix)
import Effect (Effect)
import Effect.Random (randomInt)
import Foreign.Object (Object)
import Foreign.Object as Object
import Lainbit.Anatomy.Organs (organ)
import Lainbit.Anatomy.Regions (region)
import Lainbit.Exam.Days (fromIso)
import Lainbit.Memory as Memory
import Lainbit.Route as Route
import Lainbit.Storage as Storage
import Lainbit.Types (Card, Grade(..), Memory)

type Miss = { key :: String, label :: String }

type Entry = { key :: String, label :: String, memory :: Memory, last :: Int, due :: Int }

type Book = Object Entry

round :: Int
round = 10

stored :: Storage.Key Book
stored = Storage.key "lainbit.anatomy"

load :: Effect Book
load = fromMaybe Object.empty <$> Storage.read stored

today :: Effect Int
today = fromMaybe 0 <<< fromIso <$> Route.todayIso

zoneKey :: String -> String
zoneKey id = "zone:" <> id

partKey :: String -> String -> String
partKey kind name = "part:" <> kind <> ":" <> name

review :: Grade -> Int -> Miss -> Maybe Entry -> Entry
review mark day { key, label } before =
  let
    outcome = Memory.review mark (maybe 0 (\entry -> day - entry.last) before) (map _.memory before)
  in
    { key, label, memory: outcome.memory, last: day, due: day + outcome.days }

save :: Entry -> Book -> Effect Book
save entry book = do
  let next = Object.insert entry.key entry book
  Storage.write stored next
  pure next

record :: Miss -> Boolean -> Effect Book
record miss right = do
  book <- load
  day <- today
  let before = Object.lookup miss.key book
  if right && maybe true (const false) before then pure book
  else save (review (if right then Good else Again) day miss before) book

keyOf :: Card -> Maybe String
keyOf card = stripPrefix (Pattern "anatomy/") card.cardId

isCard :: Card -> Boolean
isCard card = maybe false (const true) (keyOf card)

grade :: Grade -> Card -> Effect Unit
grade mark card = do
  book <- load
  day <- today
  case keyOf card >>= \key -> Object.lookup key book of
    Just entry -> void (save (review mark day { key: entry.key, label: entry.label } (Just entry)) book)
    Nothing -> pure unit

restore :: Card -> Effect Unit
restore card = do
  book <- load
  day <- today
  case keyOf card >>= \key -> Object.lookup key book, card.memory of
    Just entry, Just memory -> void (save (entry { memory = memory, last = day - fromMaybe 0 card.elapsed, due = day }) book)
    _, _ -> pure unit

due :: Int -> Book -> Array Entry
due day book = Array.filter (\entry -> entry.due <= day) (Object.values book)

pick :: Int -> Book -> Array String -> Effect (Maybe Int)
pick day book keys = do
  let
    weight key = case Object.lookup key book of
      Just entry -> if entry.due <= day then 6 else 2
      Nothing -> 1
    weights = map weight keys
  if Array.null keys then pure Nothing
  else do
    at <- randomInt 0 (sum weights - 1)
    pure (foldl step { left: at, index: 0, found: Nothing } weights).found
  where
  step state weight = case state.found of
    Just _ -> state
    Nothing
      | state.left < weight -> state { found = Just state.index }
      | otherwise -> state { left = state.left - weight, index = state.index + 1 }

cards :: Int -> Book -> Array Card
cards day book = map card (due day book)
  where
  card entry =
    { cardId: "anatomy/" <> entry.key
    , page: "Corpo humano"
    , front: front entry
    , back: [ { indent: 0, text: back entry } ]
    , options: Nothing
    , memory: Just entry.memory
    , elapsed: Just (day - entry.last)
    , topic: Nothing
    }

  front entry = case stripPrefix (Pattern "zone:") entry.key of
    Just _ -> "Onde fica a região **" <> entry.label <> "**? Aponte no seu próprio corpo."
    Nothing -> "Onde fica e para que serve **" <> entry.label <> "**?"

  back entry = case stripPrefix (Pattern "zone:") entry.key of
    Just zone -> maybe "" (\found -> found.where_) (region zone)
    Nothing -> maybe "Confira a posição no Corpo humano." _.does (stripPrefix (Pattern "part:") entry.key >>= (split (Pattern ":") >>> Array.head) >>= organ)
