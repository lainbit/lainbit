module Lainbit.Together.Rooms (Friend, Saved, forget, keep, load, revisit) where

import Prelude

import Data.Array as Array
import Data.Maybe (Maybe, fromMaybe, isNothing, maybe)
import Effect (Effect)
import Lainbit.Storage (Key)
import Lainbit.Storage as Storage
import Lainbit.Together.Room (Room, Title)
import Lainbit.Together.Room as Room

type Friend = { name :: String, tone :: String }

type Saved = { code :: String, title :: Maybe Title, friends :: Array Friend }

load :: Effect (Array Saved)
load = fromMaybe [] <$> Storage.read roomsKey

revisit :: String -> Effect (Maybe Saved)
revisit code = do
  all <- load
  let found = Array.find (\saved -> saved.code == code) all
  maybe (pure unit) (\saved -> save all (toFront saved all)) found
  pure found

keep :: String -> Room -> Effect Unit
keep code room = do
  all <- load
  let
    before = maybe [] _.friends (Array.find (\one -> one.code == code) all)
    here = map (\{ card } -> { name: card.name, tone: card.tone }) (Room.present room)
    saved = { code, title: room.title, friends: Array.take 5 (Array.nubByEq (\a b -> a.name == b.name) (here <> before)) }
  unless (isNothing saved.title && Array.null saved.friends) (save all (toFront saved all))

forget :: String -> Effect Unit
forget code = load >>= \all -> save all (without code all)

toFront :: Saved -> Array Saved -> Array Saved
toFront saved = Array.take 6 <<< Array.cons saved <<< without saved.code

without :: String -> Array Saved -> Array Saved
without code = Array.filter (\saved -> saved.code /= code)

save :: Array Saved -> Array Saved -> Effect Unit
save before after = when (before /= after) (Storage.write roomsKey after)

roomsKey :: Key (Array Saved)
roomsKey = Storage.key "lainbit.together.rooms"
