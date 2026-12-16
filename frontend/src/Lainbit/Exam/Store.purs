module Lainbit.Exam.Store (load, revise, freshId, onReturn, onNumber) where

import Prelude

import Data.Argonaut.Core (fromObject, stringify, toObject)
import Data.Argonaut.Decode (decodeJson, parseJson)
import Data.Argonaut.Encode (encodeJson)
import Data.Either (hush)
import Data.Int as Int
import Data.Maybe (fromMaybe)
import Data.String (drop, take)
import Data.String.Regex (Regex)
import Data.String.Regex as Regex
import Data.String.Regex.Flags as Flags
import Data.String.Regex.Unsafe (unsafeRegex)
import Effect (Effect)
import Effect.Uncurried (mkEffectFn1)
import Foreign.Object as Object
import Lainbit.Browser (Thing, call, get, hear, page, thing)
import Lainbit.Dom (store, stored)
import Lainbit.Exam (Plan, blank)
import React.Basic.Events (EventHandler)

freshId :: Effect String
freshId = do
  moment <- get "Date" page >>= call "now" []
  luck <- get "Math" page >>= call "random" []
  append <$> base36 moment <*> (take 3 <<< drop 2 <$> base36 luck)
  where
  base36 :: Thing -> Effect String
  base36 = call "toString" [ thing 36 ]

onReturn :: Effect Unit -> Effect (Effect Unit)
onReturn effect = do
  document <- get "document" page
  let
    check _ = do
      isHidden <- get "hidden" document
      unless isHidden effect
  shown <- hear "visibilitychange" false document check
  focused <- hear "focus" false page check
  changed <- hear "storage" false page check
  pure (shown *> focused *> changed)

onNumber :: (Int -> Effect Unit) -> EventHandler
onNumber effect = mkEffectFn1 \event -> do
  typed <- get "target" (thing event) >>= get "value"
  effect (fromMaybe 0 (Int.fromString (take 4 (Regex.replace notDigits "" typed))))

notDigits :: Regex
notDigits = unsafeRegex "\\D" Flags.global

load :: Effect Plan
load = do
  saved <- stored storageKey
  pure (fromMaybe blank (saved >>= \text -> hush (parseJson text) >>= filled >>= hush <<< decodeJson))
  where
  filled json = do
    own <- toObject json
    defaults <- toObject (encodeJson blank)
    pure (fromObject (Object.union own defaults))

revise :: (Plan -> Plan) -> Effect Plan
revise change = do
  before <- load
  let after = change before
  when (after /= before) (store storageKey (stringify (encodeJson after)))
  pure after

storageKey :: String
storageKey = "lainbit.exam"
