module Lainbit.Exam.Store (load, revise, freshId, onReturn, onNumber) where

import Prelude

import Data.Argonaut.Core (stringify)
import Data.Argonaut.Decode (decodeJson, parseJson)
import Data.Argonaut.Encode (encodeJson)
import Data.Either (hush)
import Data.Maybe (fromMaybe)
import Effect (Effect)
import Lainbit.Dom (store, stored)
import Lainbit.Exam (Plan, blank)
import React.Basic.Events (EventHandler)

foreign import freshId :: Effect String
foreign import onReturn :: Effect Unit -> Effect (Effect Unit)
foreign import onNumber :: (Int -> Effect Unit) -> EventHandler

load :: Effect Plan
load = do
  saved <- stored storageKey
  pure (fromMaybe blank (saved >>= \text -> hush (parseJson text >>= decodeJson)))

revise :: (Plan -> Plan) -> Effect Plan
revise change = do
  before <- load
  let after = change before
  when (after /= before) (store storageKey (stringify (encodeJson after)))
  pure after

storageKey :: String
storageKey = "lainbit.exam"
