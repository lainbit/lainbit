module Lainbit.Exam.Store (load, revise, freshId, onReturn, onNumber) where

import Prelude

import Data.Argonaut.Core (Json, fromObject, toObject)
import Data.Argonaut.Decode (decodeJson)
import Data.Argonaut.Encode (encodeJson)
import Data.Either (hush)
import Data.Foldable (for_)
import Data.Int as Int
import Data.Maybe (Maybe(..), fromMaybe, maybe)
import Data.String (take)
import Data.String.Regex (Regex)
import Data.String.Regex as Regex
import Data.String.Regex.Flags as Flags
import Data.String.Regex.Unsafe (unsafeRegex)
import Effect (Effect)
import Foreign.Object as Object
import Lainbit.Dom.Element (isHidden)
import Lainbit.Dom.Event (handling, onTarget, onWindow, target)
import Lainbit.Dom.Field (fieldOf)
import Lainbit.Global (stamp)
import Lainbit.Storage (Key)
import Lainbit.Storage as Storage
import Lainbit.Exam (Plan, blank)
import React.Basic.Events (EventHandler)
import Web.HTML (window)
import Web.HTML.HTMLDocument as HTMLDocument
import Web.HTML.Window as Window

freshId :: Effect String
freshId = stamp 3

onReturn :: Effect Unit -> Effect (Effect Unit)
onReturn effect = do
  document <- HTMLDocument.toEventTarget <$> (window >>= Window.document)
  let
    check _ = do
      away <- isHidden
      unless away effect
  shown <- onTarget "visibilitychange" document check
  focused <- onWindow "focus" check
  changed <- onWindow "storage" check
  pure (shown *> focused *> changed)

onNumber :: (Int -> Effect Unit) -> EventHandler
onNumber effect = handling \event -> do
  area <- target event
  found <- maybe (pure Nothing) fieldOf area
  for_ found \{ value } -> effect (fromMaybe 0 (Int.fromString (take 4 (Regex.replace notDigits "" value))))

notDigits :: Regex
notDigits = unsafeRegex "\\D" Flags.global

load :: Effect Plan
load = do
  saved <- Storage.read storageKey
  pure (fromMaybe blank (saved >>= filled >>= hush <<< decodeJson))
  where
  filled json = do
    own <- toObject json
    defaults <- toObject (encodeJson blank)
    pure (fromObject (Object.union own defaults))

revise :: (Plan -> Plan) -> Effect Plan
revise change = do
  before <- load
  let after = change before
  when (after /= before) (Storage.write storageKey (encodeJson after))
  pure after

storageKey :: Key Json
storageKey = Storage.key "lainbit.exam"
