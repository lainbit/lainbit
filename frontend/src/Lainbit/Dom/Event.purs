module Lainbit.Dom.Event
  ( Press
  , pressOf
  , isComposing
  , prevent
  , stop
  , target
  , current
  , hits
  , onWindow
  ) where

import Prelude

import Data.Maybe (Maybe, isJust, maybe)
import Effect (Effect)
import Lainbit.Browser (Thing, find, get, hear, page, run)
import Lainbit.Dom.Element (nearest)
import Web.DOM (Element)
import Web.DOM.Element (fromEventTarget)

type Press = { key :: String, code :: String, shift :: Boolean, alt :: Boolean, command :: Boolean }

pressOf :: Thing -> Effect Press
pressOf event = do
  key <- get "key" event
  code <- get "code" event
  shift <- get "shiftKey" event
  alt <- get "altKey" event
  control <- get "ctrlKey" event
  meta <- get "metaKey" event
  pure { key, code, shift, alt, command: control || meta }

isComposing :: Thing -> Effect Boolean
isComposing event = get "nativeEvent" event >>= get "isComposing"

prevent :: Thing -> Effect Unit
prevent = run "preventDefault" []

stop :: Thing -> Effect Unit
stop = run "stopPropagation" []

target :: Thing -> Effect (Maybe Element)
target event = (_ >>= fromEventTarget) <$> find "target" event

current :: Thing -> Effect Element
current = get "currentTarget"

hits :: String -> Thing -> Effect Boolean
hits selector event = target event >>= maybe (pure false) (map isJust <<< nearest selector)

onWindow :: String -> (Thing -> Effect Unit) -> Effect (Effect Unit)
onWindow name = hear name false page
