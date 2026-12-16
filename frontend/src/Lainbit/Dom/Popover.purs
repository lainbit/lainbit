module Lainbit.Dom.Popover (raise, lower) where

import Prelude

import Data.Maybe (Maybe, isJust)
import Effect (Effect)
import Lainbit.Browser (Thing, call, find, run, set, thing)
import Web.DOM (Element)

canRise :: Element -> Effect Boolean
canRise panel = isJust <$> (find "showPopover" (thing panel) :: Effect (Maybe Thing))

isRaised :: Element -> Effect Boolean
isRaised panel = call "matches" [ thing ":popover-open" ] (thing panel)

raise :: Element -> Effect Unit
raise panel = do
  rises <- canRise panel
  when rises do
    set "popover" "manual" (thing panel)
    isUp <- isRaised panel
    unless isUp (run "showPopover" [] (thing panel))

lower :: Element -> Effect Unit
lower panel = do
  rises <- canRise panel
  isUp <- if rises then isRaised panel else pure false
  when isUp (run "hidePopover" [] (thing panel))
