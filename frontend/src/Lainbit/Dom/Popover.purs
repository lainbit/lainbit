module Lainbit.Dom.Popover (raise, lower) where

import Prelude

import Effect (Effect)
import Web.DOM (Element)

foreign import raise :: Element -> Effect Unit

foreign import lower :: Element -> Effect Unit
