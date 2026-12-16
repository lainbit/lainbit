module Lainbit.Dom.Transition (Transition, isSupported, start, skip, ready, finished) where

import Prelude

import Control.Promise (Promise, fromAff, toAffE)
import Effect (Effect)
import Effect.Aff (Aff)

foreign import data Transition :: Type

foreign import isSupported :: Effect Boolean

foreign import startImpl :: Effect (Promise Unit) -> Effect Transition

foreign import skip :: Transition -> Effect Unit

foreign import readyImpl :: Transition -> Effect (Promise Unit)

foreign import finishedImpl :: Transition -> Effect (Promise Unit)

start :: Aff Unit -> Effect Transition
start update = startImpl (fromAff update)

ready :: Transition -> Aff Unit
ready = toAffE <<< readyImpl

finished :: Transition -> Aff Unit
finished = toAffE <<< finishedImpl
