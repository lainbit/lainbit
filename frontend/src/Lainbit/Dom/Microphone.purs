module Lainbit.Dom.Microphone (Recording, isSupported, open, stop, finished) where

import Prelude

import Control.Promise (Promise, toAffE)
import Effect (Effect)
import Effect.Aff (Aff)
import Web.File.Blob (Blob)

foreign import data Recording :: Type

foreign import isSupported :: Effect Boolean

foreign import openImpl :: Effect (Promise Recording)

foreign import stop :: Recording -> Effect Unit

foreign import finishedImpl :: Recording -> Effect (Promise Blob)

open :: Aff Recording
open = toAffE openImpl

finished :: Recording -> Aff Blob
finished recording = toAffE (finishedImpl recording)
