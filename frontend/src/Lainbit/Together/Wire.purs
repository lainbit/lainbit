module Lainbit.Together.Wire (Wire, Handlers, isSupported, create, offer, answer, accept, send, feed, close) where

import Prelude

import Control.Promise (Promise, toAffE)
import Effect (Effect)
import Effect.Aff (Aff)
import Lainbit.Together.Media (Incoming, Outgoing)
import Lainbit.Together.Relay (Relay)

foreign import data Wire :: Type

type Handlers =
  { onOpen :: Effect Unit
  , onText :: String -> Effect Unit
  , onMedia :: Incoming -> Effect Unit
  , onClose :: Effect Unit
  }

foreign import isSupported :: Boolean

foreign import create :: Array String -> Array Relay -> Handlers -> Effect Wire

foreign import offerImpl :: Wire -> Effect (Promise String)

foreign import answerImpl :: String -> Wire -> Effect (Promise String)

foreign import acceptImpl :: String -> Wire -> Effect (Promise Unit)

foreign import send :: String -> Wire -> Effect Unit

foreign import feed :: Outgoing -> Wire -> Effect Unit

foreign import close :: Wire -> Effect Unit

offer :: Wire -> Aff String
offer = toAffE <<< offerImpl

answer :: String -> Wire -> Aff String
answer sdp = toAffE <<< answerImpl sdp

accept :: String -> Wire -> Aff Unit
accept sdp = toAffE <<< acceptImpl sdp
