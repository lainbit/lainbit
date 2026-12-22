module Lainbit.Together.Wire (Wire, Handlers, isSupported, create, offer, answer, accept, prints, send, feed, close) where

import Prelude

import Control.Promise (Promise, toAffE)
import Data.Maybe (Maybe)
import Data.Nullable (Nullable, toMaybe)
import Effect (Effect)
import Effect.Aff (Aff)
import Lainbit.Together.Media (Incoming, Outgoing)
import Lainbit.Together.Pass (Prints)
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

foreign import printsImpl :: Wire -> Effect (Nullable Prints)

foreign import send :: String -> Wire -> Effect Unit

foreign import feed :: Outgoing -> Wire -> Effect Unit

foreign import close :: Wire -> Effect Unit

offer :: Wire -> Aff String
offer = toAffE <<< offerImpl

answer :: String -> Wire -> Aff String
answer sdp = toAffE <<< answerImpl sdp

accept :: String -> Wire -> Aff Unit
accept sdp = toAffE <<< acceptImpl sdp

prints :: Wire -> Effect (Maybe Prints)
prints = map toMaybe <<< printsImpl
