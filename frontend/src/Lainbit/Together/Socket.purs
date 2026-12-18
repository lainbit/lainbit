module Lainbit.Together.Socket (Socket, Handlers, open, send, close) where

import Prelude

import Effect (Effect)

foreign import data Socket :: Type

type Handlers =
  { onOpen :: Effect Unit
  , onText :: String -> Effect Unit
  , onClose :: Effect Unit
  }

foreign import open :: String -> Handlers -> Effect Socket

foreign import send :: String -> Socket -> Effect Unit

foreign import close :: Socket -> Effect Unit
