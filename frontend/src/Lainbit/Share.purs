module Lainbit.Share (Shared, pack, unpack, linkTo) where

import Prelude

import Data.Argonaut.Core (stringify)
import Data.Argonaut.Decode (decodeJson, parseJson, printJsonDecodeError)
import Data.Argonaut.Encode (encodeJson)
import Data.Either (either)
import Data.Maybe (maybe)
import Effect (Effect)
import Effect.Aff (Aff, error, throwError)
import Effect.Class (liftEffect)
import Lainbit.Dom.Bytes as Bytes
import Lainbit.Route (Route(..), addressOf)
import Lainbit.Types (Block)

type Shared = { name :: String, blocks :: Array Block }

pack :: Shared -> Aff String
pack shared = do
  bytes <- liftEffect (Bytes.encode (stringify (encodeJson shared)) >>= \encoded -> Bytes.toBlob "" [ encoded ])
  packed <- Bytes.deflate bytes >>= maybe (throwError (error "Compression is missing")) pure
  liftEffect (Bytes.toBase64Url packed)

unpack :: String -> Aff Shared
unpack code = do
  bytes <- liftEffect (Bytes.fromBase64Url code >>= \decoded -> Bytes.toBlob "" [ decoded ])
  unpacked <- Bytes.inflate bytes >>= maybe (throwError (error "Compression is missing")) pure
  text <- liftEffect (Bytes.decode unpacked)
  either (throwError <<< error <<< printJsonDecodeError) pure (parseJson text >>= decodeJson)

linkTo :: String -> Effect String
linkTo = addressOf <<< Shared
