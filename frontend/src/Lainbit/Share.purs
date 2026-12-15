module Lainbit.Share (Shared, pack, unpack, linkTo) where

import Prelude

import Control.Promise (Promise, toAffE)
import Data.Argonaut.Core (stringify)
import Data.Argonaut.Decode (decodeJson, parseJson, printJsonDecodeError)
import Data.Argonaut.Encode (encodeJson)
import Data.Either (either)
import Effect (Effect)
import Effect.Aff (Aff, error, throwError)
import Lainbit.Browser (get, page)
import Lainbit.Types (Block)

type Shared = { name :: String, blocks :: Array Block }

foreign import packImpl :: String -> Effect (Promise String)

foreign import unpackImpl :: String -> Effect (Promise String)

pack :: Shared -> Aff String
pack shared = toAffE (packImpl (stringify (encodeJson shared)))

unpack :: String -> Aff Shared
unpack code = do
  text <- toAffE (unpackImpl code)
  either (throwError <<< error <<< printJsonDecodeError) pure (parseJson text >>= decodeJson)

linkTo :: String -> Effect String
linkTo code = do
  location <- get "location" page
  origin <- get "origin" location
  path <- get "pathname" location
  pure (origin <> path <> "#/compartilhada/" <> code)
