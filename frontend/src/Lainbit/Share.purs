module Lainbit.Share (Shared, pack, unpack, linkTo) where

import Prelude

import Control.Promise (Promise, toAffE)
import Data.Argonaut.Core (stringify)
import Data.Argonaut.Decode (decodeJson, parseJson, printJsonDecodeError)
import Data.Argonaut.Encode (encodeJson)
import Data.Array as Array
import Data.Char (toCharCode)
import Data.Either (either)
import Data.Foldable (fold)
import Data.Nullable (null)
import Data.String (Pattern(..), Replacement(..), replaceAll)
import Data.String as String
import Data.String.CodeUnits (toCharArray)
import Data.String.Regex (replace)
import Data.String.Regex.Flags (noFlags)
import Data.String.Regex.Unsafe (unsafeRegex)
import Data.Traversable (traverse)
import Effect (Effect)
import Effect.Aff (Aff, error, throwError)
import Effect.Class (liftEffect)
import Lainbit.Browser (Thing, call, get, make, page, thing)
import Lainbit.Types (Block)

type Shared = { name :: String, blocks :: Array Block }

pack :: Shared -> Aff String
pack shared = do
  bytes <- liftEffect (make "TextEncoder" [] >>= call "encode" [ thing (stringify (encodeJson shared)) ])
  packed <- through bytes "CompressionStream"
  liftEffect (toBase64Url packed)

unpack :: String -> Aff Shared
unpack code = do
  bytes <- liftEffect (fromBase64Url code)
  unpacked <- through bytes "DecompressionStream"
  text <- liftEffect (make "TextDecoder" [] >>= call "decode" [ unpacked ])
  either (throwError <<< error <<< printJsonDecodeError) pure (parseJson text >>= decodeJson)

through :: Thing -> String -> Aff Thing
through bytes kind = do
  buffer <- toAffE do
    stream <- make kind [ thing "deflate-raw" ]
    readable <- make "Blob" [ thing [ bytes ] ] >>= call "stream" [] >>= call "pipeThrough" [ stream ]
    make "Response" [ readable ] >>= call "arrayBuffer" [] :: Effect (Promise Thing)
  liftEffect (make "Uint8Array" [ buffer ])

toBase64Url :: Thing -> Effect String
toBase64Url bytes = do
  size :: Int <- get "length" bytes
  fromCharCode :: Thing <- get "String" page >>= get "fromCharCode"
  let chunk start = call "subarray" [ thing start, thing (start + 0x8000) ] bytes >>= \part -> call "apply" [ thing null, part ] fromCharCode
  text <- fold <$> traverse chunk (Array.range 0 ((size - 1) / 0x8000) <#> (_ * 0x8000))
  encoded <- call "btoa" [ thing (text :: String) ] page
  pure (replace padding "" (replaceAll (Pattern "/") (Replacement "_") (replaceAll (Pattern "+") (Replacement "-") encoded)))
  where
  padding = unsafeRegex "=+$" noFlags

fromBase64Url :: String -> Effect Thing
fromBase64Url code = do
  let padded = replaceAll (Pattern "_") (Replacement "/") (replaceAll (Pattern "-") (Replacement "+") code) <> String.take ((4 - String.length code `mod` 4) `mod` 4) "==="
  binary :: String <- call "atob" [ thing padded ] page
  make "Uint8Array" [ thing (map toCharCode (toCharArray binary)) ]

linkTo :: String -> Effect String
linkTo code = do
  location <- get "location" page
  origin <- get "origin" location
  path <- get "pathname" location
  pure (origin <> path <> "#/compartilhada/" <> code)
