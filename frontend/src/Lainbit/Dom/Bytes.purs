module Lainbit.Dom.Bytes
  ( Bytes
  , fromNumbers
  , toNumbers
  , size
  , part
  , encode
  , decode
  , toBlob
  , ofBlob
  , textOf
  , deflate
  , inflate
  , toBase64Url
  , fromBase64Url
  ) where

import Prelude

import Control.Promise (Promise, toAffE)
import Data.ArrayBuffer.Typed as Typed
import Data.ArrayBuffer.Types (Uint8Array)
import Data.Maybe (Maybe)
import Data.Nullable (Nullable, toMaybe)
import Data.String (Pattern(..), Replacement(..), replaceAll)
import Data.String as String
import Data.String.Regex (replace)
import Data.String.Regex.Flags (global)
import Data.String.Regex.Unsafe (unsafeRegex)
import Data.UInt (fromInt, toInt)
import Effect (Effect)
import Effect.Aff (Aff)
import Web.Encoding.TextDecoder as Decoder
import Web.Encoding.TextEncoder as Encoder
import Web.Encoding.UtfLabel (utf8)
import Web.File.Blob (Blob)

type Bytes = Uint8Array

foreign import blobImpl :: String -> Array Bytes -> Effect Blob

foreign import bytesImpl :: Blob -> Effect (Promise Bytes)

foreign import textImpl :: Blob -> Effect (Promise String)

foreign import throughImpl :: String -> Blob -> Effect (Promise (Nullable Bytes))

foreign import toBase64 :: Bytes -> String

foreign import fromBase64 :: String -> Bytes

fromNumbers :: Array Int -> Effect Bytes
fromNumbers = Typed.fromArray <<< map fromInt

toNumbers :: Bytes -> Effect (Array Int)
toNumbers bytes = map toInt <$> Typed.toArray bytes

size :: Bytes -> Effect Int
size = pure <<< Typed.length

part :: Int -> Int -> Bytes -> Effect Bytes
part from to = pure <<< Typed.subArray from to

encode :: String -> Effect Bytes
encode text = Encoder.encode text <$> Encoder.new

decode :: Bytes -> Effect String
decode bytes = Decoder.new utf8 >>= Decoder.decode bytes

toBlob :: String -> Array Bytes -> Effect Blob
toBlob = blobImpl

ofBlob :: Blob -> Aff Bytes
ofBlob = toAffE <<< bytesImpl

textOf :: Blob -> Aff String
textOf = toAffE <<< textImpl

deflate :: Blob -> Aff (Maybe Bytes)
deflate blob = toMaybe <$> toAffE (throughImpl "CompressionStream" blob)

inflate :: Blob -> Aff (Maybe Bytes)
inflate blob = toMaybe <$> toAffE (throughImpl "DecompressionStream" blob)

toBase64Url :: Bytes -> Effect String
toBase64Url bytes = pure (replace padding "" (swap "+" "-" (swap "/" "_" (toBase64 bytes))))
  where
  padding = unsafeRegex "=+$" global

fromBase64Url :: String -> Effect Bytes
fromBase64Url code = pure (fromBase64 (swap "-" "+" (swap "_" "/" code) <> String.take missing "==="))
  where
  missing = (4 - String.length code `mod` 4) `mod` 4

swap :: String -> String -> String -> String
swap from to = replaceAll (Pattern from) (Replacement to)
