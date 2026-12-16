module Lainbit.Global (random, now, stamp, encodeComponent, decodeComponent, copyText, keepStorage) where

import Prelude

import Data.Foldable (for_)
import Data.DateTime.Instant (fromDateTime, unInstant)
import Data.Int as Int
import Data.Maybe (fromMaybe, maybe)
import Data.Newtype (unwrap)
import Data.String as String
import Data.Traversable (sequence)
import Data.Array as Array
import Effect (Effect)
import Effect.Now (nowDateTime)
import Effect.Random as Random
import JSURI (decodeURIComponent, encodeURIComponent)
import Web.Clipboard as Clipboard
import Web.HTML (window)
import Web.HTML.Window as Window

random :: Effect Number
random = Random.random

stamp :: Int -> Effect String
stamp size = do
  moment <- nowDateTime <#> \at -> unwrap (unInstant (fromDateTime at))
  noise <- sequence (Array.replicate size (Random.randomInt 0 35))
  pure (base36 (Int.floor moment) <> String.joinWith "" (map base36 noise))
  where
  base36 number = maybe "" (\radix -> Int.toStringAs radix number) (Int.radix 36)

foreign import now :: Effect Number

encodeComponent :: String -> String
encodeComponent text = fromMaybe text (encodeURIComponent text)

decodeComponent :: String -> String
decodeComponent text = fromMaybe text (decodeURIComponent text)

copyText :: String -> Effect Unit
copyText text = do
  found <- window >>= Window.navigator >>= Clipboard.clipboard
  for_ found (void <<< Clipboard.writeText text)

foreign import keepStorage :: Effect Unit
