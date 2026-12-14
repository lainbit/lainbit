module Lainbit.Copy.Crc (Crc, start, feed, finish) where

import Prelude

import Data.Array as Array
import Data.Foldable (foldl)
import Data.Int.Bits (complement, xor, zshr, (.&.))
import Partial.Unsafe (unsafePartial)

newtype Crc = Crc Int

start :: Crc
start = Crc (-1)

feed :: Crc -> Array Int -> Crc
feed (Crc before) = Crc <<< foldl step before

finish :: Crc -> Int
finish (Crc crc) = complement crc

step :: Int -> Int -> Int
step crc byte = unsafePartial (Array.unsafeIndex table ((crc `xor` byte) .&. 255)) `xor` (crc `zshr` 8)

table :: Array Int
table = map (shifted 8) (Array.range 0 255)

shifted :: Int -> Int -> Int
shifted times value
  | times == 0 = value
  | value .&. 1 == 1 = shifted (times - 1) (polynomial `xor` (value `zshr` 1))
  | otherwise = shifted (times - 1) (value `zshr` 1)

polynomial :: Int
polynomial = -306674912
