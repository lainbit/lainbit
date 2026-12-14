module Lainbit.Copy.Bytes (fromNumbers, toNumbers, checksum) where

import Prelude

import Data.Array as Array
import Data.Foldable (foldM)
import Effect (Effect)
import Lainbit.Browser (Thing, call, get, make, page, thing)
import Lainbit.Copy.Crc as Crc

fromNumbers :: Array Int -> Effect Thing
fromNumbers numbers = make "Uint8Array" [ thing numbers ]

toNumbers :: Thing -> Effect (Array Int)
toNumbers content = get "Array" page >>= call "from" [ content ]

checksum :: Thing -> Effect Int
checksum content = do
  size <- get "length" content
  Crc.finish <$> foldM feed Crc.start (Array.range 0 (size / slice))
  where
  slice = 65536

  feed crc index = do
    part <- call "subarray" [ thing (index * slice), thing ((index + 1) * slice) ] content
    Crc.feed crc <$> toNumbers part
