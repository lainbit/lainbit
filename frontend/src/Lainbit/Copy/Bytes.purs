module Lainbit.Copy.Bytes (checksum) where

import Prelude

import Data.Array as Array
import Data.Foldable (foldM)
import Effect (Effect)
import Lainbit.Copy.Crc as Crc
import Lainbit.Dom.Bytes (Bytes, part, size, toNumbers)

checksum :: Bytes -> Effect Int
checksum content = do
  length <- size content
  Crc.finish <$> foldM feed Crc.start (Array.range 0 (length / slice))
  where
  slice = 65536

  feed crc index = do
    piece <- part (index * slice) ((index + 1) * slice) content
    Crc.feed crc <$> toNumbers piece
