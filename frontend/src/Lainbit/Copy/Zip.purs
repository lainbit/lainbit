module Lainbit.Copy.Zip
  ( Stamp
  , Entry
  , Packed
  , Directory
  , Method(..)
  , header
  , closing
  , isZip
  , tailSize
  , headerSize
  , directoryIn
  , entriesIn
  , contentStart
  ) where

import Prelude

import Control.Alternative (guard)
import Data.Array as Array
import Data.Char (fromCharCode, toCharCode)
import Data.Int.Bits (shl, zshr, (.&.), (.|.))
import Data.Maybe (Maybe(..), fromMaybe)
import Data.String.CodeUnits (fromCharArray, toCharArray)
import Data.Traversable (mapAccumL, traverse)

type Stamp = { year :: Int, month :: Int, day :: Int, hour :: Int, minute :: Int, second :: Int }

type Entry = { path :: String, size :: Int, crc :: Int }

data Method = Stored | Deflated | Unknown

derive instance Eq Method

type Packed =
  { path :: String
  , at :: Int
  , packed :: Int
  , size :: Int
  , crc :: Int
  , method :: Method
  , isLocked :: Boolean
  }

type Directory = { count :: Int, size :: Int, at :: Int }

header :: Stamp -> Entry -> Array Int
header stamp entry = headerMark <> facts stamp entry <> utf8 entry.path

closing :: Stamp -> Array Entry -> Array Int
closing stamp entries = Array.concat placed.value <> ending
  where
  ending = Array.concat [ endMark, [ 0, 0, 0, 0 ], count, count, four size, four placed.accum, [ 0, 0 ] ]
  placed = mapAccumL listed 0 entries
  count = two (Array.length entries)
  size = Array.foldl (\total record -> total + Array.length record) 0 placed.value

  listed at entry =
    { accum: at + Array.length (header stamp entry) + entry.size
    , value: Array.concat
        [ entryMark
        , [ 20, madeOnUnix ]
        , facts stamp entry
        , Array.replicate 6 0
        , four plainFile
        , four at
        , utf8 entry.path
        ]
    }

headerMark :: Array Int
headerMark = [ 80, 75, 3, 4 ]

entryMark :: Array Int
entryMark = [ 80, 75, 1, 2 ]

endMark :: Array Int
endMark = [ 80, 75, 5, 6 ]

madeOnUnix :: Int
madeOnUnix = 3

plainFile :: Int
plainFile = -2119958528

facts :: Stamp -> Entry -> Array Int
facts stamp { path, size, crc } = Array.concat
  [ [ 20, 0, 0, 8, 0, 0 ]
  , two time
  , two date
  , four crc
  , four size
  , four size
  , two (Array.length (utf8 path))
  , [ 0, 0 ]
  ]
  where
  time = (stamp.hour `shl` 11) .|. (stamp.minute `shl` 5) .|. (stamp.second / 2)
  date = ((stamp.year - 1980) `shl` 9) .|. (stamp.month `shl` 5) .|. stamp.day

two :: Int -> Array Int
two number = [ number .&. 255, (number `zshr` 8) .&. 255 ]

four :: Int -> Array Int
four number = two (number .&. 65535) <> two (number `zshr` 16)

utf8 :: String -> Array Int
utf8 text = bytes
  where
  units = map toCharCode (toCharArray text)
  bytes = Array.concat (Array.mapWithIndex encoded units)
  unitAt index = fromMaybe 0 (Array.index units index)

  encoded index unit
    | unit < 128 = [ unit ]
    | unit < 2048 = [ 192 .|. (unit `zshr` 6), rest unit ]
    | isHigh unit && isLow (unitAt (index + 1)) =
        let
          point = 65536 + ((unit - 55296) `shl` 10) + (unitAt (index + 1) - 56320)
        in
          [ 240 .|. (point `zshr` 18), rest (point `zshr` 12), rest (point `zshr` 6), rest point ]
    | isLow unit && isHigh (unitAt (index - 1)) = []
    | isHigh unit || isLow unit = [ 239, 191, 189 ]
    | otherwise = [ 224 .|. (unit `zshr` 12), rest (unit `zshr` 6), rest unit ]

  rest bits = 128 .|. (bits .&. 63)
  isHigh unit = unit >= 55296 && unit < 56320
  isLow unit = unit >= 56320 && unit < 57344

isZip :: Array Int -> Boolean
isZip bytes = Array.take 2 bytes == [ 80, 75 ]

tailSize :: Int
tailSize = 65557

headerSize :: Int
headerSize = 30

directoryIn :: Array Int -> Maybe Directory
directoryIn bytes = search (Array.length bytes - 22)
  where
  search at
    | at < 0 = Nothing
    | otherwise = case endAt at of
        Nothing -> search (at - 1)
        found -> found

  endAt at = do
    guard (byte at bytes == Just 80 && signed endMark at bytes)
    comment <- twoAt (at + 20) bytes
    guard (at + 22 + comment <= Array.length bytes)
    count <- twoAt (at + 10) bytes
    size <- fourAt (at + 12) bytes
    start <- fourAt (at + 16) bytes
    guard (size >= 0 && start >= 0)
    pure { count, size, at: start }

entriesIn :: Directory -> Array Int -> Maybe (Array Packed)
entriesIn { count } bytes = gather 0 count []
  where
  gather at left found
    | left == 0 = Just found
    | otherwise = case entryAt at of
        Nothing -> Nothing
        Just { entry, next } -> gather next (left - 1) (Array.snoc found entry)

  entryAt at = do
    guard (signed entryMark at bytes)
    flags <- twoAt (at + 8) bytes
    method <- twoAt (at + 10) bytes
    crc <- fourAt (at + 16) bytes
    packed <- fourAt (at + 20) bytes
    size <- fourAt (at + 24) bytes
    nameSize <- twoAt (at + 28) bytes
    extraSize <- twoAt (at + 30) bytes
    commentSize <- twoAt (at + 32) bytes
    start <- fourAt (at + 42) bytes
    letters <- traverse fromCharCode (Array.slice (at + 46) (at + 46 + nameSize) bytes)
    guard (packed >= 0 && size >= 0 && start >= 0)
    pure
      { next: at + 46 + nameSize + extraSize + commentSize
      , entry:
          { path: fromCharArray letters
          , at: start
          , packed
          , size
          , crc
          , method: methodOf method
          , isLocked: flags .&. 1 == 1
          }
      }

  methodOf = case _ of
    0 -> Stored
    8 -> Deflated
    _ -> Unknown

contentStart :: Packed -> Array Int -> Maybe Int
contentStart entry bytes = do
  guard (signed headerMark 0 bytes)
  nameSize <- twoAt 26 bytes
  extraSize <- twoAt 28 bytes
  pure (entry.at + headerSize + nameSize + extraSize)

signed :: Array Int -> Int -> Array Int -> Boolean
signed mark at bytes = Array.slice at (at + Array.length mark) bytes == mark

byte :: Int -> Array Int -> Maybe Int
byte at bytes = Array.index bytes at

twoAt :: Int -> Array Int -> Maybe Int
twoAt at bytes = do
  low <- byte at bytes
  high <- byte (at + 1) bytes
  pure (low .|. (high `shl` 8))

fourAt :: Int -> Array Int -> Maybe Int
fourAt at bytes = do
  low <- twoAt at bytes
  high <- twoAt (at + 2) bytes
  pure (low .|. (high `shl` 16))
