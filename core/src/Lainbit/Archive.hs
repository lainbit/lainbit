module Lainbit.Archive
  ( Entry (..)
  , Flaw (..)
  , isArchive
  , pack
  , unpack
  , checksum
  ) where

import Control.Monad (guard, unless, when)
import Data.Array.Unboxed (UArray, listArray, (!))
import Data.Bits (Bits, shiftL, shiftR, testBit, xor, (.|.))
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.ByteString.Builder (Builder, byteString, toLazyByteString, word16LE, word32LE)
import Data.ByteString.Lazy qualified as LBS
import Data.List (find, mapAccumL)
import Data.Text (Text)
import Data.Text.Encoding (decodeUtf8With, encodeUtf8)
import Data.Text.Encoding.Error (lenientDecode)
import Data.Time.Calendar (toGregorian)
import Data.Time.LocalTime (LocalTime (..), TimeOfDay (..))
import Data.Word (Word16, Word32, Word8)

data Entry = Entry
  { path :: Text
  , content :: ByteString
  }
  deriving stock (Show, Eq)

data Flaw = Broken | Locked | Compressed
  deriving stock (Show, Eq)

isArchive :: ByteString -> Bool
isArchive = BS.isPrefixOf "PK"

pack :: LocalTime -> [Entry] -> LBS.ByteString
pack stamp entries = toLazyByteString (foldMap snd placed <> foldMap fst placed <> ending)
  where
    (start, placed) = mapAccumL place 0 entries
    place at entry =
      ( at + 30 + nameSize + BS.length entry.content
      , (listed at facts name, word32LE 0x04034b50 <> facts <> byteString name <> byteString entry.content)
      )
      where
        name = encodeUtf8 entry.path
        nameSize = BS.length name
        facts = factsOf stamp name entry.content
    listed at facts name =
      word32LE 0x02014b50
        <> word16LE madeOnUnix
        <> facts
        <> word16LE 0
        <> word16LE 0
        <> word16LE 0
        <> word32LE plainFile
        <> word32LE (fromIntegral at)
        <> byteString name
    directory = sum [46 + BS.length (encodeUtf8 entry.path) | entry <- entries]
    count = word16LE (fromIntegral (length entries))
    ending =
      word32LE 0x06054b50
        <> word32LE 0
        <> count
        <> count
        <> word32LE (fromIntegral directory)
        <> word32LE (fromIntegral start)
        <> word16LE 0
    madeOnUnix = 0x0314
    plainFile = 0x81a40000

factsOf :: LocalTime -> ByteString -> ByteString -> Builder
factsOf (LocalTime today clock) name content =
  word16LE 20
    <> word16LE 0x0800
    <> word16LE 0
    <> word16LE time
    <> word16LE date
    <> word32LE (checksum content)
    <> word32LE size
    <> word32LE size
    <> word16LE (fromIntegral (BS.length name))
    <> word16LE 0
  where
    size = fromIntegral (BS.length content)
    (year, month, day) = toGregorian today
    time =
      fromIntegral (todHour clock) `shiftL` 11
        .|. fromIntegral (todMin clock) `shiftL` 5
        .|. floor (todSec clock / 2)
    date = fromIntegral (year - 1980) `shiftL` 9 .|. fromIntegral month `shiftL` 5 .|. fromIntegral day

unpack :: ByteString -> Maybe [(Text, Either Flaw ByteString)]
unpack bytes = do
  end <-
    find
      (signed 0x06054b50)
      [BS.length bytes - 22, BS.length bytes - 23 .. max 0 (BS.length bytes - 65557)]
  count <- half (end + 10)
  start <- whole (end + 16)
  gather (fromIntegral count :: Int) (fromIntegral start)
  where
    gather 0 _ = Just []
    gather left at = do
      guard (signed 0x02014b50 at)
      flags <- half (at + 8)
      method <- half (at + 10)
      crc <- whole (at + 16)
      packed <- sized (at + 20)
      size <- sized (at + 24)
      nameSize <- spanned (at + 28)
      extraSize <- spanned (at + 30)
      commentSize <- spanned (at + 32)
      origin <- sized (at + 42)
      let name = decodeUtf8With lenientDecode (slice (at + 46) nameSize)
          found = do
            when (testBit flags 0) (Left Locked)
            unless (method == 0) (Left Compressed)
            content <- maybe (Left Broken) Right (stored origin packed)
            unless (BS.length content == size && checksum content == crc) (Left Broken)
            Right content
      ((name, found) :) <$> gather (left - 1) (at + 46 + nameSize + extraSize + commentSize)
    stored origin packed = do
      guard (signed 0x04034b50 origin)
      nameSize <- spanned (origin + 26)
      extraSize <- spanned (origin + 28)
      pure (slice (origin + 30 + nameSize + extraSize) packed)
    signed mark at = whole at == Just mark
    slice at amount = BS.take amount (BS.drop at bytes)
    sized = fmap fromIntegral . whole
    spanned = fmap fromIntegral . half
    half at = littleEndian <$> exactly 2 at :: Maybe Word16
    whole at = littleEndian <$> exactly 4 at :: Maybe Word32
    exactly amount at = do
      let found = slice at amount
      guard (at >= 0 && BS.length found == amount)
      pure found
    littleEndian :: (Bits a, Num a) => ByteString -> a
    littleEndian = BS.foldr (\byte rest -> rest `shiftL` 8 .|. fromIntegral byte) 0

checksum :: ByteString -> Word32
checksum = xor maxBound . BS.foldl' step maxBound
  where
    step crc byte = (crc `shiftR` 8) `xor` (remainders ! (fromIntegral crc `xor` byte))

remainders :: UArray Word8 Word32
remainders = listArray (minBound, maxBound) (map (\byte -> iterate halved byte !! 8) [0 .. 255])
  where
    halved value
      | testBit value 0 = (value `shiftR` 1) `xor` 0xedb88320
      | otherwise = value `shiftR` 1
