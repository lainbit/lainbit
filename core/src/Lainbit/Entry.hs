module Lainbit.Entry
  ( Entry (..)
  , Motion (..)
  , start
  , range
  , selected
  , insert
  , erase
  , move
  , selectAll
  , selectWord
  ) where

import Data.Char (isAlphaNum, isControl, isMark, isSpace)
import Data.Text (Text)
import Data.Text qualified as T
import Lainbit.Editor (Range (Range))

data Entry = Entry
  { text :: Text
  , anchor :: Int
  , caret :: Int
  }
  deriving stock (Show, Eq)

data Motion = Previous | Next | PreviousWord | NextWord | At Int
  deriving stock (Show, Eq)

start :: Text -> Int -> Entry
start source offset = Entry source at at
  where
    at = clamped source offset

range :: Entry -> Range
range entry = Range (min entry.anchor entry.caret) (max entry.anchor entry.caret)

selected :: Entry -> Text
selected entry = T.take (high - low) (T.drop low entry.text)
  where
    Range low high = range entry

insert :: Text -> Entry -> Entry
insert new entry = Entry (T.take low entry.text <> clean <> T.drop high entry.text) at at
  where
    Range low high = range entry
    at = low + T.length clean
    clean = T.filter printable (T.replace "\r" "\n" (T.replace "\r\n" "\n" new))
    printable c = c == '\n' || c == '\t' || not (isControl c)

erase :: Motion -> Entry -> Entry
erase motion entry
  | entry.anchor /= entry.caret = insert "" entry
  | otherwise = insert "" (Entry entry.text entry.caret (target motion entry))

move :: Bool -> Motion -> Entry -> Entry
move extending motion entry
  | extending = Entry entry.text entry.anchor (target motion entry)
  | low /= high && motion == Previous = start entry.text low
  | low /= high && motion == Next = start entry.text high
  | otherwise = start entry.text (target motion entry)
  where
    Range low high = range entry

selectAll :: Entry -> Entry
selectAll entry = Entry entry.text 0 (T.length entry.text)

selectWord :: Entry -> Entry
selectWord entry = Entry entry.text (T.length before - back) (T.length before + forward)
  where
    (before, after) = T.splitAt entry.caret entry.text
    back = T.length (T.takeWhileEnd isWord before)
    forward = T.length (T.takeWhile isWord after)

target :: Motion -> Entry -> Int
target motion entry = case motion of
  Previous -> entry.caret - cluster (T.length (T.takeWhileEnd isMark before)) before
  Next -> entry.caret + cluster (T.length (T.takeWhile isMark (T.drop 1 after))) after
  PreviousWord -> T.length (T.dropWhileEnd isWord (T.dropWhileEnd (not . isWord) before))
  NextWord -> T.length entry.text - T.length (T.dropWhile isWord (T.dropWhile (not . isWord) after))
  At offset -> clamped entry.text offset
  where
    (before, after) = T.splitAt entry.caret entry.text
    cluster marks side = min (marks + 1) (T.length side)

isWord :: Char -> Bool
isWord c = not (isSpace c) && (isAlphaNum c || isMark c || c == '_')

clamped :: Text -> Int -> Int
clamped source = max 0 . min (T.length source)
