module Lainbit.Moment (Moment, read, write, jot) where

import Prelude

import Control.Alt ((<|>))
import Control.Alternative (guard)
import Data.Array as Array
import Data.Int (fromString)
import Data.Maybe (Maybe(..), fromMaybe, isJust, maybe)
import Data.String (Pattern(..), contains, stripPrefix)
import Data.String.CodeUnits (drop, indexOf, length, take)
import Lainbit.Lessons (clock)
import Lainbit.Outline (Doc, Edit, RowId(..))
import Lainbit.Outline as Outline

type Moment = { label :: String, video :: String, seconds :: Int, prefix :: String }

read :: String -> Maybe Moment
read text = do
  opened <- stripPrefix (Pattern "[") text
  middle <- indexOf (Pattern ("](" <> site)) opened
  let
    label = take middle opened
    address = drop (middle + 2 + length site) opened
  size <- indexOf (Pattern ")") address
  question <- indexOf (Pattern "?t=") (take size address)
  seconds <- fromString (drop (question + 3) (take size address))
  let closed = length text - length address + size + 1
  guard (label == clock seconds)
  pure
    { label
    , video: take question address
    , seconds
    , prefix: take (if take 1 (drop closed text) == " " then closed + 1 else closed) text
    }

write :: String -> Int -> String
write video seconds = "[" <> clock seconds <> "](" <> site <> video <> "?t=" <> show seconds <> ") "

jot :: { title :: String, video :: String, seconds :: Int } -> Maybe RowId -> Doc -> Edit
jot { title, video, seconds } caret doc = landed (if isKnown then put (fromMaybe lastId (writing <|> sectionEnd)) moment doc else titled)
  where
  moment = write video seconds
  heading = "## " <> title
  belongs row = row.text == heading || contains (Pattern (site <> video <> "?")) row.text
  isKnown = Array.any belongs doc.rows
  lastId = maybe (RowId 0) _.id (Array.last doc.rows)
  writing = caret >>= \id -> _.id <$> Array.find (\row -> row.id == id) doc.rows

  sectionEnd = do
    index <- Array.findLastIndex belongs doc.rows
    let after = Array.takeWhile (not <<< isHeading) (Array.drop (index + 1) doc.rows)
    _.id <$> (Array.last after <|> Array.index doc.rows index)

  isHeading row = isJust (stripPrefix (Pattern "# ") row.text) || isJust (stripPrefix (Pattern "## ") row.text)

  titled =
    let
      first = case Array.last doc.rows of
        Just row | row.text == "" -> put row.id heading doc
        _ -> Outline.append heading doc
    in
      Outline.insertAfter first.caret.id moment first.doc

  put id text current = case Array.find (\row -> row.id == id) current.rows of
    Just row | row.text == "" -> { doc: Outline.setText id text current, caret: { id, offset: 0 } }
    _ -> Outline.insertAfter id text current

  landed edit = edit { caret = edit.caret { offset = length moment } }

site :: String
site = "https://youtu.be/"
