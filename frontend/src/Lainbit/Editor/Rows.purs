module Lainbit.Editor.Rows
  ( rowOf
  , textOf
  , prefixLength
  , caretIn
  , nesting
  , flipTask
  , isOpen
  , isFolded
  , familyOf
  , wordCount
  , letterCount
  , opening
  , followed
  , continued
  , turned
  , recolored
  , erased
  , besideFolded
  , dropFirst
  , cleared
  , pastedAt
  , seamless
  , insideFence
  , fenceOf
  , linkSpan
  , unlinked
  , headingLevel
  ) where

import Prelude
import Prim hiding (Row)

import Control.Alt ((<|>))
import Data.Array as Array
import Data.Foldable (foldl)
import Data.Maybe (Maybe(..), maybe)
import Data.String (Pattern(..), contains, split, stripPrefix, toLower, toUpper, trim)
import Data.String.CodeUnits (length, toCharArray)
import Data.String.CodeUnits as String
import Lainbit.Dom.Caret (KeyPress)
import Lainbit.Editor.Block (isWidget)
import Lainbit.Format as Format
import Lainbit.Outline (Caret, Doc, Edit, Row, RowId, Span)
import Lainbit.Outline as Outline
import Lainbit.Rich as Rich

rowOf :: RowId -> Doc -> Maybe Row
rowOf id doc = Array.find (\row -> row.id == id) doc.rows

textOf :: RowId -> Doc -> String
textOf id doc = maybe "" _.text (rowOf id doc)

prefixLength :: String -> Int
prefixLength = String.length <<< Format.prefix <<< Format.kindOf

caretIn :: Row -> KeyPress -> Caret
caretIn row press = { id: row.id, offset: prefixLength row.text + press.start }

nesting :: Row -> Doc -> Int
nesting row doc
  | row.indent == 0 = 0
  | otherwise = Array.length (Array.filter isAlike parents)
      where
      above = Outline.ancestors row.id doc
      parents = Array.filter (\other -> Array.elem other.id above) doc.rows
      isAlike other = Format.isSameKind (Format.kindOf other.text) (Format.kindOf row.text)

flipTask :: String -> String
flipTask text = Format.turnInto (if Format.kindOf text == Format.Done then Format.Task else Format.Done) text

isOpen :: Array RowId -> Row -> Doc -> Boolean
isOpen collapsed row doc = Outline.hasChildren row.id doc && not (Array.elem row.id collapsed)

isFolded :: Array RowId -> Row -> Doc -> Boolean
isFolded collapsed row doc = Array.elem row.id collapsed && Outline.hasChildren row.id doc

familyOf :: Row -> Doc -> Array Row
familyOf row doc = Array.takeWhile (\other -> other.indent > row.indent) (Array.drop 1 (Array.dropWhile (\other -> other.id /= row.id) doc.rows))

wordCount :: Array Row -> Int
wordCount rows = Array.length do
  row <- rows
  word <- split (Pattern " ") (Rich.shown (Format.body row.text))
  if Array.any isLetter (toCharArray word) then [ word ] else []

letterCount :: Row -> Int
letterCount row = String.length (Rich.shown (Format.body row.text))

isLetter :: Char -> Boolean
isLetter letter = (letter >= '0' && letter <= '9') || toLower text /= toUpper text
  where
  text = String.singleton letter

opening :: Doc -> Edit
opening doc = case Array.head doc.rows of
  Just row | row.text == "" -> { doc, caret: { id: row.id, offset: 0 } }
  _ ->
    { doc: doc { rows = Array.cons { id: doc.nextId, indent: 0, text: "", color: Nothing } doc.rows, nextId = Outline.shifted 1 doc.nextId }
    , caret: { id: doc.nextId, offset: 0 }
    }

followed :: Edit -> Edit
followed edit = case Outline.caretBelow edit.caret.id edit.doc of
  Just _ -> edit
  Nothing -> edit { doc = (Outline.append "" edit.doc).doc }

continued :: Doc -> Edit
continued doc = case Array.last doc.rows of
  Just row | row.text == "" -> { doc, caret: { id: row.id, offset: 0 } }
  _ -> Outline.append "" doc

turned :: Format.Kind -> Array Row -> Doc -> Doc
turned kind rows doc = foldl turn doc rows
  where
  turn current row
    | isWidget row = current
    | otherwise = Outline.setText row.id (Format.turnInto kind row.text) current

recolored :: Span -> Maybe String -> Doc -> Doc
recolored chosen color doc = foldl (\current row -> Outline.setColor row.id color current) doc (Outline.spanRows chosen doc)

erased :: Span -> Doc -> Doc -> { doc :: Doc, caret :: Maybe Caret }
erased chosen visible doc = { doc: left, caret: above <|> first }
  where
  left = Outline.remove chosen doc
  above = Outline.caretAbove chosen.first visible
  first = map (\row -> { id: row.id, offset: 0 }) (Array.head left.rows)

seamless :: Edit -> Edit
seamless edit = maybe edit tidyRow (rowOf edit.caret.id edit.doc)
  where
  tidyRow row =
    let
      lead = prefixLength row.text
      seam = max lead edit.caret.offset
      first = String.drop lead (String.take seam row.text)
      second = String.drop seam row.text
      tidy = Rich.joined first second
    in
      if tidy == first <> second then edit
      else edit
        { doc = Outline.setText row.id (String.take lead row.text <> tidy) edit.doc
        , caret = edit.caret { offset = lead + Rich.spotFor tidy (String.length (Rich.shown first)) }
        }

cleared :: RowId -> Doc -> Edit
cleared id doc = { doc: Outline.setText id "" doc, caret: { id, offset: 0 } }

pastedAt :: Row -> String -> Rich.Range -> Doc -> Maybe Edit
pastedAt row lines range doc = Outline.paste { id: row.id, start: at, end: at } (Outline.fromPlain lines) into
  where
  marker = Format.prefix (Format.kindOf row.text)
  isBare = Format.body row.text == ""
  { before, after } = Rich.parted (Format.body row.text) range
  front = if range.start == 0 then "" else marker <> before
  closed = if range.end == 0 then marker <> after else after
  into = Outline.setText row.id (if isBare then "" else front <> closed) doc
  at = if isBare then 0 else String.length front

besideFolded :: Row -> Doc -> Edit
besideFolded row doc = edit { caret = edit.caret { offset = length next } }
  where
  next = maybe "" _.next (Format.continuing row.text)
  edit = Outline.insertBeside row.id next doc

dropFirst :: Row -> Doc -> Maybe Edit
dropFirst row doc = do
  next <- Outline.caretBelow row.id doc
  if row.text == "" && not (Outline.hasChildren row.id doc) then Just { doc: Outline.remove (Outline.single row.id) doc, caret: next }
  else Nothing

insideFence :: KeyPress -> Boolean
insideFence press =
  Array.length (split (Pattern "```") (String.take press.start press.value)) `mod` 2 == 0

fenceOf :: Array String -> String -> Maybe { language :: String, code :: String }
fenceOf known text = do
  rest <- stripPrefix (Pattern "```") text
  if contains (Pattern "`") rest || contains (Pattern "\n") rest then Nothing
  else Just (fenced (trim rest))
  where
  fenced opened = case String.indexOf (Pattern " ") opened of
    Nothing -> { language: languageNamed opened, code: "" }
    Just space
      | Array.elem (languageNamed (String.take space opened)) known ->
          { language: languageNamed (String.take space opened), code: trim (String.drop space opened) }
      | otherwise -> { language: languageNamed "", code: opened }

languageNamed :: String -> String
languageNamed = case _ of
  "hs" -> "haskell"
  "py" -> "python"
  "js" -> "javascript"
  "ts" -> "typescript"
  "rs" -> "rust"
  "sh" -> "bash"
  "c++" -> "cpp"
  "" -> "texto"
  language -> language

linkSpan :: String -> String -> Maybe { start :: Int, end :: Int }
linkSpan url text = do
  middle <- String.indexOf (Pattern ("](" <> url <> ")")) text
  at <- String.lastIndexOf (Pattern "[") (String.take middle text)
  pure { start: at + 1, end: middle }

unlinked :: String -> String -> Maybe String
unlinked url text = linkSpan url text <#> \{ start, end } ->
  String.take (start - 1) text <> String.slice start end text <> String.drop (end + String.length ("](" <> url <> ")")) text

headingLevel :: Row -> Maybe Int
headingLevel row = case Format.kindOf row.text of
  Format.Title -> Just 0
  Format.Subtitle -> Just 1
  Format.Heading -> Just 2
  _ -> Nothing
