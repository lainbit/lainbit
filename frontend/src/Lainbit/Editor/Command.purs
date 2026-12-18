module Lainbit.Editor.Command
  ( Command(..)
  , Shape(..)
  , Context
  , Chosen
  , shapeOf
  , menuKey
  , blockKey
  , selectionKey
  , enter
  ) where

import Prelude
import Prim hiding (Row)

import Control.Alt ((<|>))
import Data.Array as Array
import Data.Int (fromString)
import Data.Maybe (Maybe(..), maybe)
import Data.String (toLower)
import Data.String.CodeUnits (length)
import Data.String.CodeUnits as String
import Lainbit.Code.Snippet as Snippet
import Lainbit.Completion (Item)
import Lainbit.Dom.Caret (KeyPress)
import Lainbit.Dom.Event (Press)
import Lainbit.Editor.Block (isWidget)
import Lainbit.Editor.Focus (Landing(..), Menu, Selection)
import Lainbit.Editor.Rows (besideFolded, caretIn, cleared, dropFirst, erased, fenceOf, insideFence, isFolded, isOpen, prefixLength, recolored, rowOf, seamless, turned)
import Lainbit.Format as Format
import Lainbit.Look as Look
import Lainbit.Outline (Caret, Doc, Edit, Row, RowId, Span)
import Lainbit.Outline as Outline
import Lainbit.Rich (Mark(..))
import Lainbit.Rich as Rich

data Shape = Formula | Link | Task | Card | Pair String String

shapeOf :: Shape -> Format.Span -> Format.Result
shapeOf = case _ of
  Formula -> Format.formula
  Link -> Format.link
  Task -> Format.task
  Card -> Format.card
  Pair open close -> Format.surround open close

data Command
  = Undo
  | Redo
  | Fold RowId
  | FoldAll
  | Mark RowId String
  | AskLink
  | TurnHere Format.Kind Row
  | Decorate Mark
  | Reshape Shape
  | OpenBlockMenu RowId
  | Select Selection
  | Extend RowId
  | Unselect
  | Restructure RowId (Maybe Edit)
  | Apply Edit
  | Replace Doc Caret
  | Change Doc
  | MoveTo Caret
  | Land Landing Caret
  | FocusTitle
  | PointMenu Int
  | Choose Row Item
  | CloseMenu
  | Copy String
  | Then Command Command

type Context = { row :: Row, doc :: Doc, visible :: Doc, collapsed :: Array RowId, languages :: Array String }

type Chosen = { selection :: Selection, span :: Span, doc :: Doc, visible :: Doc }

menuKey :: Row -> Array Item -> Menu -> KeyPress -> Maybe Command
menuKey row choices open press = case press.key of
  "ArrowDown" -> Just (pointAt (open.selected + 1))
  "ArrowUp" -> Just (pointAt (open.selected - 1))
  "Enter" -> Choose row <$> chosen
  "Tab" -> Choose row <$> chosen
  "Escape" -> Just CloseMenu
  _ -> Nothing
  where
  chosen = Array.index choices open.selected
  pointAt index = PointMenu (index `mod` Array.length choices)

blockKey :: Context -> KeyPress -> Maybe Command
blockKey context@{ row, doc, visible, collapsed, languages } press
  | press.command = case if String.length press.key == 1 then toLower press.key else press.key of
      "z" -> Just (if press.shift then Redo else Undo)
      "y" -> Just Redo
      "Enter" | Format.kindOf row.text == Format.Toggle && Outline.hasChildren row.id doc -> Just (Fold row.id)
      "Enter" -> Just (Mark row.id (Outline.cycleTask row.text))
      "k" | press.start /= press.end -> Just AskLink
      "t" | press.alt -> Just FoldAll
      _ | press.shift, Just kind <- Format.kindFor press.code -> Just (TurnHere kind row)
      "b" -> Just (Decorate Bold)
      "i" -> Just (Decorate Italic)
      "e" | press.shift -> Just (Reshape Formula)
      "e" -> Just (Decorate Code)
      "s" | press.shift -> Just (Decorate Strike)
      "h" | press.shift -> Just (Decorate Highlight)
      "/" -> Just (OpenBlockMenu row.id)
      "d" -> Just (Change (Outline.duplicate (Outline.single row.id) doc))
      "a" | press.start == 0 && press.end == String.length press.value -> selectAll visible
      "." | Outline.hasChildren row.id doc -> Just (Fold row.id)
      _ -> Nothing
  | press.alt = case press.key of
      "ArrowUp" -> Just (Restructure row.id (Outline.moveUp (caretIn row press) doc))
      "ArrowDown" -> Just (Restructure row.id (Outline.moveDown (caretIn row press) doc))
      _ -> Nothing
  | otherwise =
      case press.key of
        "Enter" | isRule -> Just (Apply (Outline.insertAfter row.id "" doc))
        "Backspace" | isRule && not (Outline.hasChildren row.id doc) -> Just (dropRow row.id visible doc)
        "Delete" | isRule && not (Outline.hasChildren row.id doc) -> Just (dropRow row.id visible doc)
        "ArrowLeft" | isRule -> MoveTo <$> Outline.caretAbove row.id visible
        "ArrowRight" | isRule -> (\below -> Land (At 0 0) below { offset = 0 }) <$> Outline.caretBelow row.id visible
        "Enter"
          | not press.shift && isEnd, Just snippet <- fenceOf languages row.text ->
              Just (Replace (Outline.setText row.id (Snippet.toText snippet) doc) { id: row.id, offset: String.length snippet.code })
        "Enter" | not press.shift && isEnd && isFolded collapsed row doc && not onlyMark -> Just (Apply (besideFolded row doc))
        "Enter" | not press.shift && Format.afterQuestion { text: row.text, start: before + at.start, end: before + at.end } -> Just (Apply (Outline.addChild row.id doc))
        "Enter" | not press.shift && not (insideFence press) -> enter context { start: press.start, end: press.end }
        "Tab" -> Just (Restructure row.id ((if press.shift then Outline.outdentRow else Outline.indentRow) (caretIn row press) doc))
        "Backspace" | isStart && before > 0 -> Just (Replace (Outline.setText row.id (Format.body row.text) doc) { id: row.id, offset: 0 })
        "Backspace" | isStart && not aboveIsWidget -> Apply <$> (seamless <$> Outline.mergeUp row.id doc <|> dropFirst row doc)
        "Delete" | isEnd && not (isFolded collapsed row doc) && not belowIsWidget -> Apply <<< seamless <$> Outline.mergeDown row.id Format.body doc
        "ArrowLeft" | isStart && not press.shift -> MoveTo <$> Outline.caretAbove row.id visible
        "ArrowRight" | isEnd && not press.shift -> (\below -> Land (At 0 0) below { offset = 0 }) <$> Outline.caretBelow row.id visible
        "ArrowUp" | press.first ->
          if press.shift then Just (selectRow row.id)
          else Just case Outline.caretAbove row.id visible of
            Just above -> Land OnLastLine above
            Nothing -> FocusTitle
        "ArrowDown" | press.last ->
          if press.shift then Just (selectRow row.id)
          else Land OnFirstLine <$> Outline.caretBelow row.id visible
        "Escape" -> Just (selectRow row.id)
        key | press.start /= press.end -> do
          pair <- Format.pairOf key
          pure (Reshape (Pair pair.open pair.close))
        _ -> Nothing
      where
      before = prefixLength row.text
      isRule = row.text == "---"
      at = Rich.sourceRange (Format.body row.text) { start: press.start, end: press.end }
      isStart = press.start == 0 && press.end == 0
      isEnd = press.start == press.end && press.end == String.length press.value
      onlyMark = maybe false _.isBare (Format.continuing row.text)
      widgetAt caret = maybe false isWidget (caret >>= \{ id } -> rowOf id doc)
      belowIsWidget = widgetAt (Outline.caretBelow row.id doc)
      aboveIsWidget = row.text /= "" && widgetAt (Outline.caretAbove row.id doc)

enter :: Context -> { start :: Int, end :: Int } -> Maybe Command
enter { row, doc, collapsed } range = case Format.continuing row.text of
  Just _ | Format.kindOf row.text == Format.Toggle && isOpen collapsed row doc && range.start == length (Rich.shown (Format.body row.text)) ->
    Just (Apply (Outline.insertAfter row.id "" doc))
  Just { isBare: false } | Format.kindOf row.text == Format.Toggle && not (Outline.hasChildren row.id doc) && range.start == length (Rich.shown (Format.body row.text)) ->
    Just (Apply (Outline.addChild row.id doc))
  Just { next, isBare }
    | isBare -> Just (replaced (maybe (cleared row.id doc) identity (Outline.outdentRow { id: row.id, offset: length row.text } doc)))
    | otherwise -> do
        edit <- divided (length lead + length before)
        created <- rowOf edit.caret.id edit.doc
        pure (Apply { doc: Outline.setText created.id (next <> created.text) edit.doc, caret: { id: created.id, offset: length next } })
  _
    | range.end == 0 -> Apply <$> divided 0
    | otherwise -> Apply <$> divided (length lead + length before)
  where
  lead = Format.prefix (Format.kindOf row.text)
  { before, after } = Rich.parted (Format.body row.text) range
  divided spot = Outline.split { id: row.id, start: spot, end: spot } (Outline.setText row.id (lead <> before <> after) doc)
  replaced edit = Replace edit.doc edit.caret

selectionKey :: Chosen -> Press -> Maybe Command
selectionKey { selection, span, doc, visible } press = decided
  where
  decided
    | press.command = case toLower press.key of
        "d" -> Just (Change (Outline.duplicate span doc))
        "c" -> Just copy
        "x" -> Just (Then copy erase)
        "a" -> selectAll visible
        "y" -> Just Redo
        "." -> Just (Fold selection.head)
        "z" -> Just (if press.shift then Redo else Undo)
        "/" -> Just (OpenBlockMenu selection.head)
        _ | press.shift, Just kind <- Format.kindFor press.code -> Just (Change (turned kind (Outline.spanRows span doc) doc))
        _ -> Nothing
    | press.alt = case press.key of
        "ArrowUp" -> Just (Change (Outline.moveSpan (-1) span doc))
        "ArrowDown" -> Just (Change (Outline.moveSpan 1 span doc))
        _ -> Nothing
    | otherwise = case press.key of
        "ArrowUp" -> step (-1)
        "ArrowDown" -> step 1
        "Enter" -> (\row -> MoveTo { id: selection.head, offset: length row.text }) <$> rowOf selection.head doc
        "Escape" -> Just Unselect
        "Backspace" -> Just erase
        "Delete" -> Just erase
        "Tab" -> Just (Change (Outline.shiftSpan (if press.shift then -1 else 1) span doc))
        "0" -> Just (Change (recolored span Nothing doc))
        key -> paint key
  paint key = do
    number <- fromString key
    color <- Array.index Look.colors (number - 1)
    pure (Change (recolored span (Just color.name) doc))
  copy = Copy (Outline.toPlain (Outline.spanRows span doc))
  erase = case erased span visible doc of
    { doc: left, caret: Just caret } -> Replace left caret
    { doc: left } -> Change left
  step delta = do
    index <- Array.findIndex (\row -> row.id == selection.head) visible.rows
    next <- Array.index visible.rows (index + delta)
    pure (if press.shift then Extend next.id else selectRow next.id)

dropRow :: RowId -> Doc -> Doc -> Command
dropRow id visible doc = case erased (Outline.single id) visible doc of
  { doc: left, caret: Just caret } -> Replace left caret
  { doc: left } -> Change left

selectRow :: RowId -> Command
selectRow id = Select { anchor: id, head: id }

selectAll :: Doc -> Maybe Command
selectAll visible = do
  first <- Array.head visible.rows
  final <- Array.last visible.rows
  pure (Select { anchor: first.id, head: final.id })
