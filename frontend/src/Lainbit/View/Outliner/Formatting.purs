module Lainbit.View.Outliner.Formatting
  ( format
  , decorate
  , relink
  , insertCode
  , turnHere
  ) where

import Prelude
import Prim hiding (Row)

import Data.Array as Array
import Data.Foldable (for_)
import Data.Maybe (Maybe(..))
import Effect (Effect)
import Lainbit.Code as Code
import Lainbit.Completion as Completion
import Lainbit.Dom (Range, selectionIn)
import Lainbit.Editor.Block (isWidget)
import Lainbit.Editor.Focus (Landing(..))
import Lainbit.Editor.Focus as Focus
import Lainbit.Editor.Rows (prefixLength, rowOf, turned)
import Lainbit.Format as Format
import Lainbit.Outline (Doc, Edit, Row, RowId)
import Lainbit.Outline as Outline
import Lainbit.Rich (Mark(..))
import Lainbit.Rich as Rich
import Lainbit.View.Outliner.Edits (Edits)

type Target = { doc :: Doc, id :: RowId, text :: String, start :: Int, end :: Int }

place :: Edits -> Effect Target
place edits = case edits.focus.caret >>= \spotted -> rowOf spotted.id doc of
  Just row
    | not (isWidget row) -> do
        shown <- selectionIn (edits.area row.id)
        let
          before = prefixLength row.text
          range = Rich.sourceRange (Format.body row.text) shown
        pure { doc, id: row.id, text: row.text, start: before + range.start, end: before + range.end }
    | otherwise -> pure (blank (Outline.insertAfter row.id "" doc))
  Nothing -> pure case Array.last doc.rows of
    Just row | row.text == "" -> blank { doc, caret: { id: row.id, offset: 0 } }
    _ -> blank (Outline.append "" doc)
  where
  doc = edits.doc

blank :: Edit -> Target
blank step = { doc: step.doc, id: step.caret.id, text: "", start: 0, end: 0 }

format :: Edits -> (Format.Span -> Format.Result) -> Effect Unit
format edits style = do
  at <- place edits
  let
    result = style { text: at.text, start: at.start, end: at.end }
    before = prefixLength result.text
  edits.change (Outline.setText at.id result.text at.doc)
  edits.land (At (max 0 (result.start - before)) (max 0 (result.caret - before))) { id: at.id, offset: result.caret }
  edits.setFocus (Focus.menuFor (Completion.detect result.text result.caret))

focusedText :: Edits -> Maybe Row
focusedText edits = do
  { id } <- edits.focus.caret
  row <- rowOf id edits.doc
  if isWidget row then Nothing else Just row

decorate :: Edits -> Mark -> Effect Unit
decorate edits style = for_ (focusedText edits) \row -> do
  let
    before = Format.prefix (Format.kindOf row.text)
    source = Format.body row.text
  shown <- selectionIn (edits.area row.id)
  if shown.start == shown.end then decorateNext edits style row.id source shown.start
  else restyle edits row (Rich.toggle style source shown) \text -> if style == Blank && text /= source then Format.tagged (before <> text) else before <> text

decorateNext :: Edits -> Mark -> RowId -> String -> Int -> Effect Unit
decorateNext edits style id source at = do
  let isInside = at > 0 && Array.elem style (Rich.marksIn source { start: at - 1, end: at })
  case Rich.restsAtEdge source at of
    Just outside | isInside -> edits.rest { id, offset: outside }
    _ -> edits.toggleStyle style

restyle :: Edits -> Row -> Rich.Change -> (String -> String) -> Effect Unit
restyle edits row result complete = do
  let text = complete result.text
  edits.change (Outline.setText row.id text edits.doc)
  edits.land (At result.start result.end) { id: row.id, offset: prefixLength text + result.end }

relink :: Edits -> Row -> Maybe String -> Range -> Effect Unit
relink edits row address range =
  restyle edits row (Rich.relink address (Format.body row.text) range) (Format.prefix (Format.kindOf row.text) <> _)

insertCode :: Edits -> Effect Unit
insertCode edits = do
  at <- place edits
  let snippet = Code.toText { language: "haskell", code: "" }
  if at.text == "" then edits.replace (Outline.setText at.id snippet at.doc) { id: at.id, offset: 0 }
  else edits.apply (Outline.insertAfter at.id snippet at.doc)

turnHere :: Edits -> Format.Kind -> Row -> Effect Unit
turnHere edits kind row = do
  shown <- selectionIn (edits.area row.id)
  edits.change (turned kind [ row ] edits.doc)
  edits.land (Shown shown.start shown.end) { id: row.id, offset: 0 }
