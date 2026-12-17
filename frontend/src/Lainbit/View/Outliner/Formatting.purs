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
import Lainbit.View.Outliner.Ids (blockId)
import Lainbit.View.Outliner.Session (Session)

type Target = { doc :: Doc, id :: RowId, text :: String, start :: Int, end :: Int }

place :: Session -> Effect Target
place session = case session.cursor.focus.caret >>= \spotted -> rowOf spotted.id doc of
  Just row
    | not (isWidget row) -> do
        shown <- selectionIn (blockId session.name row.id)
        let
          before = prefixLength row.text
          range = Rich.sourceRange (Format.body row.text) shown
        pure { doc, id: row.id, text: row.text, start: before + range.start, end: before + range.end }
    | otherwise -> pure (blank (Outline.insertAfter row.id "" doc))
  Nothing -> pure case Array.last doc.rows of
    Just row | row.text == "" -> blank { doc, caret: { id: row.id, offset: 0 } }
    _ -> blank (Outline.append "" doc)
  where
  doc = session.doc

blank :: Edit -> Target
blank step = { doc: step.doc, id: step.caret.id, text: "", start: 0, end: 0 }

format :: Session -> (Format.Span -> Format.Result) -> Effect Unit
format session style = do
  at <- place session
  let
    result = style { text: at.text, start: at.start, end: at.end }
    before = prefixLength result.text
  session.editing.change (Outline.setText at.id result.text at.doc)
  session.cursor.land (At (max 0 (result.start - before)) (max 0 (result.caret - before))) { id: at.id, offset: result.caret }
  session.cursor.setFocus (Focus.menuFor (Completion.detect result.text result.caret))

focusedText :: Session -> Maybe Row
focusedText session = do
  { id } <- session.cursor.focus.caret
  row <- rowOf id session.doc
  if isWidget row then Nothing else Just row

decorate :: Session -> Mark -> Effect Unit
decorate session style = for_ (focusedText session) \row -> do
  let
    before = Format.prefix (Format.kindOf row.text)
    source = Format.body row.text
  shown <- selectionIn (blockId session.name row.id)
  if shown.start == shown.end then decorateNext session style row.id source shown.start
  else restyle session row (Rich.toggle style source shown) \text -> if style == Blank && text /= source then Format.tagged (before <> text) else before <> text

decorateNext :: Session -> Mark -> RowId -> String -> Int -> Effect Unit
decorateNext session style id source at = do
  let isInside = at > 0 && Array.elem style (Rich.marksIn source { start: at - 1, end: at })
  case Rich.restsAtEdge source at of
    Just outside | isInside -> session.cursor.rest { id, offset: outside }
    _ -> session.cursor.toggleStyle style

restyle :: Session -> Row -> Rich.Change -> (String -> String) -> Effect Unit
restyle session row result complete = do
  let text = complete result.text
  session.editing.change (Outline.setText row.id text session.doc)
  session.cursor.land (At result.start result.end) { id: row.id, offset: prefixLength text + result.end }

relink :: Session -> Row -> Maybe String -> Range -> Effect Unit
relink session row address range =
  restyle session row (Rich.relink address (Format.body row.text) range) (Format.prefix (Format.kindOf row.text) <> _)

insertCode :: Session -> Effect Unit
insertCode session = do
  at <- place session
  let snippet = Code.toText { language: "haskell", code: "" }
  if at.text == "" then session.editing.replace (Outline.setText at.id snippet at.doc) { id: at.id, offset: 0 }
  else session.editing.apply (Outline.insertAfter at.id snippet at.doc)

turnHere :: Session -> Format.Kind -> Row -> Effect Unit
turnHere session kind row = do
  shown <- selectionIn (blockId session.name row.id)
  session.editing.change (turned kind [ row ] session.doc)
  session.cursor.land (Shown shown.start shown.end) { id: row.id, offset: 0 }
