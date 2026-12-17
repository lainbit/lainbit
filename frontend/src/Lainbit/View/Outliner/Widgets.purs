module Lainbit.View.Outliner.Widgets
  ( Widgets
  , mkWidgets
  ) where

import Prelude
import Prim hiding (Row)

import Data.Array as Array
import Data.Foldable (for_)
import Data.Map as Map
import Data.Maybe (Maybe(..), maybe)
import Data.String (Pattern(..), Replacement(..), replaceAll)
import Data.String.CodeUnits (length)
import Effect (Effect)
import Lainbit.Code as Code
import Lainbit.Code.Snippet (Snippet)
import Lainbit.Editor.Command as Command
import Lainbit.Editor.Focus as Focus
import Lainbit.Editor.Notebook (cellsUpTo)
import Lainbit.Editor.Rows (cleared, rowOf)
import Lainbit.History as History
import Lainbit.Outline (Row)
import Lainbit.Outline as Outline
import Lainbit.Picture (Picture)
import Lainbit.Picture as Picture
import Lainbit.Table (Table)
import Lainbit.Table as Table
import Lainbit.View.Outliner.Context (Context)
import Lainbit.View.Outliner.Equation (equation)
import Lainbit.View.Picture (mkPicture)
import Lainbit.View.Table (mkTable)
import React.Basic (JSX)

type Widgets =
  { code :: Context -> Row -> Snippet -> JSX
  , table :: Context -> Row -> Table -> JSX
  , picture :: Context -> Row -> Picture -> JSX
  , equation :: Context -> Row -> String -> JSX
  }

mkWidgets :: Effect Widgets
mkWidgets = do
  codeEditor <- Code.mkCodeEditor
  tableEditor <- mkTable
  pictureView <- mkPicture
  let
    selectOnly ctx row = ctx.commands.perform (Command.Select { anchor: row.id, head: row.id })

    hasCaretPastStart ctx = maybe false (\spotted -> spotted.offset > 0) ctx.edits.focus.caret

    code :: Context -> Row -> Snippet -> JSX
    code ctx@{ edits, notebook } row snippet = codeEditor
      { snippet
      , focused: edits.isFocused row
      , atEnd: hasCaretPastStart ctx
      , onEscape: selectOnly ctx row
      , onChange: \new -> do
          when (new.language /= snippet.language) (notebook.forget row.id)
          edits.typeIn row.id (Outline.setText row.id (Code.toText new) edits.doc)
      , onFocus: unless (edits.isFocused row) (edits.moveTo { id: row.id, offset: 0 })
      , onLeaveUp: for_ (Outline.caretAbove row.id edits.shown) edits.moveTo
      , onLeaveDown: case Outline.caretBelow row.id edits.shown of
          Just below -> edits.moveTo below
          Nothing -> for_ (Outline.split { id: row.id, start: end, end } edits.doc) edits.apply
      , onRemove: edits.clear row
      , outcome: Map.lookup row.id notebook.outputs
      , onRun: notebook.run cells
      , onRunAlone: notebook.run (Array.takeEnd 1 cells)
      , count: Array.length cells
      , marked: Array.elem row.id notebook.preview
      , onPreview: \amount -> notebook.showPreview (map _.id (Array.takeEnd amount cells))
      , onStop: notebook.stop snippet.language
      , onClear: notebook.forget row.id
      }
      where
      end = length row.text
      cells = cellsUpTo row.id snippet.language edits.doc

    table :: Context -> Row -> Table -> JSX
    table ctx@{ edits } row shownTable = tableEditor
      { area: edits.area row.id
      , table: shownTable
      , focused: edits.isFocused row
      , atEnd: hasCaretPastStart ctx
      , onFocus: unless (edits.isFocused row) (edits.moveTo { id: row.id, offset: 0 })
      , onLeave: edits.setFocus (Focus.left row.id)
      , onType: \new -> edits.typeIn row.id (Outline.setText row.id (Table.toText new) edits.doc)
      , onChange: \new -> edits.change (Outline.setText row.id (Table.toText new) edits.doc)
      , onEscape: selectOnly ctx row
      , onUndo: edits.travel History.undo
      , onRedo: edits.travel History.redo
      , onLeaveUp: for_ (Outline.caretAbove row.id edits.shown) edits.moveTo
      , onLeaveDown: \new -> do
          let current = Outline.setText row.id (Table.toText new) edits.doc
          case Outline.caretBelow row.id edits.shown of
            Just below -> edits.replace current below
            Nothing -> edits.apply (Outline.insertAfter row.id "" current)
      , onRemove: edits.clear row
      }

    picture :: Context -> Row -> Picture -> JSX
    picture { edits } row shownPicture = pictureView
      { picture: shownPicture
      , onCaption: \caption -> edits.typeIn row.id (Outline.setText row.id (Picture.toText shownPicture { caption = tidy caption }) edits.doc)
      , onRemove: edits.clear row
      }
      where
      tidy = replaceAll (Pattern "]") (Replacement ")") <<< replaceAll (Pattern "\n") (Replacement " ")

    formula :: Context -> Row -> String -> JSX
    formula ctx@{ edits } row inner = equation
      { area: edits.area row.id
      , inner
      , focused: edits.isFocused row
      , caret: ctx.mathSpot >>= \spot -> if spot.id == row.id then Just spot.caret else Nothing
      , onShow: edits.moveTo { id: row.id, offset: 2 + length inner }
      , onSource: \{ value, caret } -> do
          edits.change (Outline.setText row.id ("$$" <> value <> "$$") edits.doc)
          ctx.setMathSpot { id: row.id, value, caret }
      , onSpot: \{ value, caret } -> ctx.setMathSpot { id: row.id, value, caret }
      , onDone: selectOnly ctx row
      , onNext: case Outline.caretBelow row.id edits.shown >>= \below -> rowOf below.id edits.doc of
          Just below | below.text == "" -> edits.moveTo { id: below.id, offset: 0 }
          _ -> edits.apply (Outline.insertAfter row.id "" edits.doc)
      , onUp: edits.moveTo <$> Outline.caretAbove row.id edits.shown
      , onDown: edits.moveTo <$> Outline.caretBelow row.id edits.shown
      , onClear: edits.apply (cleared row.id edits.doc)
      , onLeave: edits.setFocus (Focus.left row.id)
      }
  pure { code, table, picture, equation: formula }
