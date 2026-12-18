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
import Lainbit.Sound (Sound)
import Lainbit.Sound as Sound
import Lainbit.Table (Table)
import Lainbit.Table as Table
import Lainbit.View.Outliner.Context (Context)
import Lainbit.View.Outliner.Equation as Equation
import Lainbit.View.Outliner.Ids (blockId)
import Lainbit.View.Picture (mkPicture)
import Lainbit.View.Sound (mkSound)
import Lainbit.View.Table (mkTable)
import React.Basic (JSX)

type Widgets =
  { code :: Context -> Row -> Snippet -> JSX
  , table :: Context -> Row -> Table -> JSX
  , picture :: Context -> Row -> Picture -> JSX
  , sound :: Context -> Row -> Sound -> JSX
  , equation :: Context -> Row -> String -> JSX
  }

mkWidgets :: Effect Widgets
mkWidgets = do
  codeEditor <- Code.mkCodeEditor
  tableEditor <- mkTable
  pictureView <- mkPicture
  soundView <- mkSound
  let
    selectOnly ctx row = ctx.commands.perform (Command.Select { anchor: row.id, head: row.id })

    hasCaretPastStart ctx = maybe false (\spotted -> spotted.offset > 0) ctx.session.cursor.focus.caret

    code :: Context -> Row -> Snippet -> JSX
    code ctx@{ session: { doc, visible, cursor, editing }, notebook } row snippet = codeEditor
      { snippet
      , focused: cursor.isFocused row
      , atEnd: hasCaretPastStart ctx
      , onEscape: selectOnly ctx row
      , onChange: \new -> do
          when (new.language /= snippet.language) (notebook.forget row.id)
          editing.typeIn row.id (Outline.setText row.id (Code.toText new) doc)
      , onFocus: unless (cursor.isFocused row) (cursor.moveTo { id: row.id, offset: 0 })
      , onLeaveUp: for_ (Outline.caretAbove row.id visible) cursor.moveTo
      , onLeaveDown: case Outline.caretBelow row.id visible of
          Just below -> cursor.moveTo below
          Nothing -> for_ (Outline.split { id: row.id, start: end, end } doc) editing.apply
      , onRemove: editing.clear row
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
      cells = cellsUpTo row.id snippet.language doc

    table :: Context -> Row -> Table -> JSX
    table ctx@{ session: { name, doc, visible, cursor, editing } } row shownTable = tableEditor
      { area: blockId name row.id
      , table: shownTable
      , focused: cursor.isFocused row
      , atEnd: hasCaretPastStart ctx
      , onFocus: unless (cursor.isFocused row) (cursor.moveTo { id: row.id, offset: 0 })
      , onLeave: cursor.setFocus (Focus.left row.id)
      , onType: \new -> editing.typeIn row.id (Outline.setText row.id (Table.toText new) doc)
      , onChange: \new -> editing.change (Outline.setText row.id (Table.toText new) doc)
      , onEscape: selectOnly ctx row
      , onUndo: editing.travel History.undo
      , onRedo: editing.travel History.redo
      , onLeaveUp: for_ (Outline.caretAbove row.id visible) cursor.moveTo
      , onLeaveDown: \new -> do
          let current = Outline.setText row.id (Table.toText new) doc
          case Outline.caretBelow row.id visible of
            Just below -> editing.replace current below
            Nothing -> editing.apply (Outline.insertAfter row.id "" current)
      , onRemove: editing.clear row
      }

    picture :: Context -> Row -> Picture -> JSX
    picture { session: { doc, editing } } row shownPicture = pictureView
      { picture: shownPicture
      , onCaption: \caption -> editing.typeIn row.id (Outline.setText row.id (Picture.toText shownPicture { caption = Picture.tidy caption }) doc)
      , onRemove: editing.clear row
      }

    sound :: Context -> Row -> Sound -> JSX
    sound { session: { doc, editing } } row shownSound = soundView
      { sound: shownSound
      , edit: Just
          { onCaption: \caption -> editing.typeIn row.id (Outline.setText row.id (Sound.toText shownSound { caption = Picture.tidy caption }) doc)
          , onRemove: editing.clear row
          }
      }

    equation :: Context -> Row -> String -> JSX
    equation ctx@{ session: { name, doc, visible, cursor, editing } } row inner = Equation.equation
      { area: blockId name row.id
      , inner
      , focused: cursor.isFocused row
      , caret: ctx.mathSpot >>= \spot -> if spot.id == row.id then Just spot.caret else Nothing
      , onShow: cursor.moveTo { id: row.id, offset: 2 + length inner }
      , onSource: \{ value, caret } -> do
          editing.change (Outline.setText row.id ("$$" <> value <> "$$") doc)
          ctx.setMathSpot { id: row.id, value, caret }
      , onSpot: \{ value, caret } -> ctx.setMathSpot { id: row.id, value, caret }
      , onDone: selectOnly ctx row
      , onNext: case Outline.caretBelow row.id visible >>= \below -> rowOf below.id doc of
          Just below | below.text == "" -> cursor.moveTo { id: below.id, offset: 0 }
          _ -> editing.apply (Outline.insertAfter row.id "" doc)
      , onUp: cursor.moveTo <$> Outline.caretAbove row.id visible
      , onDown: cursor.moveTo <$> Outline.caretBelow row.id visible
      , onClear: editing.apply (cleared row.id doc)
      , onLeave: cursor.setFocus (Focus.left row.id)
      }
  pure { code, table, picture, sound, equation }
