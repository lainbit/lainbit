module Lainbit.View.Table (Props, mkTable) where

import Prelude

import Data.Array as Array
import Data.Foldable (for_)
import Data.Maybe (Maybe(..), fromMaybe)
import Data.String (Pattern(..), Replacement(..), replaceAll, toLower)
import Data.String.CodeUnits (length)
import Effect (Effect)
import Lainbit.Dom (KeyPress, keyHandler, onCopyRange, onEdit, onLeave, onPoint, selectAt, selectionIn)
import Lainbit.Markup as Markup
import Lainbit.Rich (Mark(..))
import Lainbit.Rich as Rich
import Lainbit.Table (Cell, Table)
import Lainbit.Table as Table
import Lainbit.View.Icon as Icon
import Lainbit.Words.Editor (words)
import React.Basic (JSX, empty)
import React.Basic.DOM as R
import React.Basic.DOM.Events (preventDefault, stopPropagation)
import React.Basic.Events (handler, handler_)
import React.Basic.Hooks (Component, component, readRef, useEffect, useLayoutEffect, useRef, useState, useState', writeRef, (/\))
import React.Basic.Hooks as React

type Props =
  { area :: String
  , table :: Table
  , focused :: Boolean
  , atEnd :: Boolean
  , onFocus :: Effect Unit
  , onLeave :: Effect Unit
  , onType :: Table -> Effect Unit
  , onChange :: Table -> Effect Unit
  , onEscape :: Effect Unit
  , onUndo :: Effect Unit
  , onRedo :: Effect Unit
  , onLeaveUp :: Effect Unit
  , onLeaveDown :: Table -> Effect Unit
  , onRemove :: Effect Unit
  }

data Landing = Stay | Shown Int Int | AtEnd

mkTable :: Component Props
mkTable = component "Table" \props -> React.do
  active /\ setActive <- useState' (Nothing :: Maybe Cell)
  moves /\ setMoves <- useState 0
  landing <- useRef Stay
  resting <- useRef (Nothing :: Maybe Int)

  let
    { table } = props
    rows = Table.height table
    columns = Table.width table
    cellId { row, column } = props.area <> "/" <> show row <> "/" <> show column
    textOf cell = Table.cellAt cell table

    open spot cell = do
      writeRef landing spot
      writeRef resting Nothing
      setActive (Just cell)
      setMoves (_ + 1)

  useEffect props.focused do
    if not props.focused then setActive Nothing
    else when (active == Nothing) do
      if props.atEnd then open AtEnd { row: rows - 1, column: columns - 1 }
      else open (Shown 0 0) { row: 0, column: 0 }
    pure (pure unit)

  useLayoutEffect { active, moves } do
    for_ active \cell -> do
      spot <- readRef landing
      writeRef landing Stay
      let size = length (Rich.shown (textOf cell))
      case spot of
        Stay -> pure unit
        Shown start end -> selectAt (cellId cell) (min size start) (min size end)
        AtEnd -> selectAt (cellId cell) size size
    pure (pure unit)

  let
    edited cell { value, caret } = do
      rested <- readRef resting
      let
        flat = replaceAll (Pattern "\n") (Replacement " ") value
        result = Rich.retype { source: textOf cell, value: flat, caret, resting: rested, styles: [] }
        at = Rich.shownAt result.text result.caret
      props.onType (Table.setCell cell result.text table)
      if Rich.shown result.text == value then pure unit else open (Shown at at) cell
      writeRef resting (Just result.caret)

    decorate cell mark = do
      range <- selectionIn (cellId cell)
      when (range.start /= range.end) do
        props.onChange (Table.setCell cell (Rich.toggle mark (textOf cell) range).text table)
        open (Shown range.start range.end) cell

    onward { row, column } spot
      | column + 1 < columns = open spot { row, column: column + 1 }
      | row + 1 < rows = open spot { row: row + 1, column: 0 }
      | otherwise = do
          props.onChange (Table.addRow rows table)
          open spot { row: row + 1, column: 0 }

    back { row, column }
      | column > 0 = open AtEnd { row, column: column - 1 }
      | row > 0 = open AtEnd { row: row - 1, column: columns - 1 }
      | otherwise = pure unit

    isBlankRow row = Array.all (\column -> textOf { row, column } == "") (Array.range 0 (columns - 1))
    isBlank = Array.all isBlankRow (Array.range 0 (rows - 1))

    below cell
      | cell.row + 1 < rows = open AtEnd (cell { row = cell.row + 1 })
      | cell.row > 1 && isBlankRow cell.row = props.onLeaveDown (fromMaybe table (Table.dropRow cell.row table))
      | otherwise = do
          props.onChange (Table.addRow rows table)
          open AtEnd (cell { row = cell.row + 1 })

    onKey :: Cell -> KeyPress -> Maybe (Effect Unit)
    onKey cell press = if press.command then shortcut else plain
      where
      isStart = press.start == 0 && press.end == 0
      isEnd = press.start == press.end && press.end == length press.value

      shortcut = case toLower press.key of
        "z" -> Just (if press.shift then props.onRedo else props.onUndo)
        "y" -> Just props.onRedo
        "b" -> Just (decorate cell Bold)
        "i" -> Just (decorate cell Italic)
        "e" -> Just (decorate cell Code)
        "s" | press.shift -> Just (decorate cell Strike)
        "h" | press.shift -> Just (decorate cell Highlight)
        "enter" -> Just (props.onLeaveDown table)
        _ -> Nothing

      plain = case press.key of
        "Tab" -> Just (if press.shift then back cell else onward cell AtEnd)
        "Enter" -> Just (below cell)
        "Escape" -> Just props.onEscape
        "Backspace" | isStart && isBlank -> Just props.onRemove
        "ArrowLeft" | isStart && not press.shift -> Just (back cell)
        "ArrowRight" | isEnd && not press.shift && not (isLast cell) -> Just (onward cell (Shown 0 0))
        "ArrowUp" | press.first && not press.shift ->
          Just (if cell.row == 0 then props.onLeaveUp else open AtEnd (cell { row = cell.row - 1 }))
        "ArrowDown" | press.last && not press.shift ->
          Just (if cell.row + 1 == rows then props.onLeaveDown table else open AtEnd (cell { row = cell.row + 1 }))
        _ -> Nothing

    isLast cell = cell.row + 1 == rows && cell.column + 1 == columns

    content cell = if active == Just cell then editor cell else display cell

    display cell = R.div
      { className: "table-cell"
      , onClick: onPoint (Rich.shown (textOf cell)) \{ start, end } -> do
          open (Shown start end) cell
          props.onFocus
      , children: Markup.render (textOf cell)
      }

    editor cell = R.div
      { className: "table-cell block-editor"
      , children:
          [ R.div { className: "block-mirror", children: Markup.live (textOf cell) <> [ R.text " " ] }
          , R.textarea
              { id: cellId cell
              , value: Rich.shown (textOf cell)
              , rows: 1
              , spellCheck: false
              , onChange: onEdit (edited cell)
              , onKeyDown: keyHandler (onKey cell)
              , onCopy: copying cell
              , onCut: copying cell
              , onBlur: onLeave props.onLeave
              }
          ]
      }

    copying cell = onCopyRange \range -> Just (Rich.copied (textOf cell) range)

    headAt cell _ = R.th { key: keyed cell, children: [ content cell ] }
    cellAt cell _ = R.td { key: keyed cell, children: [ content cell ] }

    rowAt index cells = R.tr
      { key: show index
      , children: Array.mapWithIndex (cellAt <<< { row: index + 1, column: _ }) cells
      }

    button icon title effect = R.button
      { type: "button", title, onClick: handler_ effect, children: [ icon ] }

    insertRow cell = do
      props.onChange (Table.addRow cell.row table)
      open AtEnd (cell { row = cell.row + 1 })

    insertColumn cell = do
      props.onChange (Table.addColumn (cell.column + 1) table)
      open AtEnd (cell { column = cell.column + 1 })

    removeRow cell = case Table.dropRow cell.row table of
      Nothing -> props.onRemove
      Just new -> do
        props.onChange new
        open AtEnd (cell { row = min cell.row (Table.height new - 1) })

    removeColumn cell = case Table.dropColumn cell.column table of
      Nothing -> props.onRemove
      Just new -> do
        props.onChange new
        open AtEnd (cell { column = min cell.column (Table.width new - 1) })

    bar cell = R.div
      { className: "table-bar"
      , role: "toolbar"
      , onMouseDown: handler (preventDefault <<< stopPropagation) \_ -> pure unit
      , children:
          [ button Icon.rowAdd words.table.rowBelow (insertRow cell)
          , button Icon.columnAdd words.table.columnRight (insertColumn cell)
          , R.span { className: "toolbar-divider" }
          , button Icon.rowDrop words.table.removeRow (removeRow cell)
          , button Icon.columnDrop words.table.removeColumn (removeColumn cell)
          ]
      }

    grower name title effect = R.button
      { className: "table-grow " <> name
      , type: "button"
      , title
      , tabIndex: -1
      , onMouseDown: handler (preventDefault <<< stopPropagation) \_ -> pure unit
      , onClick: handler_ effect
      , children: [ Icon.plus ]
      }

    keyed :: Cell -> String
    keyed cell = show cell.row <> "/" <> show cell.column

  pure $ R.div
    { className: "table-block"
    , children:
        [ R.div
            { className: "table"
            , children:
                [ R.table_
                    [ R.thead_ [ R.tr_ (Array.mapWithIndex (headAt <<< { row: 0, column: _ }) table.head) ]
                    , R.tbody_ (Array.mapWithIndex rowAt table.rows)
                    ]
                ]
            }
        , grower "is-row" words.table.newRow do
            props.onChange (Table.addRow rows table)
            open AtEnd { row: rows, column: 0 }
            props.onFocus
        , grower "is-column" words.table.newColumn do
            props.onChange (Table.addColumn columns table)
            open AtEnd { row: 0, column: columns }
            props.onFocus
        , case active of
            Just cell -> bar cell
            Nothing -> empty
        ]
    }
