module Lainbit.View.Outliner.Block
  ( mkBlock
  ) where

import Prelude
import Prim hiding (Row)

import Data.Array as Array
import Data.Foldable (for_)
import Data.Maybe (Maybe(..), maybe)
import Data.String (Pattern(..), Replacement(..), replaceAll, trim)
import Effect (Effect)
import Lainbit.Dom (onDragOver, onPress, onSweep)
import Lainbit.Dom.Event (containing, preventing, stopping)
import Lainbit.Editor.Block (Content(..), contentOf, isWidget)
import Lainbit.Editor.Command as Command
import Lainbit.Editor.Focus as Focus
import Lainbit.Editor.Rows (flipTask, isOpen, letterCount, nesting, turned, wordCount)
import Lainbit.Format as Format
import Lainbit.Look as Look
import Lainbit.Markup as Markup
import Lainbit.Moment as Moment
import Lainbit.Numbered as Numbered
import Lainbit.Outline (Place(..), Row)
import Lainbit.Outline as Outline
import Lainbit.View.BlockMenu (mkBlockMenu)
import Lainbit.View.Icon as Icon
import Lainbit.View.MindMap as MindMap
import Lainbit.View.Outliner.Context (Context)
import Lainbit.View.Outliner.Drag (spotAt)
import Lainbit.View.Outliner.Marks as Marks
import Lainbit.View.Outliner.Prose (mkProse)
import Lainbit.View.Outliner.Widgets (mkWidgets)
import Lainbit.Words.Outliner (words)
import React.Basic (JSX, empty)
import React.Basic.DOM as R
import React.Basic.Events (handler_)

mkBlock :: Effect (Context -> Row -> JSX)
mkBlock = do
  blockMenu <- mkBlockMenu
  prose <- mkProse
  widgets <- mkWidgets
  let
    block ctx@{ session: { doc, folding, selection, editing }, drag } row = R.div
      { key: show row.id
      , className: Array.intercalate " " (Array.filter (_ /= "") (classes ctx row))
      , style: R.css { "--depth": row.indent }
      , onMouseDown: onPress (selection.press row.id) (ctx.commands.perform (Command.Extend row.id))
      , onMouseEnter: onSweep (selection.sweep row.id)
      , onDragOver: onDragOver \height -> drag.over (spotAt { height, isOpen: isOpen folding.collapsed row doc } row.id)
      , onDrop: preventing $ drag.release \moved spot -> for_ (Outline.relocate moved spot doc) editing.change
      , children:
          [ adder ctx row
          , grip ctx row
          , handleOf ctx row
          , lead ctx row
          , body ctx row
          , mapFor ctx row
          , if ctx.blockMenu.opened == Just row.id then menuFor ctx row else empty
          ]
      }

    body ctx row = case contentOf row of
      CodeBlock snippet -> widgets.code ctx row snippet
      TableBlock table -> widgets.table ctx row table
      SoundBlock sound -> widgets.sound ctx row sound
      PictureBlock picture -> widgets.picture ctx row picture
      Equation inner -> widgets.equation ctx row inner
      Prose -> prose ctx row

    menuFor { session: { doc, selection, cursor, editing }, blockMenu: menu } row = blockMenu
      { kind: if isWidget row then Nothing else Just (Format.kindOf row.text)
      , color: row.color
      , size: { words: wordCount (Outline.spanRows (Outline.single row.id) doc), letters: letterCount row }
      , onKind: \kind -> closing (editing.change (turned kind (Array.filter (\other -> other.id == row.id || Array.elem row.id selection.chosen) (Outline.spanRows chosen doc)) doc))
      , onColor: \color -> closing (editing.recolor chosen color)
      , onUp: closing (editing.change (Outline.moveSpan (-1) chosen doc))
      , onDown: closing (editing.change (Outline.moveSpan 1 chosen doc))
      , onDuplicate: closing (editing.change (Outline.duplicate chosen doc))
      , onRemove: closing (menu.forget *> editing.change (Outline.remove chosen doc) *> cursor.setFocus Focus.unselected)
      , onClose: menu.close
      }
      where
      chosen = selection.spanOf row.id
      closing effect = effect *> menu.close

  pure block

classes :: Context -> Row -> Array String
classes { session: { cursor, selection }, drag, blockMenu } row =
  [ "block"
  , if Format.isItem kind then "is-item" else ""
  , case kind of
      Format.Title -> "is-title"
      Format.Subtitle -> "is-subtitle"
      Format.Heading -> "is-heading"
      Format.Quote -> "is-quote"
      Format.Callout -> "is-callout"
      Format.Done -> "is-checked"
      _ -> ""
  , if cursor.isFocused row then "is-focused" else ""
  , maybe "" Look.paintOf row.color
  , if Array.elem row.id selection.chosen || blockMenu.opened == Just row.id then "is-selected" else ""
  , if map _.first drag.dragged == Just row.id then "is-dragged" else ""
  , case drag.drop of
      Just (Before id) | id == row.id -> "drop-above"
      Just (Inside id) | id == row.id -> "drop-inside"
      Just (After id) | id == row.id -> "drop-below"
      _ -> ""
  ]
  where
  kind = Format.kindOf row.text

lead :: Context -> Row -> JSX
lead { session: { doc, folding, editing } } row = case Format.kindOf row.text of
  Format.Task -> Marks.checkbox false (editing.mark row.id (flipTask row.text))
  Format.Done -> Marks.checkbox true (editing.mark row.id (flipTask row.text))
  Format.Bullet -> Marks.bullet (nesting row doc)
  Format.Number number -> Marks.numbered (Numbered.shownAt (nesting row doc) (trim number))
  Format.Toggle -> Marks.folder
    { isOpen: isOpen folding.collapsed row doc
    , isEmpty: not (Outline.hasChildren row.id doc)
    , onClick: if Outline.hasChildren row.id doc then folding.toggle row.id else editing.apply (Outline.addChild row.id doc)
    }
  Format.Callout -> Marks.callout
  Format.Moment _ -> maybe empty Markup.moment (Moment.read row.text)
  _ -> empty

handleOf :: Context -> Row -> JSX
handleOf { session: { doc, folding } } row = Marks.handle
  { foldable: Outline.hasChildren row.id doc && Format.kindOf row.text /= Format.Toggle
  , isCollapsed: Array.elem row.id folding.collapsed
  , onToggle: folding.toggle row.id
  }

grip :: Context -> Row -> JSX
grip { session: { cursor, selection }, drag, blockMenu } row = R.button
  { className: "grip"
  , type: "button"
  , title: words.handle
  , draggable: true
  , onMouseDown: stopping (pure unit)
  , onDragStart: handler_ (drag.start (selection.spanOf row.id))
  , onDragEnd: handler_ drag.stop
  , onClick: handler_ do
      unless (Array.elem row.id selection.chosen) (cursor.setFocus Focus.unselected)
      blockMenu.show row.id
  , children: [ Icon.grip ]
  }

adder :: Context -> Row -> JSX
adder { session: { doc, editing } } row = R.button
  { className: "adder"
  , type: "button"
  , title: words.addBelow
  , tabIndex: -1
  , onMouseDown: containing (pure unit)
  , onClick: handler_ (editing.openCommands (if row.text == "" then { doc, caret: { id: row.id, offset: 0 } } else Outline.insertAfter row.id "" doc))
  , children: [ Icon.plus ]
  }

mapFor :: Context -> Row -> JSX
mapFor { session: { doc, folding } } row
  | MindMap.isMap row && Outline.hasChildren row.id doc =
      if Array.elem row.id folding.collapsed then MindMap.mindMap
        { root: Markup.renderWith Markup.plainLook (trim (replaceAll (Pattern "#map") (Replacement "") (Format.body row.text)))
        , branches: MindMap.branchesOf row.id doc
        , render: \text -> Markup.renderWith Markup.plainLook (Format.body text)
        , onList: folding.toggle row.id
        }
      else R.button
        { type: "button"
        , className: "mind-show"
        , onClick: handler_ (folding.toggle row.id)
        , children: [ Icon.branches, R.text words.picture.map ]
        }
  | otherwise = empty
