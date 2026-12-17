module Lainbit.View.Outliner.Commands
  ( Env
  , Commands
  , commands
  ) where

import Prelude
import Prim hiding (Row)

import Control.Alt ((<|>))
import Data.Array as Array
import Data.Foldable (for_)
import Data.Maybe (Maybe(..), maybe)
import Data.String (trim)
import Data.String.CodeUnits (length)
import Effect (Effect)
import Lainbit.Code.Snippet as Snippet
import Lainbit.Completion (Item)
import Lainbit.Completion as Completion
import Lainbit.Dom (focusTitle)
import Lainbit.Dom.Caret (KeyPress)
import Lainbit.Dom.Event (Press)
import Lainbit.Editor.Command (Command)
import Lainbit.Editor.Command as Command
import Lainbit.Editor.Focus (Menu)
import Lainbit.Editor.Focus as Focus
import Lainbit.Editor.Rows (followed, textOf)
import Lainbit.Format as Format
import Lainbit.Global (copyText)
import Lainbit.History as History
import Lainbit.Outline (Row, RowId)
import Lainbit.Outline as Outline
import Lainbit.Table as Table
import Lainbit.View.Outliner.Edits (Edits)
import Lainbit.View.Outliner.Formatting (decorate, format, turnHere)

type Env =
  { edits :: Edits
  , today :: String
  , pages :: Array String
  , openMenu :: RowId -> Effect Unit
  , askLink :: Effect Unit
  , onNewPage :: (String -> Effect Unit) -> Effect Unit
  , pickPicture :: Boolean -> RowId -> Effect Unit
  }

type Commands =
  { perform :: Command -> Effect Unit
  , choose :: Row -> Item -> Effect Unit
  , choices :: Array Item
  , showsMenu :: Menu -> Boolean
  , onKey :: Row -> KeyPress -> Maybe (Effect Unit)
  , onSelectionKey :: Press -> Maybe (Effect Unit)
  }

commands :: Env -> Commands
commands { edits, today, pages, openMenu, askLink, onNewPage, pickPicture } =
  { perform, choose, choices, showsMenu, onKey, onSelectionKey }
  where
  doc = edits.doc
  menu = edits.focus.menu

  choices = maybe [] (Completion.items today pages <<< _.match) menu

  showsMenu open = not (Array.null choices) || (open.match.trigger == Completion.Command && length open.match.query <= 12)

  perform :: Command -> Effect Unit
  perform = case _ of
    Command.Undo -> edits.travel History.undo
    Command.Redo -> edits.travel History.redo
    Command.Fold id -> edits.toggle id
    Command.FoldAll -> edits.toggleAll
    Command.Mark id text -> edits.mark id text
    Command.AskLink -> askLink
    Command.TurnHere kind row -> turnHere edits kind row
    Command.Decorate style -> decorate edits style
    Command.Reshape shape -> format edits (Command.shapeOf shape)
    Command.OpenBlockMenu id -> openMenu id
    Command.Select chosen -> edits.setFocus (Focus.selected chosen)
    Command.Extend id -> edits.setFocus (Focus.extended id)
    Command.Unselect -> edits.setFocus Focus.unselected
    Command.Restructure id step -> edits.restructure id step
    Command.Apply step -> edits.apply step
    Command.Replace altered spotted -> edits.replace altered spotted
    Command.Change altered -> edits.change altered
    Command.MoveTo spotted -> edits.moveTo spotted
    Command.Land spot spotted -> edits.land spot spotted
    Command.FocusTitle -> focusTitle edits.outline
    Command.PointMenu index -> edits.setFocus (Focus.menuAt index)
    Command.Choose row item -> choose row item
    Command.CloseMenu -> edits.setFocus Focus.closedMenu
    Command.Copy text -> copyText text
    Command.Then first next -> perform first *> perform next

  onKey row press = map perform (fromMenu <|> Command.blockKey { row, doc, visible: edits.shown, collapsed: edits.collapsed } press)
    where
    fromMenu = case menu of
      Just open | showsMenu open -> Command.menuKey row choices open press
      _ -> Nothing

  onSelectionKey press = do
    chosen <- edits.focus.selection
    spanned <- edits.span
    map perform (Command.selectionKey { selection: chosen, span: spanned, doc, visible: edits.shown } press)

  choose row item = for_ menu \open -> do
    let
      rest = Completion.accept "" open.match item row.text
      withoutTrigger = Outline.setText row.id rest.text doc
      accepted newName = do
        let result = Completion.accept newName open.match item row.text
        edits.replace (Outline.setText row.id result.text doc) { id: row.id, offset: result.caret }
      stayOn altered = edits.replace altered { id: row.id, offset: length (textOf row.id altered) }
      created text
        | trim (Format.body rest.text) == "" = { doc: Outline.setText row.id text doc, caret: { id: row.id, offset: 0 } }
        | otherwise = Outline.insertAfter row.id text withoutTrigger
    case item.action of
      Completion.NewPage -> onNewPage accepted
      Completion.Quiz -> for_ (Outline.quiz row.id rest.text doc) edits.apply
      Completion.NewTable -> edits.apply (followed (created (Table.toText Table.empty)))
      Completion.NewCode language -> edits.apply (followed (created (Snippet.toText { language, code: "" })))
      Completion.NewPicture isCamera -> do
        edits.change withoutTrigger
        pickPicture isCamera row.id
      Completion.Paint color -> stayOn (Outline.setColor row.id color withoutTrigger)
      Completion.Duplicate -> stayOn (Outline.duplicate (Outline.single row.id) withoutTrigger)
      Completion.Erase -> do
        let
          left = Outline.remove (Outline.single row.id) withoutTrigger
          first = (\next -> { id: next.id, offset: 0 }) <$> Array.head left.rows
        edits.change left
        for_ (Outline.caretAbove row.id edits.shown <|> first) (edits.moveIn left)
      _ -> accepted ""
