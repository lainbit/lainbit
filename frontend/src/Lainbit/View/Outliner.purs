module Lainbit.View.Outliner (Props, Header, Live, LiveNote, mkOutliner) where

import Prelude

import Data.Array as Array
import Data.Foldable (for_)
import Data.Maybe (Maybe(..), isJust, maybe)
import Effect (Effect)
import Foreign.Object (Object)
import Foreign.Object as Object
import Lainbit.Api as Api
import Lainbit.Autosave (SaveState(..))
import Lainbit.Dom (focusAt, foldsOf, isAwaited, isNarrow, keepFolds, onBlockKey, onBlockPaste, onLooseHistory, onPageHide, onPressOutside, pageTitle, placeMenu, reveal)
import Lainbit.Editor.Focus (Landing(..))
import Lainbit.Editor.Focus as Focus
import Lainbit.Editor.Notebook (useNotebook)
import Lainbit.Editor.Rows (isFolded, opening, wordCount)
import Lainbit.Format as Format
import Lainbit.History as History
import Lainbit.Outline (Doc, Edit, RowId)
import Lainbit.Outline as Outline
import Lainbit.Properties (Properties)
import Lainbit.Properties as Properties
import Lainbit.Rich (Mark(..))
import Lainbit.Route (todayIso)
import Lainbit.Types (Backlink)
import Lainbit.View.Finish (listFinish)
import Lainbit.View.Outliner.Block (mkBlock)
import Lainbit.View.Outliner.Ids (outlineId)
import Lainbit.View.Outliner.MenuReturn (useBlockMenu)
import Lainbit.View.Outliner.Commands (commands)
import Lainbit.View.Outliner.Drag (useDrag)
import Lainbit.View.Outliner.Formatting (decorate, format, insertCode)
import Lainbit.View.Outliner.Paste (pasteBeside, pickPicture, recordSound)
import Lainbit.View.Outliner.SelectionBar (selectionBar)
import Lainbit.View.Outliner.Session (MathSpot, Session, useSession)
import Lainbit.View.Toolbar (Actions, toolbar)
import Lainbit.Words.Outliner (words)
import React.Basic (JSX, Ref, empty)
import React.Basic.DOM as R
import React.Basic.Events (handler_)
import React.Basic.Hooks (Component, component, readRef, useEffect, useEffectAlways, useEffectOnce, useLayoutEffect, useState, useState', writeRef, (/\))
import React.Basic.Hooks as React

type Props =
  { name :: String
  , pages :: Array String
  , onError :: String -> Effect Unit
  , onSaved :: Effect Unit
  , onRenamed :: { from :: String, to :: String } -> Effect Unit
  , onRemoved :: String -> Effect Unit
  , onNewPage :: (String -> Effect Unit) -> Effect Unit
  , live :: Live
  , tools :: Boolean
  , eager :: Boolean
  , tone :: Properties -> String
  , header :: Header -> JSX
  , footer :: Array Backlink -> JSX
  }

type Header =
  { properties :: Properties
  , set :: Properties.Property -> Maybe String -> Effect Unit
  , rename :: String -> Effect Unit
  , remove :: Effect Unit
  , write :: Effect Unit
  , enter :: Effect Unit
  , runAll :: Maybe (Effect Unit)
  }

type Live = Ref (Object LiveNote)

type LiveNote =
  { edit :: (Doc -> Doc) -> Effect Unit
  , insert :: (Maybe RowId -> Doc -> Edit) -> Effect Unit
  , rename :: String -> Effect Unit
  , remove :: Effect Unit
  , settle :: Effect Unit
  }

mkOutliner :: Component Props
mkOutliner = do
  block <- mkBlock
  today <- todayIso
  component "Outliner" \{ name, pages, onError, onSaved, onRenamed, onRemoved, onNewPage, live, tools, eager, tone, header, footer } -> React.do
    loaded /\ setLoaded <- useState' Nothing
    mathSpot /\ setMathSpot <- useState' (Nothing :: Maybe MathSpot)
    linkRequests /\ setLinkRequests <- useState 0
    let spotMath = setMathSpot <<< Just
    session <- useSession { name, onError, onSaved, onSpot: spotMath }
    blockMenu <- useBlockMenu session
    drag <- useDrag
    notebook <- useNotebook name

    let
      { doc, page, cursor, folding, editing } = session
      selection = cursor.focus.selection

      foldedTexts = map _.text (Array.filter (\row -> isFolded folding.collapsed row doc) doc.rows)

      rename to = page.rename to do
        keepFolds name []
        keepFolds to foldedTexts
        onRenamed { from: name, to }

      remove = page.remove do
        keepFolds name []
        onRemoved name

    useEffectOnce do
      Api.run onError (Api.page name) \loadedPage -> do
        let initial = Outline.fromBlocks loadedPage.blocks
        page.start initial
        folds <- foldsOf name
        folding.setFolded (map _.id (Array.filter (\row -> Array.elem row.text folds && Outline.hasChildren row.id initial) initial.rows))
        setLoaded (Just loadedPage)
        small <- isNarrow
        awaited <- isAwaited name
        if awaited then editing.apply (opening initial)
        else when (tools && eager && not small && Outline.isBlank initial) do
            for_ (Array.head initial.rows) \row -> cursor.land Quietly { id: row.id, offset: 0 }
      stopListening <- onPageHide page.flush
      pure do
        stopListening
        page.flush

    React.useLayoutEffectAlways do
      let note = { edit: editing.edit, insert: editing.insert, rename, remove, settle: page.flush }
      for_ loaded \_ -> (readRef live >>= writeRef live <<< Object.insert name note)
      pure (readRef live >>= writeRef live <<< Object.delete name)

    useEffect { isLoaded: isJust loaded, foldedTexts } do
      when (isJust loaded) (keepFolds name foldedTexts)
      pure (pure unit)

    useEffectAlways do
      if tools then onLooseHistory (editing.travel History.undo) (editing.travel History.redo)
      else pure (pure unit)

    useEffect (isJust selection) do
      if isJust selection then onPressOutside (cursor.setFocus Focus.unselected)
      else pure (pure unit)

    useLayoutEffect selection do
      for_ selection \_ -> focusAt (outlineId name) 0
      pure (pure unit)

    useLayoutEffect (map (\open -> { selected: open.selected, query: open.match.query }) cursor.focus.menu) do
      placeMenu "completions"
      reveal "chosen-completion"
      pure (pure unit)

    let
      context =
        { session
        , commands: commands
            { session
            , today
            , pages
            , openMenu: blockMenu.open
            , askLink: setLinkRequests (_ + 1)
            , onNewPage
            , pickPicture: pickPicture session
            , recordSound: recordSound session
            }
        , drag
        , blockMenu
        , notebook
        , mathSpot
        , setMathSpot: spotMath
        , linkRequests
        }

    pure case loaded of
      Nothing -> empty
      Just shownPage -> R.div
        { className: "writing " <> tone doc.properties
        , children:
            [ header
                { properties: doc.properties
                , set: \key value -> editing.change (Outline.setProperty key value doc)
                , rename
                , remove
                , write: editing.writeFirst
                , enter: editing.enterFirst
                , runAll: if Array.null (notebook.languages doc) then Nothing else Just (notebook.runAll doc)
                }
            , if tools then toolbar (saveLabel page.saveState) (toolbarActions session) else empty
            , R.div
                { id: outlineId name
                , className: "outline"
                , tabIndex: -1
                , onKeyDown: onBlockKey context.commands.onSelectionKey
                , onPaste: onBlockPaste (pasteBeside session)
                , children: map (block context) session.visible.rows
                }
            , selectionBarView session
            , finishing session
            , if tools then writeHere session else empty
            , footer shownPage.backlinks
            ]
        }

toolbarActions :: Session -> Actions
toolbarActions session@{ editing } =
  { bold: decorate session Bold
  , italic: decorate session Italic
  , highlight: decorate session Highlight
  , code: insertCode session
  , task: format session Format.task
  , card: format session Format.card
  , formula: format session Format.formula
  , link: format session Format.link
  , outdent: editing.shift Outline.outdentRow
  , indent: editing.shift Outline.indentRow
  , undo: editing.travel History.undo
  , redo: editing.travel History.redo
  }

selectionBarView :: Session -> JSX
selectionBarView { doc, cursor, selection, editing } = case selection.span of
  Nothing -> empty
  Just chosen -> selectionBar
    { blocks: Array.length selection.chosen
    , wordCount: wordCount (Outline.spanRows chosen doc)
    , onColor: editing.recolor chosen
    , onDuplicate: editing.change (Outline.duplicate chosen doc)
    , onRemove: editing.change (Outline.remove chosen doc) *> cursor.setFocus Focus.unselected
    , onClose: cursor.setFocus Focus.unselected
    }

finishing :: Session -> JSX
finishing { name, doc, editing } = case editing.finished of
  Just { id, kept } | kept || isJust (Outline.finishedList id doc) -> listFinish
    { count: maybe 0 (\list -> Array.length list.items) (Outline.finishedList id doc)
    , kept
    , keep: for_ (Outline.finishedList id doc) \list -> do
        editing.change (Outline.recallList (words.recall (pageTitle name)) list doc)
        editing.setFinished (Just { id, kept: true })
    , close: editing.setFinished Nothing
    }
  _ -> empty

writeHere :: Session -> JSX
writeHere { doc, editing } = R.button
  { className: "write-here"
  , title: words.writeAtEnd
  , type: "button"
  , onClick: handler_ editing.writeAtEnd
  , children: [ R.text (if endsBlank then "" else words.writeHere) ]
  }
  where
  endsBlank = map _.text (Array.last doc.rows) == Just ""

saveLabel :: SaveState -> String
saveLabel = case _ of
  Saved -> words.saved
  Unsaved -> words.saving
  Failed -> words.unsaved
