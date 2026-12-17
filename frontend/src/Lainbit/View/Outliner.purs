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
import Lainbit.View.Outliner.BlockMenuState (useBlockMenuState)
import Lainbit.View.Outliner.Commands (commands)
import Lainbit.View.Outliner.Document (useDocument)
import Lainbit.View.Outliner.Drag (useDrag)
import Lainbit.View.Outliner.Edits (Edits, MathSpot, useEdits)
import Lainbit.View.Outliner.Formatting (decorate, format, insertCode)
import Lainbit.View.Outliner.Paste (pasteBeside, pickPicture)
import Lainbit.View.Outliner.SelectionBar (selectionBar)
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
    document <- useDocument { name, onError, onSaved }
    edits <- useEdits { name, document, onSpot: setMathSpot <<< Just }
    drag <- useDrag
    notebook <- useNotebook name

    let
      doc = edits.doc
      selection = edits.focus.selection

      foldedTexts = map _.text (Array.filter (\row -> isFolded edits.collapsed row doc) doc.rows)

      rename to = document.rename to do
        keepFolds name []
        keepFolds to foldedTexts
        onRenamed { from: name, to }

      remove = document.remove do
        keepFolds name []
        onRemoved name

    useEffectOnce do
      Api.run onError (Api.page name) \page -> do
        let initial = Outline.fromBlocks page.blocks
        document.start initial
        folds <- foldsOf name
        edits.setFolded (map _.id (Array.filter (\row -> Array.elem row.text folds && Outline.hasChildren row.id initial) initial.rows))
        setLoaded (Just page)
        small <- isNarrow
        awaited <- isAwaited name
        when tools
          if awaited then edits.apply (opening initial)
          else when (eager && not small && Outline.isBlank initial) do
            for_ (Array.head initial.rows) \row -> edits.moveTo { id: row.id, offset: 0 }
      stopListening <- onPageHide document.flush
      pure do
        stopListening
        document.flush

    React.useLayoutEffectAlways do
      let note = { edit: edits.edit, insert: edits.insert, rename, remove, settle: document.flush }
      for_ loaded \_ -> (readRef live >>= writeRef live <<< Object.insert name note)
      pure (readRef live >>= writeRef live <<< Object.delete name)

    useEffect { isLoaded: isJust loaded, foldedTexts } do
      when (isJust loaded) (keepFolds name foldedTexts)
      pure (pure unit)

    useEffectAlways do
      if tools then onLooseHistory (edits.travel History.undo) (edits.travel History.redo)
      else pure (pure unit)

    useEffect (isJust selection) do
      if isJust selection then onPressOutside (edits.setFocus Focus.unselected)
      else pure (pure unit)

    useLayoutEffect selection do
      for_ selection \_ -> focusAt edits.outline 0
      pure (pure unit)

    blockMenu <- useBlockMenuState { caret: edits.focus.caret, area: edits.area, outline: edits.outline, backTo: edits.backTo }

    useLayoutEffect (map (\open -> { selected: open.selected, query: open.match.query }) edits.focus.menu) do
      placeMenu "completions"
      reveal "chosen-completion"
      pure (pure unit)

    let
      askLink = setLinkRequests (_ + 1)

      context =
        { name
        , edits
        , commands: commands
            { edits
            , today
            , pages
            , openMenu: blockMenu.open
            , askLink
            , onNewPage
            , pickPicture: pickPicture document
            }
        , drag
        , blockMenu
        , notebook
        , dueIds: document.dueIds
        , mathSpot
        , setMathSpot: setMathSpot <<< Just
        , linkRequests
        , askLink
        }

    pure case loaded of
      Nothing -> empty
      Just page -> R.div
        { className: "writing " <> tone doc.properties
        , children:
            [ header
                { properties: doc.properties
                , set: \key value -> edits.change (Outline.setProperty key value doc)
                , rename
                , remove
                , write: edits.writeFirst
                , enter: edits.enterFirst
                , runAll: if Array.null (notebook.languages doc) then Nothing else Just (notebook.runAll doc)
                }
            , if tools then toolbar (saveLabel document.saveState) (toolbarActions edits) else empty
            , R.div
                { id: edits.outline
                , className: "outline"
                , tabIndex: -1
                , onKeyDown: onBlockKey context.commands.onSelectionKey
                , onPaste: onBlockPaste (pasteBeside edits)
                , children: map (block context) edits.shown.rows
                }
            , selectionBarView edits
            , finishing name edits
            , if tools then writeHere edits else empty
            , footer page.backlinks
            ]
        }

toolbarActions :: Edits -> Actions
toolbarActions edits =
  { bold: decorate edits Bold
  , italic: decorate edits Italic
  , highlight: decorate edits Highlight
  , code: insertCode edits
  , task: format edits Format.task
  , card: format edits Format.card
  , formula: format edits Format.formula
  , link: format edits Format.link
  , outdent: edits.shift Outline.outdentRow
  , indent: edits.shift Outline.indentRow
  , undo: edits.travel History.undo
  , redo: edits.travel History.redo
  }

selectionBarView :: Edits -> JSX
selectionBarView edits = case edits.span of
  Nothing -> empty
  Just chosen -> selectionBar
    { blocks: Array.length edits.chosen
    , wordCount: wordCount (Outline.spanRows chosen edits.doc)
    , onColor: edits.recolor chosen
    , onDuplicate: edits.change (Outline.duplicate chosen edits.doc)
    , onRemove: edits.change (Outline.remove chosen edits.doc) *> edits.setFocus Focus.unselected
    , onClose: edits.setFocus Focus.unselected
    }

finishing :: String -> Edits -> JSX
finishing name edits = case edits.finished of
  Just { id, kept } | kept || isJust (Outline.finishedList id edits.doc) -> listFinish
    { count: maybe 0 (\list -> Array.length list.items) (Outline.finishedList id edits.doc)
    , kept
    , keep: for_ (Outline.finishedList id edits.doc) \list -> do
        edits.change (Outline.recallList (words.recall (pageTitle name)) list edits.doc)
        edits.setFinished (Just { id, kept: true })
    , close: edits.setFinished Nothing
    }
  _ -> empty

writeHere :: Edits -> JSX
writeHere edits = R.button
  { className: "write-here"
  , title: words.writeAtEnd
  , type: "button"
  , onClick: handler_ edits.writeAtEnd
  , children: [ R.text (if endsBlank then "" else words.writeHere) ]
  }
  where
  endsBlank = map _.text (Array.last edits.doc.rows) == Just ""

saveLabel :: SaveState -> String
saveLabel = case _ of
  Saved -> words.saved
  Unsaved -> words.saving
  Failed -> words.unsaved
