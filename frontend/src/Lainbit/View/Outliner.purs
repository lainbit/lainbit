module Lainbit.View.Outliner (Props, Header, Live, LiveNote, mkOutliner) where

import Prelude
import Lainbit.Dom.Event (containing, fromSynthetic, isShifted, prevent, preventing, stopping)
import Prim hiding (Row)

import Control.Alt ((<|>))
import Data.Array as Array
import Data.Foldable (for_)
import Data.Int as Int
import Data.Map as Map
import Data.Maybe (Maybe(..), fromMaybe, isJust, maybe)
import Data.String (Pattern(..), Replacement(..), replaceAll, split, trim)
import Data.String.CodeUnits (length)
import Effect (Effect)
import Effect.Aff (launchAff_)
import Effect.Class (liftEffect)
import Effect.Timer (TimeoutId, setTimeout)
import Effect.Uncurried (mkEffectFn1, runEffectFn1)
import Foreign.Object (Object)
import Foreign.Object as Object
import Lainbit.Api as Api
import Lainbit.Autosave (SaveState(..))
import Lainbit.Autosave as Autosave
import Lainbit.Code as Code
import Lainbit.Code.Snippet (Snippet)
import Lainbit.Code.Snippet as Snippet
import Lainbit.Completion as Completion
import Lainbit.Device.Cards (cardsIn)
import Lainbit.Dom (Range, focusAt, focusTitle, foldsOf, isAwaited, isNarrow, keepFolds, keyHandler, landOn, liftIntoView, onBlockKey, onBlockPaste, onCopyRange, onDragOver, onEdit, onEscape, onLeave, onLooseHistory, onPageHide, onPasteLines, onPoint, onPress, onPressOutside, onSweep, pageTitle, placeMenu, reveal, selectAt, selectionIn)
import Lainbit.Editor.Block (Content(..), contentOf, isWidget)
import Lainbit.Editor.Command (Command)
import Lainbit.Editor.Command as Command
import Lainbit.Editor.Focus (Landing(..))
import Lainbit.Editor.Focus as Focus
import Lainbit.Editor.Notebook (cellsUpTo, useNotebook)
import Lainbit.Editor.Rows (cleared, familyOf, flipTask, followed, headingLevel, isFolded, isOpen, letterCount, linkSpan, nesting, opening, prefixLength, recolored, rowOf, textOf, turned, unlinked, wordCount)
import Lainbit.Format as Format
import Lainbit.Global (copyText, now)
import Lainbit.History as History
import Lainbit.Look as Look
import Lainbit.Markup as Markup
import Lainbit.Moment as Moment
import Lainbit.Numbered as Numbered
import Lainbit.Outline (Caret, Doc, Edit, Place(..), Row, RowId, Span)
import Lainbit.Outline as Outline
import Lainbit.Picture (Picture)
import Lainbit.Picture as Picture
import Lainbit.Properties (Properties)
import Lainbit.Properties as Properties
import Lainbit.Rich (Mark(..))
import Lainbit.Rich as Rich
import Lainbit.Route (todayIso)
import Lainbit.Stage as Stage
import Lainbit.Table (Table)
import Lainbit.Table as Table
import Lainbit.Types (Backlink)
import Lainbit.View.BlockMenu (mkBlockMenu)
import Lainbit.View.Bubble (mkBubble)
import Lainbit.View.Finish (listFinish)
import Lainbit.View.Icon as Icon
import Lainbit.View.MindMap as MindMap
import Lainbit.View.Outliner.CardTag (cardTag)
import Lainbit.View.Outliner.Completions (completions)
import Lainbit.View.Outliner.Contents (contents)
import Lainbit.View.Outliner.Equation (equation, mathPanel)
import Lainbit.View.Outliner.LinkCard (linkCard)
import Lainbit.View.Outliner.Marks as Marks
import Lainbit.View.Outliner.SelectionBar (selectionBar)
import Lainbit.View.Picture (mkPicture)
import Lainbit.View.Table (mkTable)
import Lainbit.View.Toolbar (toolbar)
import Lainbit.Words.Notes (words)
import React.Basic (JSX, Ref, empty)
import React.Basic.DOM as R
import React.Basic.Events (handler_)
import React.Basic.Hooks (Component, component, readRef, useEffect, useEffectAlways, useEffectOnce, useLayoutEffect, useRef, useState, useState', writeRef, (/\))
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

type MathSpot = { id :: RowId, value :: String, caret :: Int }

mkOutliner :: Component Props
mkOutliner = do
  codeEditor <- Code.mkCodeEditor
  bubble <- mkBubble
  blockMenu <- mkBlockMenu
  tableEditor <- mkTable
  pictureView <- mkPicture
  today <- todayIso
  component "Outliner" \{ name, pages, onError, onSaved, onRenamed, onRemoved, onNewPage, live, tools, eager, tone, header, footer } -> React.do
    loaded /\ setLoaded <- useState' Nothing
    history /\ setHistory <- useState (History.start (Outline.fromBlocks []))
    focus /\ setFocus <- useState Focus.none
    typingIn /\ setTypingIn <- useState' (Nothing :: Maybe RowId)
    dueIds /\ setDueIds <- useState' ([] :: Array String)
    mathSpot /\ setMathSpot <- useState' (Nothing :: Maybe MathSpot)
    collapsed /\ setCollapsed <- useState ([] :: Array RowId)
    saveState /\ setSaveState <- useState' Saved
    opened /\ setOpened <- useState' (Nothing :: Maybe RowId)
    dragged /\ setDragged <- useState' (Nothing :: Maybe Span)
    drop /\ setDrop <- useState' (Nothing :: Maybe Place)
    finished /\ setFinished <- useState' (Nothing :: Maybe { id :: RowId, kept :: Boolean })
    linkRequests /\ setLinkRequests <- useState 0
    target <- useRef name
    pending <- useRef (Nothing :: Maybe Doc)
    timer <- useRef (Nothing :: Maybe TimeoutId)
    saving <- useRef false
    landing <- useRef Stay
    pressed <- useRef (Nothing :: Maybe RowId)
    lastTyped <- useRef 0.0
    resting <- useRef (Nothing :: Maybe Caret)
    lastSwap <- useRef (Nothing :: Maybe { id :: RowId, without :: String, literal :: { text :: String, caret :: Int } })
    styles <- useRef ([] :: Array Mark)
    latest <- useRef (Outline.fromBlocks [])
    menuReturn <- useRef (Nothing :: Maybe { id :: RowId, range :: Range })
    useEffectAlways (writeRef latest history.current *> pure (pure unit))
    notebook <- useNotebook name

    let
      doc = history.current
      caret = focus.caret
      menu = focus.menu
      selection = focus.selection

      rowId id = name <> "/" <> show id
      outlineId = name <> "/outline"

      saver =
        { refs: { pending, timer, saving }
        , save: \saved -> do
            current <- liftEffect (readRef target)
            void (Api.savePage current (Outline.toBlocks saved))
            when (Array.any Outline.isCard saved.rows) (Api.dueCards >>= liftEffect <<< setDueIds <<< map _.cardId)
        , setSaveState
        , onError
        , onSaved
        }

      land spot spotted = do
        writeRef landing spot
        writeRef styles []
        setFocus (Focus.landed spotted)

      moveTo spotted = moveIn doc spotted

      backTo { id, range } =
        let
          text = textOf id doc
        in
          land (Shown range.start range.end) { id, offset: prefixLength text + (Rich.sourceRange (Format.body text) range).end }

      moveIn current spotted = land (At at at) spotted
        where
        at = max 0 (spotted.offset - maybe 0 (prefixLength <<< _.text) (rowOf spotted.id current))

      unfoldTo id current = do
        let hiding = Outline.ancestors id current
        setCollapsed (Array.filter (\folded -> not (Array.elem folded hiding)))

      change altered = do
        let new = Outline.renumber doc altered
        setHistory (History.record new)
        setTypingIn Nothing
        Autosave.schedule saver new

      replace altered spotted = change altered *> moveIn altered spotted

      typeIn id new = do
        moment <- now
        previous <- readRef lastTyped
        writeRef lastTyped moment
        let
          spaces text = Array.length (split (Pattern " ") text)
          startsWord = spaces (textOf id new) > spaces (textOf id doc)
        setHistory (if typingIn == Just id && moment - previous < 900.0 && not startsWord then History.replaceCurrent new else History.record new)
        setTypingIn (Just id)
        setFinished Nothing
        Autosave.schedule saver new

      apply :: Edit -> Effect Unit
      apply step = do
        change step.doc
        unfoldTo step.caret.id step.doc
        moveIn step.doc step.caret

      restructure id step = for_ step \moved -> do
        shown <- selectionIn (rowId id)
        change moved.doc
        unfoldTo id moved.doc
        land (Shown shown.start shown.end) { id, offset: moved.caret.offset }

      edit alter = do
        let altered = alter doc
        when (Outline.toBlocks altered /= Outline.toBlocks doc) (change altered)

      insert step = apply (step (map _.id caret) doc)

      rename to = Autosave.exclusively saver doc (Api.renamePage name to) \_ -> do
        writeRef target to
        writeRef saving false
        Autosave.flush saver
        keepFolds name []
        keepFolds to foldedTexts
        onRenamed { from: name, to }

      remove = Autosave.exclusively saver doc (Api.removePage name) \_ -> do
        keepFolds name []
        onRemoved name

      foldedTexts = map _.text (Array.filter (\row -> isFolded collapsed row doc) doc.rows)

      mark id text = do
        let new = Outline.setText id text doc
        change new
        case Outline.finishedList id new of
          Just _ -> setFinished (Just { id, kept: false }) *> Stage.shower
          Nothing -> setFinished Nothing *> when (Format.kindOf text == Format.Done) Stage.petalsFrom

      travel step = for_ (step history) \moved -> do
        setFinished Nothing
        setHistory \_ -> moved
        setTypingIn Nothing
        setFocus Focus.closedMenu
        Autosave.schedule saver moved.current
        for_ (Outline.changedAt doc moved.current) \spotted -> do
          unfoldTo spotted.id moved.current
          moveIn moved.current spotted

    useEffectOnce do
      Api.run (const (pure unit)) Api.dueCards (setDueIds <<< map _.cardId)
      pure (pure unit)

    useEffectOnce do
      Api.run onError (Api.page name) \page -> do
        let initial = Outline.fromBlocks page.blocks
        setHistory \_ -> History.start initial
        folds <- foldsOf name
        setCollapsed \_ -> map _.id (Array.filter (\row -> Array.elem row.text folds && Outline.hasChildren row.id initial) initial.rows)
        setLoaded (Just page)
        small <- isNarrow
        awaited <- isAwaited name
        when tools
          if awaited then apply (opening initial)
          else when (eager && not small && Outline.isBlank initial) do
            for_ (Array.head initial.rows) \row -> moveTo { id: row.id, offset: 0 }
      stopListening <- onPageHide (Autosave.flush saver)
      pure do
        stopListening
        Autosave.flush saver

    React.useLayoutEffectAlways do
      let note = { edit, insert, rename, remove, settle: Autosave.flush saver }
      for_ loaded \_ -> (readRef live >>= writeRef live <<< Object.insert name note)
      pure (readRef live >>= writeRef live <<< Object.delete name)

    useLayoutEffect { caret, moves: focus.moves } do
      for_ caret \spotted -> do
        spot <- readRef landing
        writeRef landing Stay
        let
          source = Format.body (textOf spotted.id doc)
          visibleAt = Rich.shownAt source
          area = rowId spotted.id
        case spot of
          Stay -> pure unit
          Shown start end -> do
            writeRef resting Nothing
            selectAt area start end
            setMathSpot (Just { id: spotted.id, value: Rich.shown source, caret: end })
          At start end -> do
            writeRef resting (if start == end then Just { id: spotted.id, offset: start } else Nothing)
            selectAt area (visibleAt start) (visibleAt end)
            setMathSpot (Just { id: spotted.id, value: Rich.shown source, caret: visibleAt end })
          OnFirstLine -> landOn area false
          OnLastLine -> landOn area true
      pure (pure unit)

    useEffect { isLoaded: isJust loaded, foldedTexts } do
      when (isJust loaded) (keepFolds name foldedTexts)
      pure (pure unit)

    React.useEffectAlways do
      if tools then onLooseHistory (travel History.undo) (travel History.redo)
      else pure (pure unit)

    useEffect (isJust selection) do
      if isJust selection then onPressOutside (setFocus Focus.unselected)
      else pure (pure unit)

    useLayoutEffect selection do
      for_ selection \_ -> focusAt outlineId 0
      pure (pure unit)

    useEffect opened do
      if opened == Nothing then pure (pure unit)
      else do
        focusAt "block-menu" 0
        focusAt "block-search" 0
        liftIntoView "block-menu"
        onEscape (setOpened Nothing *> returnFromMenu menuReturn backTo (focusAt outlineId 0))

    useLayoutEffect (map (\open -> { selected: open.selected, query: open.match.query }) menu) do
      placeMenu "completions"
      reveal "chosen-completion"
      pure (pure unit)

    let
      visible = Outline.visibleRows collapsed doc
      visibleDoc = doc { rows = visible }

      span = map (\chosen -> Outline.ordered chosen.anchor chosen.head doc) selection
      chosenIds = maybe [] (\chosen -> map _.id (Outline.spanRows chosen doc)) span
      spanOf id = if Array.elem id chosenIds then fromMaybe (Outline.single id) span else Outline.single id

      choices = maybe [] (Completion.items today pages <<< _.match) menu

      isFocused row = map _.id caret == Just row.id

      showsMenu open = not (Array.null choices) || (open.match.trigger == Completion.Command && length open.match.query <= 12)

      openMenu id = do
        writing <- case focus.caret of
          Just at | at.id == id -> Just <<< { id, range: _ } <$> selectionIn (rowId id)
          _ -> pure Nothing
        writeRef menuReturn writing
        setOpened (Just id)

      closeMenu = setOpened Nothing *> returnFromMenu menuReturn backTo (focusAt outlineId 0)

      perform :: Command -> Effect Unit
      perform = case _ of
        Command.Undo -> travel History.undo
        Command.Redo -> travel History.redo
        Command.Fold id -> toggle id
        Command.FoldAll -> toggleAll
        Command.Mark id text -> mark id text
        Command.AskLink -> setLinkRequests (_ + 1)
        Command.TurnHere kind row -> turnHere kind row
        Command.Decorate style -> decorate style
        Command.Reshape shape -> format (Command.shapeOf shape)
        Command.OpenBlockMenu id -> openMenu id
        Command.Select chosen -> setFocus (Focus.selected chosen)
        Command.Extend id -> setFocus (Focus.extended id)
        Command.Unselect -> setFocus Focus.unselected
        Command.Restructure id step -> restructure id step
        Command.Apply step -> apply step
        Command.Replace altered spotted -> replace altered spotted
        Command.Change altered -> change altered
        Command.MoveTo spotted -> moveTo spotted
        Command.Land spot spotted -> land spot spotted
        Command.FocusTitle -> focusTitle outlineId
        Command.PointMenu index -> setFocus (Focus.menuAt index)
        Command.Choose row item -> choose row item
        Command.CloseMenu -> setFocus Focus.closedMenu
        Command.Copy text -> copyText text
        Command.Then first next -> perform first *> perform next

      onKey row press = map perform (fromMenu <|> Command.blockKey { row, doc, visible: visibleDoc, collapsed } press)
        where
        fromMenu = case menu of
          Just open | showsMenu open -> Command.menuKey row choices open press
          _ -> Nothing

      onSelectionKey press = do
        chosen <- selection
        spanned <- span
        map perform (Command.selectionKey { selection: chosen, span: spanned, doc, visible: visibleDoc } press)

      toggle id = do
        let isHidingCaret = maybe false (\spotted -> Array.elem id (Outline.ancestors spotted.id doc)) caret
        setCollapsed \ids -> if Array.elem id ids then Array.delete id ids else Array.cons id ids
        when isHidingCaret (for_ (rowOf id doc) \row -> moveTo { id, offset: length row.text })

      toggleAll = setCollapsed \ids ->
        if Array.null ids then map _.id (Array.filter (\row -> Outline.hasChildren row.id doc) doc.rows) else []

      place = case caret >>= \spotted -> rowOf spotted.id doc of
        Just row
          | not (isWidget row) -> do
              shown <- selectionIn (rowId row.id)
              let
                before = prefixLength row.text
                range = Rich.sourceRange (Format.body row.text) shown
              pure { doc, id: row.id, text: row.text, start: before + range.start, end: before + range.end }
          | otherwise -> pure (blank (Outline.insertAfter row.id "" doc))
        Nothing -> pure case Array.last doc.rows of
          Just row | row.text == "" -> blank { doc, caret: { id: row.id, offset: 0 } }
          _ -> blank (Outline.append "" doc)

      blank step = { doc: step.doc, id: step.caret.id, text: "", start: 0, end: 0 }

      format style = do
        at <- place
        let
          result = style { text: at.text, start: at.start, end: at.end }
          before = prefixLength result.text
        change (Outline.setText at.id result.text at.doc)
        land (At (max 0 (result.start - before)) (max 0 (result.caret - before))) { id: at.id, offset: result.caret }
        setFocus (Focus.menuFor (Completion.detect result.text result.caret))

      focusedText = do
        { id } <- caret
        row <- rowOf id doc
        if isWidget row then Nothing else Just row

      decorate style = for_ focusedText \row -> do
        let
          before = Format.prefix (Format.kindOf row.text)
          source = Format.body row.text
        shown <- selectionIn (rowId row.id)
        if shown.start == shown.end then decorateNext style row.id source shown.start
        else restyle row (Rich.toggle style source shown) \text -> if style == Blank && text /= source then Format.tagged (before <> text) else before <> text

      decorateNext style id source at = do
        let isInside = at > 0 && Array.elem style (Rich.marksIn source { start: at - 1, end: at })
        case Rich.restsAtEdge source at of
          Just outside | isInside -> writeRef resting (Just { id, offset: outside })
          _ -> do
            current <- readRef styles
            writeRef styles (if Array.elem style current then Array.delete style current else Array.snoc current style)

      restyle row result complete = do
        let text = complete result.text
        change (Outline.setText row.id text doc)
        land (At result.start result.end) { id: row.id, offset: prefixLength text + result.end }

      relink row address range =
        restyle row (Rich.relink address (Format.body row.text) range) (Format.prefix (Format.kindOf row.text) <> _)

      insertCode = do
        at <- place
        let snippet = Code.toText { language: "haskell", code: "" }
        if at.text == "" then replace (Outline.setText at.id snippet at.doc) { id: at.id, offset: 0 }
        else apply (Outline.insertAfter at.id snippet at.doc)

      openCommands step = do
        let typed = Outline.setText step.caret.id "/" step.doc
        change typed
        unfoldTo step.caret.id typed
        moveIn typed { id: step.caret.id, offset: 1 }
        setFocus (Focus.menuFor (Completion.detect "/" 1))

      writeFirst = case Array.head doc.rows of
        Just row | row.text == "" -> moveTo { id: row.id, offset: 0 }
        Just _ -> apply (opening doc)
        Nothing -> writeAtEnd

      enterFirst = case Array.head doc.rows of
        Just row -> moveTo { id: row.id, offset: prefixLength row.text }
        Nothing -> writeAtEnd

      endsBlank = map _.text (Array.last doc.rows) == Just ""

      writeAtEnd = case Array.last doc.rows of
        Just row | row.text == "" -> moveTo { id: row.id, offset: 0 }
        _ -> apply (Outline.append "" doc)

      shift step = for_ caret \spotted -> restructure spotted.id (step spotted doc)

      actions =
        { bold: decorate Bold
        , italic: decorate Italic
        , highlight: decorate Highlight
        , code: insertCode
        , task: format Format.task
        , card: format Format.card
        , formula: format Format.formula
        , link: format Format.link
        , outdent: shift Outline.outdentRow
        , indent: shift Outline.indentRow
        , undo: travel History.undo
        , redo: travel History.redo
        }

      choose row item = for_ menu \open -> do
        let
          rest = Completion.accept "" open.match item row.text
          withoutTrigger = Outline.setText row.id rest.text doc
          accepted newName = do
            let result = Completion.accept newName open.match item row.text
            replace (Outline.setText row.id result.text doc) { id: row.id, offset: result.caret }
          stayOn altered = replace altered { id: row.id, offset: length (textOf row.id altered) }
        case item.action of
          Completion.NewPage -> onNewPage accepted
          Completion.Quiz -> for_ (Outline.quiz row.id rest.text doc) apply
          Completion.NewTable -> do
            let
              table = Table.toText Table.empty
              created
                | trim (Format.body rest.text) == "" = { doc: Outline.setText row.id table doc, caret: { id: row.id, offset: 0 } }
                | otherwise = Outline.insertAfter row.id table withoutTrigger
            apply (followed created)
          Completion.NewCode language -> do
            let
              fence = Snippet.toText { language, code: "" }
              created
                | trim (Format.body rest.text) == "" = { doc: Outline.setText row.id fence doc, caret: { id: row.id, offset: 0 } }
                | otherwise = Outline.insertAfter row.id fence withoutTrigger
            apply (followed created)
          Completion.NewPicture isCamera -> do
            change withoutTrigger
            pickPicture isCamera row.id
          Completion.Paint color -> stayOn (Outline.setColor row.id color withoutTrigger)
          Completion.Duplicate -> stayOn (Outline.duplicate (Outline.single row.id) withoutTrigger)
          Completion.Erase -> do
            let
              left = Outline.remove (Outline.single row.id) withoutTrigger
              first = (\next -> { id: next.id, offset: 0 }) <$> Array.head left.rows
            change left
            for_ (Outline.caretAbove row.id visibleDoc <|> first) (moveIn left)
          _ -> accepted ""

      turnHere kind row = do
        shown <- selectionIn (rowId row.id)
        change (turned kind [ row ] doc)
        land (Shown shown.start shown.end) { id: row.id, offset: 0 }

      recolor chosen color = change (recolored chosen color doc)

      placing id source current =
        let
          text = Picture.toText { source, caption: "" }
          isBlank = maybe false (\found -> trim (Format.body found.text) == "") (rowOf id current)
        in
          followed if isBlank then { doc: Outline.setText id text current, caret: { id, offset: 0 } } else Outline.insertAfter id text current

      pickPicture isCamera id = Picture.choose isCamera \file -> do
        source <- Picture.freshSource
        current <- readRef latest
        let new = Outline.renumber current (placing id source current).doc
        setHistory (History.record new)
        Autosave.schedule saver new
        launchAff_ (Picture.keep source file)

      pasteInto row = mkEffectFn1 \event -> do
        case Picture.imageIn (fromSynthetic event) of
          Just file -> do
            prevent (fromSynthetic event)
            source <- Picture.freshSource
            apply (placing row.id source doc)
            launchAff_ (Picture.keep source file)
          Nothing -> runEffectFn1 (onPasteLines (pasted row)) event

      pasted row lines range = do
        let
          marker = Format.prefix (Format.kindOf row.text)
          isBare = Format.body row.text == ""
          { before, after } = Rich.parted (Format.body row.text) range
          front = if range.start == 0 then "" else marker <> before
          closed = if range.end == 0 then marker <> after else after
          into = Outline.setText row.id (if isBare then "" else front <> closed) doc
          at = if isBare then 0 else length front
        for_ (Outline.paste { id: row.id, start: at, end: at } (Outline.fromPlain lines) into) apply

      pastedBeside lines = for_ span \chosen -> for_ (Outline.pasteBeside chosen (Outline.fromPlain lines) doc) apply

      edited row { value, caret: at } = do
        rested <- readRef resting
        swapped <- readRef lastSwap
        pendingStyles <- readRef styles
        let
          before = Format.prefix (Format.kindOf row.text)
          retyped = Rich.retype
            { source: Format.body row.text
            , value
            , caret: at
            , resting: rested >>= \spot -> if spot.id == row.id then Just spot.offset else Nothing
            , styles: pendingStyles
            }
          isTyping = length value == length (Rich.shown (Format.body row.text)) + 1
          swap = if isTyping then Format.typography retyped else Nothing
          restored = swapped >>= \previous -> if previous.id == row.id && retyped.text == previous.without then Just previous.literal else Nothing
          result = fromMaybe (maybe retyped (\found -> { text: found.text, caret: found.caret }) swap) restored
          typed = before <> result.text
          text = Format.autoformat typed
          offset = length before + result.caret + length text - length typed
          new = Outline.setText row.id text doc
        typeIn row.id new
        writeRef lastSwap (swap <#> \found -> { id: row.id, without: found.without, literal: retyped })
        writeRef styles []
        writeRef resting (Just { id: row.id, offset: offset - prefixLength text })
        case contentOf (row { text = text }) of
          Equation inner -> moveIn new { id: row.id, offset: 2 + length inner }
          _ | prefixLength text == length before && Rich.shown (Format.body text) == value -> setFocus (Focus.menuFor (Completion.detect text offset))
          _ -> moveIn new { id: row.id, offset }

      sweepTo id = do
        origin <- readRef pressed
        for_ origin \from -> when (from /= id || isJust selection) do
          setFocus (Focus.selected { anchor: from, head: id })

      pressOn id = do
        writeRef pressed (Just id)
        setFocus Focus.unselected

      stopDragging = do
        setDragged Nothing
        setDrop Nothing

      closing :: forall a. (a -> Effect Unit) -> a -> Effect Unit
      closing effect value = effect value *> closeMenu

      leaveRow id = setFocus (Focus.left id)

      rowView row = R.div
        { key: show row.id
        , className: Array.intercalate " " (Array.filter (_ /= "") (classes row))
        , style: R.css { "--depth": row.indent }
        , onMouseDown: onPress (pressOn row.id) (perform (Command.Extend row.id))
        , onMouseEnter: onSweep (sweepTo row.id)
        , onDragOver: onDragOver \height -> do
            let
              spot
                | height <= 0.5 = Before row.id
                | isOpen collapsed row doc = Inside row.id
                | otherwise = After row.id
            when (dragged /= Nothing && drop /= Just spot) (setDrop (Just spot))
        , onDrop: preventing $ do
            for_ dragged \moved -> for_ drop \spot -> for_ (Outline.relocate moved spot doc) change
            stopDragging
        , children:
            [ adder row
            , grip row
            , handleOf row
            , lead row
            , body row
            , mapFor row
            , if opened == Just row.id then menuFor row else empty
            ]
        }

      body row = case contentOf row of
        CodeBlock snippet -> codeView row snippet
        TableBlock table -> tableView row table
        PictureBlock picture -> pictureFor row picture
        Equation inner -> equationView row inner
        Prose
          | isFocused row -> editor row
          | otherwise -> display row

      classes row =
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
        , if isFocused row then "is-focused" else ""
        , maybe "" Look.paintOf row.color
        , if Array.elem row.id chosenIds || opened == Just row.id then "is-selected" else ""
        , if map _.first dragged == Just row.id then "is-dragged" else ""
        , case drop of
            Just (Before id) | id == row.id -> "drop-above"
            Just (Inside id) | id == row.id -> "drop-inside"
            Just (After id) | id == row.id -> "drop-below"
            _ -> ""
        ]
        where
        kind = Format.kindOf row.text

      lead row = case Format.kindOf row.text of
        Format.Task -> Marks.checkbox false (mark row.id (flipTask row.text))
        Format.Done -> Marks.checkbox true (mark row.id (flipTask row.text))
        Format.Bullet -> Marks.bullet (nesting row doc)
        Format.Number number -> Marks.numbered (Numbered.shownAt (nesting row doc) (trim number))
        Format.Toggle -> Marks.folder
          { isOpen: isOpen collapsed row doc
          , isEmpty: not (Outline.hasChildren row.id doc)
          , onClick: if Outline.hasChildren row.id doc then toggle row.id else apply (Outline.addChild row.id doc)
          }
        Format.Callout -> Marks.callout
        Format.Moment _ -> maybe empty Markup.moment (Moment.read row.text)
        _ -> empty

      handleOf row = Marks.handle
        { foldable: Outline.hasChildren row.id doc && Format.kindOf row.text /= Format.Toggle
        , isCollapsed: Array.elem row.id collapsed
        , onToggle: toggle row.id
        }

      grip row = R.button
        { className: "grip"
        , type: "button"
        , title: words.handle
        , draggable: true
        , onMouseDown: stopping (pure unit)
        , onDragStart: handler_ (setDragged (Just (spanOf row.id)))
        , onDragEnd: handler_ stopDragging
        , onClick: handler_ do
            unless (Array.elem row.id chosenIds) (setFocus Focus.unselected)
            setOpened (Just row.id)
        , children: [ Icon.grip ]
        }

      adder row = R.button
        { className: "adder"
        , type: "button"
        , title: words.addBelow
        , tabIndex: -1
        , onMouseDown: containing (pure unit)
        , onClick: handler_ (openCommands (if row.text == "" then { doc, caret: { id: row.id, offset: 0 } } else Outline.insertAfter row.id "" doc))
        , children: [ Icon.plus ]
        }

      menuFor row = blockMenu
        { kind: if isWidget row then Nothing else Just (Format.kindOf row.text)
        , color: row.color
        , size: { words: wordCount (Outline.spanRows (Outline.single row.id) doc), letters: letterCount row }
        , onKind: closing \kind -> change (turned kind (Array.filter (\other -> other.id == row.id || Array.elem row.id chosenIds) (Outline.spanRows chosen doc)) doc)
        , onColor: closing (recolor chosen)
        , onUp: closing (\_ -> change (Outline.moveSpan (-1) chosen doc)) unit
        , onDown: closing (\_ -> change (Outline.moveSpan 1 chosen doc)) unit
        , onDuplicate: closing (\_ -> change (Outline.duplicate chosen doc)) unit
        , onRemove: closing (\_ -> writeRef menuReturn Nothing *> change (Outline.remove chosen doc) *> setFocus Focus.unselected) unit
        , onClose: closeMenu
        }
        where
        chosen = spanOf row.id

      mapFor row
        | MindMap.isMap row && Outline.hasChildren row.id doc =
            if Array.elem row.id collapsed then MindMap.mindMap
              { root: Markup.renderWith Markup.plainLook (trim (replaceAll (Pattern "#map") (Replacement "") (Format.body row.text)))
              , branches: MindMap.branchesOf row.id doc
              , render: \text -> Markup.renderWith Markup.plainLook (Format.body text)
              , onList: toggle row.id
              }
            else R.button
              { type: "button"
              , className: "mind-show"
              , onClick: handler_ (toggle row.id)
              , children: [ Icon.branches, R.text words.picture.map ]
              }
        | otherwise = empty

      codeView :: Row -> Snippet -> JSX
      codeView row snippet = codeEditor
        { snippet
        , focused: isFocused row
        , atEnd: maybe false (\spotted -> spotted.offset > 0) caret
        , onEscape: perform (Command.Select { anchor: row.id, head: row.id })
        , onChange: \new -> do
            when (new.language /= snippet.language) (notebook.forget row.id)
            typeIn row.id (Outline.setText row.id (Code.toText new) doc)
        , onFocus: unless (isFocused row) (moveTo { id: row.id, offset: 0 })
        , onLeaveUp: for_ (Outline.caretAbove row.id visibleDoc) moveTo
        , onLeaveDown: case Outline.caretBelow row.id visibleDoc of
            Just below -> moveTo below
            Nothing -> for_ (Outline.split { id: row.id, start: end, end } doc) apply
        , onRemove: clear row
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

      clear row = let step = cleared row.id doc in replace step.doc step.caret

      tableView :: Row -> Table -> JSX
      tableView row table = tableEditor
        { area: rowId row.id
        , table
        , focused: isFocused row
        , atEnd: maybe false (\spotted -> spotted.offset > 0) caret
        , onFocus: unless (isFocused row) (moveTo { id: row.id, offset: 0 })
        , onLeave: leaveRow row.id
        , onType: \new -> typeIn row.id (Outline.setText row.id (Table.toText new) doc)
        , onChange: \new -> change (Outline.setText row.id (Table.toText new) doc)
        , onEscape: perform (Command.Select { anchor: row.id, head: row.id })
        , onUndo: travel History.undo
        , onRedo: travel History.redo
        , onLeaveUp: for_ (Outline.caretAbove row.id visibleDoc) moveTo
        , onLeaveDown: \new -> do
            let current = Outline.setText row.id (Table.toText new) doc
            case Outline.caretBelow row.id visibleDoc of
              Just below -> replace current below
              Nothing -> apply (Outline.insertAfter row.id "" current)
        , onRemove: clear row
        }

      pictureFor :: Row -> Picture -> JSX
      pictureFor row picture = pictureView
        { picture
        , onCaption: \caption -> typeIn row.id (Outline.setText row.id (Picture.toText picture { caption = replaceAll (Pattern "]") (Replacement ")") (replaceAll (Pattern "\n") (Replacement " ") caption) }) doc)
        , onRemove: clear row
        }

      equationView row inner = equation
        { area: rowId row.id
        , inner
        , focused: isFocused row
        , caret: mathSpot >>= \spot -> if spot.id == row.id then Just spot.caret else Nothing
        , onShow: moveTo { id: row.id, offset: 2 + length inner }
        , onSource: \{ value, caret: at } -> do
            change (Outline.setText row.id ("$$" <> value <> "$$") doc)
            setMathSpot (Just { id: row.id, value, caret: at })
        , onSpot: \{ value, caret: at } -> setMathSpot (Just { id: row.id, value, caret: at })
        , onDone: perform (Command.Select { anchor: row.id, head: row.id })
        , onNext: case Outline.caretBelow row.id visibleDoc >>= \below -> rowOf below.id doc of
            Just below | below.text == "" -> moveTo { id: below.id, offset: 0 }
            _ -> apply (Outline.insertAfter row.id "" doc)
        , onUp: moveTo <$> Outline.caretAbove row.id visibleDoc
        , onDown: moveTo <$> Outline.caretBelow row.id visibleDoc
        , onClear: apply (cleared row.id doc)
        , onLeave: leaveRow row.id
        }

      display row = R.div
        { className: "block-text"
        , onClick: mkEffectFn1 \event -> do
            shifted <- isShifted (fromSynthetic event)
            unless shifted $ runEffectFn1
              ( onPoint (Rich.shown (Format.body row.text)) \{ start, end } ->
                  land (Shown start end) { id: row.id, offset: prefixLength row.text + end }
              )
              event
        , children: rowContent row
        }

      rowContent row
        | row.text == "" = [ R.span { className: "placeholder", children: [ R.text words.writeHere ] } ]
        | row.text == "---" = [ R.hr {} ]
        | row.text == "[TOC]" = [ contents jumpTo (Array.mapMaybe entryOf doc.rows) ]
        | otherwise = Markup.renderWith
            { tag: if Outline.isCard row then cardFor row else Markup.plainLook.tag
            , link: linkCard { onEdit: editLink row, onUnlink: unlink row }
            }
            (Format.body row.text)

      entryOf row = headingLevel row <#> \level -> { id: row.id, level, text: Rich.shown (Format.body row.text) }

      jumpTo id = for_ (rowOf id doc) \row -> do
        unfoldTo row.id doc
        moveTo { id: row.id, offset: prefixLength row.text }
        reveal (rowId row.id)

      editLink row url = for_ (linkSpan url row.text) \{ start, end } -> do
        let before = prefixLength row.text
        land (At (start - before) (end - before)) { id: row.id, offset: end }
        void (setTimeout 60 (setLinkRequests (_ + 1)))

      unlink row url = for_ (unlinked url row.text) \text -> change (Outline.setText row.id text doc)

      cardFor row = cardTag
        { text: row.text
        , cards
        , isDue: Array.any (\card -> Array.elem card.cardId dueIds) cards
        , onEmpty: apply (Outline.addChild row.id doc)
        }
        where
        cards = cardsIn { name, lines: map (\line -> { indent: Int.toNumber line.indent, text: line.text }) (Array.cons row (familyOf row doc)) }

      inlineMath row = fromMaybe empty do
        spot <- mathSpot
        guardBy (spot.id == row.id && spot.value == Rich.shown (Format.body row.text))
        pure $ mathPanel
          { area: rowId row.id
          , spot: { value: spot.value, caret: spot.caret }
          , onInsert: edited row
          , onSpot: \{ value, caret: at } -> setMathSpot (Just { id: row.id, value, caret: at })
          }

      editor row = R.div
        { className: if isRule then "block-editor is-rule" else "block-editor"
        , children:
            [ R.div { className: "block-mirror", children: if isRule then [ R.hr {} ] else Markup.live (Format.body row.text) <> [ R.text " " ] }
            , inlineMath row
            , R.textarea
                { id: rowId row.id
                , value: Rich.shown (Format.body row.text)
                , onPaste: pasteInto row
                , onCopy: copying row
                , onCut: copying row
                , rows: 1
                , spellCheck: false
                , placeholder: placeholderFor (Format.kindOf row.text)
                , onChange: onEdit \typed -> do
                    edited row typed
                    setMathSpot (Just { id: row.id, value: typed.value, caret: typed.caret })
                , onSelect: onEdit \{ value, caret: at } -> setMathSpot (Just { id: row.id, value, caret: at })
                , onKeyDown: keyHandler (onKey row)
                , onFocus: handler_ (setFocus (Focus.entered row.id))
                , onBlur: onLeave (setFocus (Focus.left row.id <<< Focus.closedMenu))
                }
            , case menu of
                Just open | showsMenu open -> completions
                  { choices
                  , menu: open
                  , onPoint: perform <<< Command.PointMenu
                  , onChoose: choose row
                  , onClose: perform Command.CloseMenu
                  }
                _ -> empty
            , bubble
                { area: rowId row.id
                , source: Format.body row.text
                , kind: Format.label (Format.kindOf row.text)
                , linkRequests
                , onMark: decorate
                , onFormula: format Format.formula
                , onPage: format Format.link
                , onLink: relink row
                , onMore: openMenu row.id
                }
            ]
        }
        where
        isRule = row.text == "---"

      copying row = onCopyRange \range -> Just (Rich.copied (Format.body row.text) range)

      selectionBarView = case span of
        Nothing -> empty
        Just chosen -> selectionBar
          { blocks: Array.length chosenIds
          , wordCount: wordCount (Outline.spanRows chosen doc)
          , onColor: recolor chosen
          , onDuplicate: change (Outline.duplicate chosen doc)
          , onRemove: change (Outline.remove chosen doc) *> setFocus Focus.unselected
          , onClose: setFocus Focus.unselected
          }

      finishing = case finished of
        Just { id, kept } | kept || isJust (Outline.finishedList id doc) -> listFinish
          { count: maybe 0 (\list -> Array.length list.items) (Outline.finishedList id doc)
          , kept
          , keep: for_ (Outline.finishedList id doc) \list -> do
              change (Outline.recallList (words.recall (pageTitle name)) list doc)
              setFinished (Just { id, kept: true })
          , close: setFinished Nothing
          }
        _ -> empty

      writeHere = R.button
        { className: "write-here"
        , title: words.writeAtEnd
        , type: "button"
        , onClick: handler_ writeAtEnd
        , children: [ R.text (if endsBlank then "" else words.writeHere) ]
        }

    pure case loaded of
      Nothing -> empty
      Just page -> R.div
        { className: "writing " <> tone doc.properties
        , children:
            [ header
                { properties: doc.properties
                , set: \key value -> change (Outline.setProperty key value doc)
                , rename
                , remove
                , write: writeFirst
                , enter: enterFirst
                , runAll: if Array.null (notebook.languages doc) then Nothing else Just (notebook.runAll doc)
                }
            , if tools then toolbar (saveLabel saveState) actions else empty
            , R.div
                { id: outlineId
                , className: "outline"
                , tabIndex: -1
                , onKeyDown: onBlockKey onSelectionKey
                , onPaste: onBlockPaste pastedBeside
                , children: map rowView visible
                }
            , selectionBarView
            , finishing
            , if tools then writeHere else empty
            , footer page.backlinks
            ]
        }

guardBy :: Boolean -> Maybe Unit
guardBy condition = if condition then Just unit else Nothing

placeholderFor :: Format.Kind -> String
placeholderFor = case _ of
  Format.Title -> words.placeholders.title
  Format.Subtitle -> words.placeholders.subtitle
  Format.Heading -> words.placeholders.heading
  Format.Task -> words.placeholders.task
  Format.Bullet -> words.placeholders.list
  Format.Number _ -> words.placeholders.list
  Format.Quote -> words.placeholders.quote
  Format.Toggle -> words.placeholders.toggle
  Format.Callout -> words.placeholders.callout
  _ -> words.placeholders.text

saveLabel :: SaveState -> String
saveLabel = case _ of
  Saved -> words.saved
  Unsaved -> words.saving
  Failed -> words.unsaved

returnFromMenu :: forall a. React.Ref (Maybe a) -> (a -> Effect Unit) -> Effect Unit -> Effect Unit
returnFromMenu back go otherwise = do
  target <- readRef back
  writeRef back Nothing
  maybe otherwise go target
