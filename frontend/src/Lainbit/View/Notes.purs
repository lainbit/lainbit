module Lainbit.View.Notes (Props, Header, Live, LiveNote, mkNotes) where

import Prelude

import Control.Alt ((<|>))
import Control.Alternative (guard)
import Data.Array as Array
import Data.Foldable (foldl, for_)
import Data.Int (fromString)
import Data.Int as Int
import Data.Map (Map)
import Data.Map as Map
import Data.Maybe (Maybe(..), fromMaybe, isJust, maybe)
import Data.String (Pattern(..), Replacement(..), contains, replaceAll, split, stripPrefix, stripSuffix, toLower, toUpper, trim)
import Data.String.CodeUnits (length, toCharArray)
import Data.String.CodeUnits as String
import Effect (Effect)
import Effect.Aff (launchAff_)
import Effect.Class (liftEffect)
import Effect.Uncurried (mkEffectFn1, runEffectFn1)
import Effect.Timer (TimeoutId, setTimeout)
import Foreign.Object (Object)
import Foreign.Object as Object
import Lainbit.Api as Api
import Lainbit.Browser (run, thing)
import Lainbit.Autosave (SaveState(..))
import Lainbit.Autosave as Autosave
import Lainbit.Code as Code
import Lainbit.Code.Output (Outcome)
import Lainbit.Code.Output as Output
import Lainbit.Code.Run as Run
import Lainbit.Completion (Item, Match)
import Lainbit.Completion as Completion
import Lainbit.Dom (KeyPress, copyText, focusAt, focusTitle, foldsOf, isAwaited, isNarrow, keepFolds, keyHandler, landOn, liftIntoView, now, onBlockKey, onBlockPaste, onCopyRange, onDragOver, onEdit, onEscape, onLeave, onLooseHistory, onPageHide, onPasteLines, onPoint, onPress, pageTitle, onPressOutside, onSweep, placeMenu, reveal, selectAt, selectionIn, onMouseOver)
import Lainbit.Device.Cards (cardsIn)
import Lainbit.Format as Format
import Lainbit.Formula as Formula
import Lainbit.Katex (mathHtml)
import Lainbit.Numbered as Numbered
import Lainbit.Picture as Picture
import Lainbit.History as History
import Lainbit.Look as Look
import Lainbit.Markup as Markup
import Lainbit.Moment as Moment
import Lainbit.Outline (Caret, Doc, Edit, Place(..), Row, Span)
import Lainbit.Outline as Outline
import Lainbit.Properties (Properties)
import Lainbit.Rich (Mark(..))
import Lainbit.Rich as Rich
import Lainbit.Route (Route(..), navigate, todayIso)
import Lainbit.Stage as Stage
import Lainbit.Table as Table
import Lainbit.Types (Backlink)
import Lainbit.View.BlockMenu (mkBlockMenu)
import Lainbit.View.Bubble (mkBubble)
import Lainbit.View.Finish (listFinish)
import Lainbit.View.Icon as Icon
import Lainbit.View.MindMap as MindMap
import Lainbit.View.Picture (mkPicture)
import Lainbit.View.Swatches (swatches)
import Lainbit.View.Table (mkTable)
import Lainbit.View.Toolbar (toolbar)
import Lainbit.Words.Notes (words)
import React.Basic (JSX, Ref, empty)
import React.Basic.DOM as R
import React.Basic.DOM.Events (preventDefault, stopPropagation)
import React.Basic.Events (handler, handler_)
import React.Basic.Hooks (Component, component, useEffect, useEffectAlways, useEffectOnce, useLayoutEffect, readRef, useRef, useState, useState', writeRef, (/\))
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
  , set :: String -> Maybe String -> Effect Unit
  , rename :: String -> Effect Unit
  , remove :: Effect Unit
  , write :: Effect Unit
  , runAll :: Maybe (Effect Unit)
  }

type Live = Ref (Object LiveNote)

type LiveNote =
  { edit :: (Doc -> Doc) -> Effect Unit
  , insert :: (Maybe Int -> Doc -> Edit) -> Effect Unit
  , rename :: String -> Effect Unit
  , remove :: Effect Unit
  , settle :: Effect Unit
  }

data Landing = Stay | At Int Int | Shown Int Int | OnFirstLine | OnLastLine

type Menu = { match :: Match, selected :: Int }

mkNotes :: Component Props
mkNotes = do
  codeEditor <- Code.mkCodeEditor
  bubble <- mkBubble
  blockMenu <- mkBlockMenu
  tableEditor <- mkTable
  pictureView <- mkPicture
  today <- todayIso
  component "Notes" \{ name, pages, onError, onSaved, onRenamed, onRemoved, onNewPage, live, tools, eager, tone, header, footer } -> React.do
    loaded /\ setLoaded <- useState' Nothing
    history /\ setHistory <- useState (History.start (Outline.fromBlocks []))
    caret /\ setCaret <- useState (Nothing :: Maybe Caret)
    moves /\ setMoves <- useState 0
    typingIn /\ setTypingIn <- useState' (Nothing :: Maybe Int)
    dueIds /\ setDueIds <- useState' ([] :: Array String)
    mathSpot /\ setMathSpot <- useState' (Nothing :: Maybe { id :: Int, value :: String, caret :: Int })
    collapsed /\ setCollapsed <- useState ([] :: Array Int)
    menu /\ setMenu <- useState' (Nothing :: Maybe Menu)
    saveState /\ setSaveState <- useState' Saved
    opened /\ setOpened <- useState' (Nothing :: Maybe Int)
    selected /\ setSelected <- useState (Nothing :: Maybe { anchor :: Int, head :: Int })
    dragged /\ setDragged <- useState' (Nothing :: Maybe Span)
    drop /\ setDrop <- useState' (Nothing :: Maybe Place)
    finished /\ setFinished <- useState' (Nothing :: Maybe { id :: Int, kept :: Boolean })
    target <- useRef name
    pending <- useRef (Nothing :: Maybe Doc)
    timer <- useRef (Nothing :: Maybe TimeoutId)
    saving <- useRef false
    landing <- useRef Stay
    pressed <- useRef (Nothing :: Maybe Int)
    lastTyped <- useRef 0.0
    resting <- useRef (Nothing :: Maybe Caret)
    lastSwap <- useRef (Nothing :: Maybe { id :: Int, without :: String, literal :: { text :: String, caret :: Int } })
    styles <- useRef ([] :: Array Mark)
    latest <- useRef (Outline.fromBlocks [])
    useEffectAlways (writeRef latest history.current *> pure (pure unit))
    linkRequests /\ setLinkRequests <- useState 0
    outputs /\ setOutputs <- useState (Map.empty :: Map Int Outcome)
    preview /\ setPreview <- useState' ([] :: Array Int)

    let
      doc = history.current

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

      land spot id offset = do
        writeRef landing spot
        writeRef styles []
        setMenu Nothing
        setSelected \_ -> Nothing
        setCaret \_ -> Just { id, offset }
        setMoves (_ + 1)

      moveTo place = moveIn doc place

      moveIn current place = land (At at at) place.id place.offset
        where
        before = maybe 0 (\row -> prefixLength row.text) (Array.find (\row -> row.id == place.id) current.rows)
        at = max 0 (place.offset - before)

      unfoldTo id current = do
        let hiding = Outline.ancestors id current
        setCollapsed (Array.filter (\folded -> not (Array.elem folded hiding)))

      change altered = do
        let new = Outline.renumber doc altered
        setHistory (History.record new)
        setTypingIn Nothing
        Autosave.schedule saver new

      typeIn id new = do
        moment <- now
        previous <- readRef lastTyped
        writeRef lastTyped moment
        setHistory (if typingIn == Just id && moment - previous < 900.0 then History.replaceCurrent new else History.record new)
        setTypingIn (Just id)
        setFinished Nothing
        Autosave.schedule saver new

      apply :: Edit -> Effect Unit
      apply edit = do
        change edit.doc
        unfoldTo edit.caret.id edit.doc
        moveIn edit.doc edit.caret

      restructure id step = for_ step \edit -> do
        selection <- selectionIn (rowId id)
        change edit.doc
        unfoldTo id edit.doc
        land (Shown selection.start selection.end) id edit.caret.offset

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

      foldedTexts = map _.text (Array.filter (\row -> Array.elem row.id collapsed && Outline.hasChildren row.id doc) doc.rows)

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
        setMenu Nothing
        Autosave.schedule saver moved.current
        for_ (Outline.changedAt doc moved.current) \place -> do
          unfoldTo place.id moved.current
          moveIn moved.current place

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

    useLayoutEffect { caret, moves } do
      for_ caret \c -> do
        spot <- readRef landing
        writeRef landing Stay
        let
          source = maybe "" (Format.body <<< _.text) (Array.find (\row -> row.id == c.id) doc.rows)
          visibleAt = Rich.shownAt source
        case spot of
          Stay -> pure unit
          Shown start end -> do
            writeRef resting Nothing
            selectAt (rowId c.id) start end
            setMathSpot (Just { id: c.id, value: Rich.shown source, caret: end })
          At start end -> do
            writeRef resting (if start == end then Just { id: c.id, offset: start } else Nothing)
            selectAt (rowId c.id) (visibleAt start) (visibleAt end)
            setMathSpot (Just { id: c.id, value: Rich.shown source, caret: visibleAt end })
          OnFirstLine -> landOn (rowId c.id) false
          OnLastLine -> landOn (rowId c.id) true
      pure (pure unit)

    useEffect name do
      setOutputs (const Map.empty)
      setPreview []
      pure (pure unit)

    useEffect { isLoaded: isJust loaded, foldedTexts } do
      when (isJust loaded) (keepFolds name foldedTexts)
      pure (pure unit)

    React.useEffectAlways do
      if tools then onLooseHistory (travel History.undo) (travel History.redo)
      else pure (pure unit)

    useEffect (isJust selected) do
      if isJust selected then onPressOutside (setSelected \_ -> Nothing)
      else pure (pure unit)

    useLayoutEffect selected do
      for_ selected \_ -> focusAt outlineId 0
      pure (pure unit)

    useEffect opened do
      if opened == Nothing then pure (pure unit)
      else do
        focusAt "block-menu" 0
        focusAt "block-search" 0
        liftIntoView "block-menu"
        onEscape (setOpened Nothing)

    useLayoutEffect (map (\open -> { selected: open.selected, query: open.match.query }) menu) do
      placeMenu "completions"
      reveal "chosen-completion"
      pure (pure unit)

    let
      visible = Outline.visibleRows collapsed doc
      visibleDoc = doc { rows = visible }

      toggle id = do
        let isHidingCaret = maybe false (\c -> Array.elem id (Outline.ancestors c.id doc)) caret
        setCollapsed \ids -> if Array.elem id ids then Array.delete id ids else Array.cons id ids
        when isHidingCaret (for_ (Array.find (\row -> row.id == id) doc.rows) \row -> moveTo { id, offset: length row.text })

      choices = case menu of
        Nothing -> []
        Just open -> Completion.items today pages open.match

      writeHere = R.button
        { className: "write-here"
        , title: words.writeAtEnd
        , type: "button"
        , onClick: handler_ writeAtEnd
        , children: [ R.text (if endsBlank then "" else words.writeHere) ]
        }

      place = case caret >>= \c -> Array.find (\row -> row.id == c.id) doc.rows of
        Just row
          | not (isWidget row) -> do
              shown <- selectionIn (rowId row.id)
              let
                before = prefixLength row.text
                selection = Rich.sourceRange (Format.body row.text) shown
              pure { doc, id: row.id, text: row.text, start: before + selection.start, end: before + selection.end }
          | otherwise -> pure (blank (Outline.insertAfter row.id "" doc))
        Nothing -> pure case Array.last doc.rows of
          Just row | row.text == "" -> blank { doc, caret: { id: row.id, offset: 0 } }
          _ -> blank (Outline.append "" doc)

      blank edit = { doc: edit.doc, id: edit.caret.id, text: "", start: 0, end: 0 }

      format style = do
        at <- place
        let
          result = style { text: at.text, start: at.start, end: at.end }
          before = prefixLength result.text
        change (Outline.setText at.id result.text at.doc)
        land (At (max 0 (result.start - before)) (max 0 (result.caret - before))) at.id result.caret
        setMenu (map { match: _, selected: 0 } (Completion.detect result.text result.caret))

      decorate mark = for_ focusedText \row -> do
        let
          before = Format.prefix (Format.kindOf row.text)
          source = Format.body row.text
        selected' <- selectionIn (rowId row.id)
        if selected'.start == selected'.end then decorateNext mark row.id source selected'.start
        else restyle row (Rich.toggle mark source selected') \text -> if mark == Blank && text /= source then Format.tagged (before <> text) else before <> text

      decorateNext mark id source at = do
        let isInside = at > 0 && Array.elem mark (Rich.marksIn source { start: at - 1, end: at })
        case Rich.restsAtEdge source at of
          Just outside | isInside -> writeRef resting (Just { id, offset: outside })
          _ -> do
            current <- readRef styles
            writeRef styles (if Array.elem mark current then Array.delete mark current else Array.snoc current mark)

      restyle row result complete = do
        let text = complete result.text
        change (Outline.setText row.id text doc)
        land (At result.start result.end) row.id (prefixLength text + result.end)

      relink row address range =
        restyle row (Rich.relink address (Format.body row.text) range) (Format.prefix (Format.kindOf row.text) <> _)

      focusedText = do
        { id } <- caret
        row <- Array.find (\row -> row.id == id) doc.rows
        if isWidget row then Nothing else Just row

      insertCode = do
        at <- place
        let snippet = Code.toText { language: "haskell", code: "" }
        if at.text == "" then do
          change (Outline.setText at.id snippet at.doc)
          moveTo { id: at.id, offset: 0 }
        else apply (Outline.insertAfter at.id snippet at.doc)

      openCommands edit = do
        let typed = Outline.setText edit.caret.id "/" edit.doc
        change typed
        unfoldTo edit.caret.id typed
        moveIn typed { id: edit.caret.id, offset: 1 }
        setMenu (map { match: _, selected: 0 } (Completion.detect "/" 1))

      writeFirst = case Array.head doc.rows of
        Just row | row.text == "" -> moveTo { id: row.id, offset: 0 }
        Just _ -> apply (opening doc)
        Nothing -> writeAtEnd

      endsBlank = map _.text (Array.last doc.rows) == Just ""

      writeAtEnd = case Array.last doc.rows of
        Just row | row.text == "" -> moveTo { id: row.id, offset: 0 }
        _ -> apply (Outline.append "" doc)

      shift step = for_ caret \c -> restructure c.id (step c doc)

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
          accepted newName = do
            let result = Completion.accept newName open.match item row.text
            change (Outline.setText row.id result.text doc)
            moveIn (Outline.setText row.id result.text doc) { id: row.id, offset: result.caret }
        case item.action of
          Completion.NewPage -> onNewPage accepted
          Completion.Quiz -> do
            let question = Completion.accept "" open.match item row.text
            for_ (Outline.quiz row.id question.text doc) apply
          Completion.NewTable -> do
            let
              remaining = Completion.accept "" open.match item row.text
              table = Table.toText Table.empty
              isAlone = trim (Format.body remaining.text) == ""
              new =
                if isAlone then { doc: Outline.setText row.id table doc, caret: { id: row.id, offset: 0 } }
                else Outline.insertAfter row.id table (Outline.setText row.id remaining.text doc)
            apply (followed new)
          Completion.NewPicture isCamera -> do
            let remaining = Completion.accept "" open.match item row.text
            change (Outline.setText row.id remaining.text doc)
            pickPicture isCamera row.id
          Completion.Paint color -> acting open item row \cleared -> do
            let painted = Outline.setColor row.id color cleared
            change painted
            moveIn painted { id: row.id, offset: length (textIn painted row.id) }
          Completion.Duplicate -> acting open item row \cleared -> do
            let doubled = Outline.duplicate (Outline.single row.id) cleared
            change doubled
            moveIn doubled { id: row.id, offset: length (textIn doubled row.id) }
          Completion.Erase -> acting open item row \cleared -> do
            let
              left = Outline.remove (Outline.single row.id) cleared
              first = (\next -> { id: next.id, offset: 0 }) <$> Array.head left.rows
            change left
            for_ (Outline.caretAbove row.id visibleDoc <|> first) (moveIn left)
          _ -> accepted ""

      acting open item row effect =
        effect (Outline.setText row.id (Completion.accept "" open.match item row.text).text doc)

      textIn current id = maybe "" _.text (Array.find (\row -> row.id == id) current.rows)

      turn kind rows = change (foldl (\current row -> if isWidget row then current else Outline.setText row.id (Format.turnInto kind row.text) current) doc rows)

      turnHere kind row = do
        shown <- selectionIn (rowId row.id)
        turn kind [ row ]
        land (Shown shown.start shown.end) row.id 0

      toggleAll = setCollapsed \ids ->
        if Array.null ids then map _.id (Array.filter (\row -> Outline.hasChildren row.id doc) doc.rows) else []

      placing id source current =
        let
          text = Picture.toText { source, caption: "" }
          isBlank = maybe false (\found -> trim (Format.body found.text) == "") (Array.find (\found -> found.id == id) current.rows)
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
        found <- Picture.imageIn (thing event)
        case found of
          Just file -> do
            run "preventDefault" [] (thing event)
            source <- Picture.freshSource
            apply (placing row.id source doc)
            launchAff_ (Picture.keep source file)
          Nothing -> runEffectFn1 (onPasteLines (pasted row)) event

      pictureFor row picture = pictureView
        { picture
        , onCaption: \caption -> typeIn row.id (Outline.setText row.id (Picture.toText picture { caption = replaceAll (Pattern "]") (Replacement ")") (replaceAll (Pattern "\n") (Replacement " ") caption) }) doc)
        , onRemove: do
            let cleared = Outline.setText row.id "" doc
            change cleared
            moveIn cleared { id: row.id, offset: 0 }
        }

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

      followed edit = case Outline.caretBelow edit.caret.id edit.doc of
        Just _ -> edit
        Nothing -> edit { doc = (Outline.append "" edit.doc).doc }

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
          isTyping = String.length value == String.length (Rich.shown (Format.body row.text)) + 1
          swap = if isTyping then Format.typography retyped else Nothing
          restored = swapped >>= \last -> if last.id == row.id && retyped.text == last.without then Just last.literal else Nothing
          result = fromMaybe (maybe retyped (\found -> { text: found.text, caret: found.caret }) swap) restored
          typed = before <> result.text
          text = Format.autoformat typed
          offset = length before + result.caret + length text - length typed
          new = Outline.setText row.id text doc
        typeIn row.id new
        writeRef lastSwap (swap <#> \found -> { id: row.id, without: found.without, literal: retyped })
        writeRef styles []
        writeRef resting (Just { id: row.id, offset: offset - prefixLength text })
        if prefixLength text == length before && Rich.shown (Format.body text) == value then
          setMenu (map { match: _, selected: 0 } (Completion.detect text offset))
        else moveIn new { id: row.id, offset }

      pasted row lines range = do
        let
          lead = Format.prefix (Format.kindOf row.text)
          isBare = Format.body row.text == ""
          { before, after } = Rich.parted (Format.body row.text) range
          opened' = if range.start == 0 then "" else lead <> before
          closed = if range.end == 0 then lead <> after else after
          target = Outline.setText row.id (if isBare then "" else opened' <> closed) doc
          at = if isBare then 0 else length opened'
        for_ (Outline.paste { id: row.id, start: at, end: at } (Outline.fromPlain lines) target) apply

      pastedBeside lines = for_ span \chosen -> for_ (Outline.pasteBeside chosen (Outline.fromPlain lines) doc) apply

      span = map (\s -> Outline.ordered s.anchor s.head doc) selected
      chosenIds = maybe [] (\s -> map _.id (Outline.spanRows s doc)) span
      spanOf id = if Array.elem id chosenIds then fromMaybe (Outline.single id) span else Outline.single id

      select id = do
        setMenu Nothing
        setCaret \_ -> Nothing
        setSelected \_ -> Just { anchor: id, head: id }

      extendTo id = do
        setMenu Nothing
        setSelected \current -> Just
          { anchor: maybe (maybe id _.id caret) _.anchor current, head: id }
        setCaret \_ -> Nothing

      sweepTo id = do
        origin <- readRef pressed
        for_ origin \from -> when (from /= id || isJust selected) do
          setMenu Nothing
          setCaret \_ -> Nothing
          setSelected \_ -> Just { anchor: from, head: id }

      press' id = do
        writeRef pressed (Just id)
        unselect

      unselect = setSelected \_ -> Nothing

      recolor chosen color = change (foldl (\d row -> Outline.setColor row.id color d) doc (Outline.spanRows chosen doc))

      selectionKey press = do
        { head } <- selected
        chosen <- span
        let
          step delta = do
            index <- Array.findIndex (\row -> row.id == head) visible
            next <- Array.index visible (index + delta)
            pure (if press.shift then extendTo next.id else select next.id)
          erase = do
            let
              left = Outline.remove chosen doc
              above = Outline.caretAbove chosen.first visibleDoc
              first = map (\row -> { id: row.id, offset: 0 }) (Array.head left.rows)
            change left
            for_ (above <|> first) (moveIn left)
          copy = copyText (Outline.toPlain (Outline.spanRows chosen doc))
        if press.command then case toLower press.key of
          "d" -> Just (change (Outline.duplicate chosen doc))
          "c" -> Just copy
          "x" -> Just (copy *> erase)
          "a" -> selectAll
          "y" -> Just (travel History.redo)
          "." -> Just (toggle head)
          "z" -> Just (travel (if press.shift then History.redo else History.undo))
          "/" -> Just (setOpened (Just head))
          _ | press.shift, Just kind <- Format.kindFor press.code -> Just (turn kind (Outline.spanRows chosen doc))
          _ -> Nothing
        else if press.alt then case press.key of
          "ArrowUp" -> Just (change (Outline.moveSpan (-1) chosen doc))
          "ArrowDown" -> Just (change (Outline.moveSpan 1 chosen doc))
          _ -> Nothing
        else case press.key of
          "ArrowUp" -> step (-1)
          "ArrowDown" -> step 1
          "Enter" -> map (\row -> moveTo { id: head, offset: length row.text }) (Array.find (\row -> row.id == head) doc.rows)
          "Escape" -> Just unselect
          "Backspace" -> Just erase
          "Delete" -> Just erase
          "Tab" -> Just (change (Outline.shiftSpan (if press.shift then -1 else 1) chosen doc))
          "0" -> Just (recolor chosen Nothing)
          key -> do
            number <- fromString key
            color <- Array.index Look.colors (number - 1)
            pure (recolor chosen (Just color.name))

      selectAll = do
        first <- Array.head visible
        final <- Array.last visible
        pure do
          setCaret \_ -> Nothing
          setSelected \_ -> Just { anchor: first.id, head: final.id }

      selectionBar = case span of
        Nothing -> empty
        Just chosen -> R.div
          { className: "selection-bar"
          , onMouseDown: handler preventDefault \_ -> pure unit
          , children:
              [ R.strong_ [ R.text (words.blocks (Array.length chosenIds)) ]
              , R.span { className: "selection-count", children: [ R.text (words.wordCount (wordsIn chosen)) ] }
              , swatches Nothing (recolor chosen)
              , R.button { type: "button", title: words.duplicate, onClick: handler_ (change (Outline.duplicate chosen doc)), children: [ Icon.copy ] }
              , R.button
                  { type: "button"
                  , title: words.remove
                  , onClick: handler_ do
                      change (Outline.remove chosen doc)
                      unselect
                  , children: [ Icon.trash ]
                  }
              , R.button { type: "button", title: words.close, onClick: handler_ unselect, children: [ Icon.close ] }
              ]
          }

      sizeOf row =
        { words: wordsIn (Outline.single row.id)
        , letters: String.length (Rich.shown (Format.body row.text))
        }

      wordsIn chosen = Array.length do
        row <- Outline.spanRows chosen doc
        word <- split (Pattern " ") (Rich.shown (Format.body row.text))
        if Array.any isLetter (toCharArray word) then [ word ] else []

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

      rowView row = R.div
        { key: show row.id
        , className: Array.intercalate " " (Array.filter (_ /= "") (classes row))
        , style: R.css { "--depth": row.indent }
        , onMouseDown: onPress (press' row.id) (extendTo row.id)
        , onMouseEnter: onSweep (sweepTo row.id)
        , onDragOver: onDragOver \height -> do
            let below = height > 0.5
            let
              place
                | not below = Before row.id
                | Outline.hasChildren row.id doc && not (Array.elem row.id collapsed) = Inside row.id
                | otherwise = After row.id
            when (dragged /= Nothing && drop /= Just place) (setDrop (Just place))
        , onDrop: handler preventDefault \_ -> do
            for_ dragged \moved -> for_ drop \place -> for_ (Outline.relocate moved place doc) change
            stopDragging
        , children:
            [ adder row
            , grip row
            , handle row
            , lead row
            , case Code.fromText row.text, Table.fromText row.text of
                Just snippet, _ -> codeView row snippet
                _, Just table -> tableView row table
                _, _
                  | Just picture <- Picture.fromText row.text -> pictureFor row picture
                  | Just inner <- equationOf row -> equationView row inner
                  | isFocused row -> editor row
                  | otherwise -> display row
            , mapFor row
            , if opened == Just row.id then menuFor row else empty
            ]
        }

      lead row = case Format.kindOf row.text of
        Format.Task -> checkbox row false
        Format.Done -> checkbox row true
        Format.Bullet -> R.span { className: "list-mark", children: [ R.span { className: dotOf (nesting row doc) } ] }
        Format.Number number -> R.span { className: "list-mark list-number", children: [ R.text (Numbered.shownAt (nesting row doc) (trim number)) ] }
        Format.Toggle -> folder row
        Format.Callout -> R.span { className: "callout-icon", children: [ R.text "💡" ] }
        Format.Moment _ -> maybe empty Markup.moment (Moment.read row.text)
        _ -> empty

      dotOf depth = case depth `mod` 3 of
        1 -> "list-dot is-hollow"
        2 -> "list-dot is-square"
        _ -> "list-dot"

      folder row = R.button
        { className: "list-mark fold" <> (if isOpen row then " is-open" else "") <> (if Outline.hasChildren row.id doc then "" else " is-empty")
        , type: "button"
        , title: if isOpen row then words.closeToggle else words.openToggle
        , onMouseDown: handler preventDefault \_ -> pure unit
        , onClick: handler_ (if Outline.hasChildren row.id doc then toggle row.id else apply (Outline.addChild row.id doc))
        , children: [ Icon.caret ]
        }

      isOpen row = Outline.hasChildren row.id doc && not (Array.elem row.id collapsed)

      classes row =
        [ "block"
        , if Format.isItem (Format.kindOf row.text) then "is-item" else ""
        , case Format.kindOf row.text of
            Format.Title -> "is-title"
            Format.Subtitle -> "is-subtitle"
            Format.Heading -> "is-heading"
            Format.Quote -> "is-quote"
            Format.Callout -> "is-callout"
            Format.Done -> "is-checked"
            _ -> ""
        , if isFocused row then "is-focused" else ""
        , maybe "" (\color -> Look.paintOf color) row.color
        , if Array.elem row.id chosenIds || opened == Just row.id then "is-selected" else ""
        , if map _.first dragged == Just row.id then "is-dragged" else ""
        , case drop of
            Just (Before id) | id == row.id -> "drop-above"
            Just (Inside id) | id == row.id -> "drop-inside"
            Just (After id) | id == row.id -> "drop-below"
            _ -> ""
        ]

      stopDragging = do
        setDragged Nothing
        setDrop Nothing

      grip row = R.button
        { className: "grip"
        , type: "button"
        , title: words.handle
        , draggable: true
        , onMouseDown: handler stopPropagation \_ -> pure unit
        , onDragStart: handler_ (setDragged (Just (spanOf row.id)))
        , onDragEnd: handler_ stopDragging
        , onClick: handler_ do
            unless (Array.elem row.id chosenIds) unselect
            setOpened (Just row.id)
        , children: [ Icon.grip ]
        }

      adder row = R.button
        { className: "adder"
        , type: "button"
        , title: words.addBelow
        , tabIndex: -1
        , onMouseDown: handler (preventDefault <<< stopPropagation) \_ -> pure unit
        , onClick: handler_ (openCommands (if row.text == "" then { doc, caret: { id: row.id, offset: 0 } } else Outline.insertAfter row.id "" doc))
        , children: [ Icon.plus ]
        }

      menuFor row = blockMenu
        { kind: if isWidget row then Nothing else Just (Format.kindOf row.text)
        , color: row.color
        , size: sizeOf row
        , onKind: closing \kind -> turn kind (Outline.spanRows (spanOf row.id) doc # Array.filter (\other -> other.id == row.id || Array.elem row.id chosenIds))
        , onColor: closing (recolor (spanOf row.id))
        , onUp: closing (\_ -> change (Outline.moveSpan (-1) (spanOf row.id) doc)) unit
        , onDown: closing (\_ -> change (Outline.moveSpan 1 (spanOf row.id) doc)) unit
        , onDuplicate: closing (\_ -> change (Outline.duplicate (spanOf row.id) doc)) unit
        , onRemove: closing (\_ -> change (Outline.remove (spanOf row.id) doc) *> unselect) unit
        , onClose: setOpened Nothing
        }

      closing :: forall a. (a -> Effect Unit) -> a -> Effect Unit
      closing effect value = do
        effect value
        setOpened Nothing

      isFocused row = map _.id caret == Just row.id

      handle row
        | Outline.hasChildren row.id doc && Format.kindOf row.text /= Format.Toggle = R.button
            { className: if Array.elem row.id collapsed then "handle has-children is-collapsed" else "handle has-children"
            , type: "button"
            , title: if Array.elem row.id collapsed then words.expand else words.collapse
            , onClick: handler_ (toggle row.id)
            , children: [ R.span { className: "bullet", children: [] } ]
            }
        | otherwise = R.span { className: "handle", children: [ R.span { className: "bullet", children: [] } ] }

      codeView row snippet = codeEditor
        { snippet
        , focused: isFocused row
        , atEnd: maybe false (\c -> c.offset > 0) caret
        , onEscape: select row.id
        , onChange: \new -> do
            when (new.language /= snippet.language) (setOutputs (Map.delete row.id))
            typeIn row.id (Outline.setText row.id (Code.toText new) doc)
        , onFocus: unless (isFocused row) (moveTo { id: row.id, offset: 0 })
        , onLeaveUp: for_ (Outline.caretAbove row.id visibleDoc) moveTo
        , onLeaveDown: case Outline.caretBelow row.id visibleDoc of
            Just below -> moveTo below
            Nothing -> for_ (Outline.split { id: row.id, start: end, end } doc) apply
        , onRemove: do
            change (Outline.setText row.id "" doc)
            moveIn (Outline.setText row.id "" doc) { id: row.id, offset: 0 }
        , outcome: Map.lookup row.id outputs
        , onRun: for_ (Run.runnable snippet.language) (runCells cells)
        , onRunAlone: for_ (Run.runnable snippet.language) (runCells (Array.takeEnd 1 cells))
        , count: Array.length cells
        , marked: Array.elem row.id preview
        , onPreview: \amount -> setPreview (map _.id (Array.takeEnd amount cells))
        , onStop: for_ (Run.runnable snippet.language) Run.stop
        , onClear: setOutputs (Map.delete row.id)
        }
        where
        end = String.length row.text
        notebook = notebookOf snippet.language
        cells = maybe [] (\index -> Array.take (index + 1) notebook) (Array.findIndex (\cell -> cell.id == row.id) notebook)

      notebookOf language = Array.mapMaybe (\other -> { id: other.id, snippet: _ } <$> Code.fromText other.text) doc.rows
        # Array.filter (\cell -> cell.snippet.language == language)

      runnables = Array.nub (Array.mapMaybe (\row -> Code.fromText row.text >>= \snippet -> snippet.language <$ Run.runnable snippet.language) doc.rows)

      runAll = for_ runnables \name -> for_ (Run.runnable name) (runCells (notebookOf name))

      runCells chosen language = do
        let
          ids = map _.id chosen
          shape index reshape = for_ (Array.index ids index) \id -> setOutputs (Map.update (Just <<< reshape) id)
        Run.start language (map _.snippet.code chosen)
          { loading: setOutputs \current -> foldl (\kept id -> Map.update (Just <<< _ { phase = Run.Loading }) id kept) current ids
          , progress: \progress -> for_ (Array.last ids) \id -> setOutputs (Map.update (Just <<< _ { phase = Run.Loading, progress = Just progress }) id)
          , start: \index -> do
              moment <- Run.now
              setOutputs \current -> foldl (\kept id -> Map.update (\outcome -> Just if outcome.phase == Run.Loading then outcome { phase = Run.Queued, progress = Nothing } else outcome) id kept) current ids
              shape index \outcome -> outcome { phase = Run.Running, items = [], started = if outcome.phase == Run.Running then outcome.started else moment, took = Nothing }
          , output: \index items -> shape index _ { items = items }
          , finish: \index -> do
              moment <- Run.now
              shape index \outcome -> outcome { phase = Run.Ran, took = Just (moment - outcome.started) }
          , end: \phase -> setOutputs \current -> foldl (\kept id -> Map.update (settle phase) id kept) current ids
          }
        setOutputs \current -> foldl (\kept cell -> Map.insert cell.id (Output.queued cell.snippet.code) kept) current chosen

      settle phase outcome
        | outcome.phase == Run.Running = Just outcome { phase = phase }
        | outcome.phase == Run.Queued && phase == Run.Offline = Nothing
        | Array.elem outcome.phase [ Run.Queued, Run.Loading ] = Just outcome { phase = if phase == Run.Ran then Run.Skipped else phase }
        | otherwise = Just outcome

      tableView row table = tableEditor
        { area: rowId row.id
        , table
        , focused: isFocused row
        , atEnd: maybe false (\c -> c.offset > 0) caret
        , onFocus: unless (isFocused row) (moveTo { id: row.id, offset: 0 })
        , onLeave: setCaret \c -> if map _.id c == Just row.id then Nothing else c
        , onType: \new -> typeIn row.id (Outline.setText row.id (Table.toText new) doc)
        , onChange: \new -> change (Outline.setText row.id (Table.toText new) doc)
        , onEscape: select row.id
        , onUndo: travel History.undo
        , onRedo: travel History.redo
        , onLeaveUp: for_ (Outline.caretAbove row.id visibleDoc) moveTo
        , onLeaveDown: \new -> do
            let current = Outline.setText row.id (Table.toText new) doc
            case Outline.caretBelow row.id visibleDoc of
              Just below -> change current *> moveIn current below
              Nothing -> apply (Outline.insertAfter row.id "" current)
        , onRemove: do
            let cleared = Outline.setText row.id "" doc
            change cleared
            moveIn cleared { id: row.id, offset: 0 }
        }

      display row = R.div
        { className: "block-text"
        , onClick: onPoint (Rich.shown (Format.body row.text)) \{ start, end } ->
            land (Shown start end) row.id (prefixLength row.text + end)
        , children: rowContent row
        }

      rowContent row
        | row.text == "" = [ R.span { className: "placeholder", children: [ R.text words.writeHere ] } ]
        | row.text == "---" = [ R.hr {} ]
        | row.text == "[TOC]" = [ contents ]
        | otherwise = Markup.renderWith { tag: if Outline.isCard row then cardTag row else Markup.plainLook.tag, link: linkCard row } (Format.body row.text)

      linkCard row url children = R.span
        { className: "link-wrap"
        , children:
            [ R.a { href: url, target: "_blank", rel: "noreferrer", onClick: handler stopPropagation (const (pure unit)), children }
            , R.span
                { className: "link-card"
                , onMouseDown: handler (preventDefault >>> stopPropagation) (const (pure unit))
                , onClick: handler stopPropagation (const (pure unit))
                , children:
                    [ R.span { className: "link-url", _data: Object.singleton "url" (shortUrl url) }
                    , linkAction words.copyLink Icon.copy (copyText url)
                    , linkAction words.editLink Icon.pencil (editLink row url)
                    , linkAction words.unlink Icon.unlink (for_ (unlinked url row.text) \text -> change (Outline.setText row.id text doc))
                    ]
                }
            ]
        }

      linkAction label icon effect = R.button
        { type: "button"
        , tabIndex: -1
        , title: label
        , onClick: handler_ effect
        , children: [ icon ]
        }

      editLink row url = for_ (linkSpan url row.text) \{ start, end } -> do
        let lead = prefixLength row.text
        land (At (start - lead) (end - lead)) row.id end
        void (setTimeout 60 (setLinkRequests (_ + 1)))

      cardTag row = R.button
        { className: "card-tag" <> if isDue then " is-due" else if Array.null cards then " is-empty" else ""
        , type: "button"
        , tabIndex: -1
        , title: hint
        , _data: Object.singleton "label" label
        , onMouseDown: handler (preventDefault >>> stopPropagation) (const (pure unit))
        , onClick: handler stopPropagation \_ ->
            if Array.null cards then apply (Outline.addChild row.id doc)
            else navigate Review
        , children: [ Icon.flashcard ]
        }
        where
        family = Array.takeWhile (\other -> other.indent > row.indent) (Array.drop 1 (Array.dropWhile (\other -> other.id /= row.id) doc.rows))
        cards = cardsIn { name, lines: map (\line -> { indent: Int.toNumber line.indent, text: line.text }) (Array.cons row family) }
        isDue = Array.any (\card -> Array.elem card.cardId dueIds) cards
        kind
          | Array.any (isJust <<< _.options) cards = words.cards.question
          | Array.length cards > 1 || contains (Pattern "{{") row.text = words.cards.blank
          | otherwise = words.cards.card
        label
          | Array.null cards = words.cards.unanswered
          | isDue = words.cards.due kind
          | otherwise = kind
        hint
          | Array.null cards = words.cards.unansweredHint
          | isDue = words.cards.dueHint
          | otherwise = words.cards.savedHint

      contents = R.nav
        { className: "contents"
        , children: case Array.mapMaybe entry doc.rows of
            [] -> [ R.span { className: "muted", children: [ R.text words.contentsEmpty ] } ]
            entries -> entries
        }

      entry row = entryAt row <$> case Format.kindOf row.text of
        Format.Title -> Just 0
        Format.Subtitle -> Just 1
        Format.Heading -> Just 2
        _ -> Nothing

      entryAt row level = R.button
        { key: show row.id
        , type: "button"
        , style: R.css { "--level": level }
        , onClick: handler stopPropagation \_ -> do
            unfoldTo row.id doc
            moveTo { id: row.id, offset: prefixLength row.text }
            reveal (rowId row.id)
        , children: [ R.text (Rich.shown (Format.body row.text)) ]
        }

      mathPanel row = fromMaybe empty do
        spot <- mathSpot
        guard (spot.id == row.id && spot.value == Rich.shown (Format.body row.text))
        found <- Formula.formulaAt spot.value spot.caret
        pure $ R.div
          { className: "math-panel" <> if found.isBlock then " is-block" else ""
          , onMouseDown: handler (preventDefault >>> stopPropagation) (const (pure unit))
          , children:
              [ if trim found.inner == "" then R.div { className: "math-hint", children: [ R.text words.formulaHint ] }
                else R.div { className: "math-preview", dangerouslySetInnerHTML: { __html: mathHtml true found.inner } }
              , R.div
                  { className: "math-snippets"
                  , children: map (snippetButton row spot) Formula.snippets
                  }
              ]
          }

      snippetButton row spot snippet = R.button
        { type: "button"
        , tabIndex: -1
        , title: snippet.name
        , onClick: handler_ do
            let
              value = String.take spot.caret spot.value <> snippet.text <> String.drop spot.caret spot.value
              landing' = spot.caret + snippet.back
            edited row { value, caret: spot.caret + String.length snippet.text }
            setMathSpot (Just { id: row.id, value, caret: landing' })
            void (setTimeout 0 (selectAt (rowId row.id) landing' landing'))
        , dangerouslySetInnerHTML: { __html: mathHtml false snippet.shown }
        }

      equationOf row = if Format.kindOf row.text == Format.Text then Formula.blockOf row.text else Nothing

      equationView row inner = R.div
        { className: "equation" <> if isFocused row then " is-editing" else ""
        , children:
            [ R.div
                { className: "equation-shown"
                , onClick: handler_ (moveTo { id: row.id, offset: 2 + String.length inner })
                , children:
                    [ if trim inner == "" then R.span { className: "equation-empty", children: [ Icon.formula, R.text words.addEquation ] }
                      else R.div { className: "math-block", dangerouslySetInnerHTML: { __html: mathHtml true inner } }
                    ]
                }
            , if isFocused row then equationPanel row inner else empty
            ]
        }

      equationPanel row inner = R.div
        { className: "math-panel is-block"
        , onMouseDown: handler stopPropagation (const (pure unit))
        , children:
            [ R.textarea
                { id: rowId row.id
                , className: "equation-source"
                , value: inner
                , rows: max 1 (Array.length (split (Pattern "\n") inner))
                , spellCheck: false
                , placeholder: words.texPlaceholder
                , onChange: onEdit \{ value, caret: at } -> do
                    change (Outline.setText row.id ("$$" <> value <> "$$") doc)
                    setMathSpot (Just { id: row.id, value, caret: at })
                , onSelect: onEdit \{ value, caret: at } -> setMathSpot (Just { id: row.id, value, caret: at })
                , onKeyDown: keyHandler \press -> case press.key of
                    "Escape" -> Just (select row.id)
                    "Enter" | not press.shift -> Just (select row.id)
                    "ArrowUp" | press.start == 0 && press.end == 0 -> moveTo <$> Outline.caretAbove row.id visibleDoc
                    "ArrowDown" | press.start == String.length press.value -> moveTo <$> Outline.caretBelow row.id visibleDoc
                    "Backspace" | press.value == "" -> Just (apply { doc: Outline.setText row.id "" doc, caret: { id: row.id, offset: 0 } })
                    _ -> Nothing
                , onBlur: onLeave (setCaret \c -> if map _.id c == Just row.id then Nothing else c)
                }
            , R.div
                { className: "math-snippets"
                , onMouseDown: handler preventDefault (const (pure unit))
                , children: map (equationSnippet row inner) Formula.snippets
                }
            , R.div
                { className: "math-actions"
                , children:
                    [ R.span { className: "math-tip", children: [ R.text words.newLine ] }
                    , R.button
                        { type: "button"
                        , className: "math-done"
                        , onMouseDown: handler preventDefault (const (pure unit))
                        , onClick: handler_ (select row.id)
                        , children: [ R.text words.done ]
                        }
                    ]
                }
            ]
        }

      equationSnippet row inner snippet = R.button
        { type: "button"
        , tabIndex: -1
        , title: snippet.name
        , onClick: handler_ do
            let
              at = maybe (String.length inner) (\spot -> if spot.id == row.id then min spot.caret (String.length inner) else String.length inner) mathSpot
              value = String.take at inner <> snippet.text <> String.drop at inner
              landing' = at + snippet.back
            change (Outline.setText row.id ("$$" <> value <> "$$") doc)
            setMathSpot (Just { id: row.id, value, caret: landing' })
            void (setTimeout 0 (selectAt (rowId row.id) landing' landing'))
        , dangerouslySetInnerHTML: { __html: mathHtml false snippet.shown }
        }

      checkbox row checked = R.input
        { type: "checkbox"
        , className: "task"
        , checked
        , onClick: handler stopPropagation \_ -> pure unit
        , onChange: handler_ (mark row.id (flipTask row.text))
        }

      editor row = R.div
        { className: "block-editor"
        , children:
            [ R.div { className: "block-mirror", children: Markup.live (Format.body row.text) <> [ R.text " " ] }
            , mathPanel row
            , R.textarea
                { id: rowId row.id
                , value: Rich.shown (Format.body row.text)
                , onPaste: pasteInto row
                , onCopy: copying row
                , onCut: copying row
                , rows: 1
                , spellCheck: false
                , placeholder: case Format.kindOf row.text of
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
                , onChange: onEdit \typed -> do
                    edited row typed
                    setMathSpot (Just { id: row.id, value: typed.value, caret: typed.caret })
                , onSelect: onEdit \{ value, caret: at } -> setMathSpot (Just { id: row.id, value, caret: at })
                , onKeyDown: keyHandler \press -> onKey row press
                , onFocus: handler_ (setCaret \c -> if map _.id c == Just row.id then c else Just { id: row.id, offset: 0 })
                , onBlur: onLeave do
                    setMenu Nothing
                    setCaret \c -> if map _.id c == Just row.id then Nothing else c
                }
            , completionMenu row
            , bubble
                { area: rowId row.id
                , source: Format.body row.text
                , kind: Format.label (Format.kindOf row.text)
                , linkRequests
                , onMark: decorate
                , onFormula: format Format.formula
                , onPage: format Format.link
                , onLink: relink row
                , onMore: setOpened (Just row.id)
                }
            ]
        }

      copying row = onCopyRange \range -> Just (Rich.copied (Format.body row.text) range)

      completionMenu row = case menu of
        Just open | not (Array.null choices) -> R.div
          { id: "completions"
          , className: "menu"
          , role: "listbox"
          , children: Array.concat (Array.mapWithIndex (choiceView row open) choices) <>
              [ R.div
                  { key: "foot"
                  , className: "menu-foot"
                  , onMouseDown: handler preventDefault \_ -> setMenu Nothing
                  , children: [ R.span_ [ R.text words.closeMenu ], R.span_ [ R.text "esc" ] ]
                  }
              ]
          }
        _ -> empty

      choiceView row open index item = heading <>
        [ choiceRow row open index item ]
        where
        before = map _.group (Array.index choices (index - 1))
        heading
          | item.group /= "" && before /= Just item.group = [ R.div { key: "group-" <> item.group, className: "menu-group", children: [ R.text item.group ] } ]
          | otherwise = []

      choiceRow row open index item = R.div
        { key: show index
        , id: if index == open.selected then "chosen-completion" else ""
        , className: if index == open.selected then "menu-item is-active" else "menu-item"
        , role: "option"
        , onMouseMove: onMouseOver (unless (index == open.selected) (setMenu (Just (open { selected = index }))))
        , onMouseDown: handler preventDefault \_ -> choose row item
        , children:
            [ item.icon
            , R.span { className: "menu-label", children: [ R.text item.label ] }
            , R.span { className: "muted", children: [ R.text item.hint ] }
            ]
        }

      onKey :: Row -> KeyPress -> Maybe (Effect Unit)
      onKey row press = case menu of
        Just open | not (Array.null choices) -> case menuKey row open press of
          Just effect -> Just effect
          Nothing -> blockKey row press
        _ -> blockKey row press

      menuKey :: Row -> Menu -> KeyPress -> Maybe (Effect Unit)
      menuKey row open press = case press.key of
        "ArrowDown" -> Just (select (open.selected + 1))
        "ArrowUp" -> Just (select (open.selected - 1))
        "Enter" -> map (choose row) (chosen open)
        "Tab" -> map (choose row) (chosen open)
        "Escape" -> Just (setMenu Nothing)
        _ -> Nothing
        where
        select index = setMenu (Just (open { selected = index `mod` Array.length choices }))

      chosen :: Menu -> Maybe Item
      chosen open = Array.index choices open.selected

      blockKey :: Row -> KeyPress -> Maybe (Effect Unit)
      blockKey row press
        | press.command = case if String.length press.key == 1 then toLower press.key else press.key of
            "z" -> Just (travel (if press.shift then History.redo else History.undo))
            "y" -> Just (travel History.redo)
            "Enter" | Format.kindOf row.text == Format.Toggle && Outline.hasChildren row.id doc -> Just (toggle row.id)
            "Enter" -> Just (mark row.id (Outline.cycleTask row.text))
            "k" | press.start /= press.end -> Just (setLinkRequests (_ + 1))
            "t" | press.alt -> Just toggleAll
            _ | press.shift, Just kind <- Format.kindFor press.code -> Just (turnHere kind row)
            "b" -> Just (decorate Bold)
            "i" -> Just (decorate Italic)
            "e" | press.shift -> Just (format Format.formula)
            "e" -> Just (decorate Code)
            "s" | press.shift -> Just (decorate Strike)
            "h" | press.shift -> Just (decorate Highlight)
            "/" -> Just (setOpened (Just row.id))
            "a" | press.start == 0 && press.end == String.length press.value -> selectAll
            "." | Outline.hasChildren row.id doc -> Just (toggle row.id)
            _ -> Nothing
        | press.alt = case press.key of
            "ArrowUp" -> Just (restructure row.id (Outline.moveUp (caretIn row press) doc))
            "ArrowDown" -> Just (restructure row.id (Outline.moveDown (caretIn row press) doc))
            _ -> Nothing
        | otherwise = case press.key of
            "Enter" | not press.shift && press.start == press.end && press.end == String.length press.value && isJust (fenceOf row.text) ->
              fenceOf row.text <#> \language -> do
                let fenced = Outline.setText row.id (Code.toText { language, code: "" }) doc
                change fenced
                moveIn fenced { id: row.id, offset: 0 }
            "Enter" | not press.shift && isEnd && isFolded && not (onlyMark row) ->
              Just (besideFolded row)
            "Enter" | not press.shift && Format.afterQuestion { text: row.text, start: before + at.start, end: before + at.end } ->
              Just (apply (Outline.addChild row.id doc))
            "Enter" | not press.shift && not (insideFence press) -> enter row { start: press.start, end: press.end }
            "Tab" ->
              Just (restructure row.id (if press.shift then Outline.outdentRow (caretIn row press) doc else Outline.indentRow (caretIn row press) doc))
            "Backspace" | press.start == 0 && press.end == 0 && before > 0 ->
              Just do
                let plain = Outline.setText row.id (Format.body row.text) doc
                change plain
                moveIn plain { id: row.id, offset: 0 }
            "Backspace" | isStart && not (aboveIsWidget row) -> apply <$> (Outline.mergeUp row.id doc <|> dropFirst row)
            "Delete" | isEnd && not isFolded && not (belowIsWidget row) -> apply <$> Outline.mergeDown row.id Format.body doc
            "ArrowLeft" | isStart && not press.shift -> moveTo <$> Outline.caretAbove row.id visibleDoc
            "ArrowRight" | isEnd && not press.shift -> do
              below <- Outline.caretBelow row.id visibleDoc
              pure (land (At 0 0) below.id 0)
            "ArrowUp" | press.first ->
              if press.shift then Just (select row.id)
              else Just case Outline.caretAbove row.id visibleDoc of
                Just above -> land OnLastLine above.id above.offset
                Nothing -> focusTitle outlineId
            "ArrowDown" | press.last ->
              if press.shift then Just (select row.id)
              else (\below -> land OnFirstLine below.id below.offset) <$> Outline.caretBelow row.id visibleDoc
            "Escape" -> Just (select row.id)
            key | press.start /= press.end -> do
              pair <- Format.pairOf key
              pure (format (Format.surround pair.open pair.close))
            _ -> Nothing
        where
        before = prefixLength row.text
        at = Rich.sourceRange (Format.body row.text) { start: press.start, end: press.end }
        isStart = press.start == 0 && press.end == 0
        isEnd = press.start == press.end && press.end == String.length press.value
        isFolded = Array.elem row.id collapsed && Outline.hasChildren row.id doc

      enter row range = case Format.continuing row.text of
        Just _ | Format.kindOf row.text == Format.Toggle && isOpen row && range.start == length (Rich.shown (Format.body row.text)) ->
          Just (apply (Outline.insertAfter row.id "" doc))
        Just { next, isBare }
          | isBare -> Just do
              let plain = Outline.setText row.id "" doc
              change plain
              moveIn plain { id: row.id, offset: 0 }
          | otherwise -> do
              edit <- divided (length lead + length before) (length lead + length before)
              created <- Array.find (\r -> r.id == edit.caret.id) edit.doc.rows
              pure (apply { doc: Outline.setText created.id (next <> created.text) edit.doc, caret: { id: created.id, offset: length next } })
        _
          | range.end == 0 -> apply <$> divided 0 0
          | otherwise -> apply <$> divided (length lead + length before) (length lead + length before)
        where
        lead = Format.prefix (Format.kindOf row.text)
        { before, after } = Rich.parted (Format.body row.text) range
        divided start end = Outline.split { id: row.id, start, end } (Outline.setText row.id (lead <> before <> after) doc)

      onlyMark row = maybe false _.isBare (Format.continuing row.text)

      besideFolded row = do
        let
          next = maybe "" _.next (Format.continuing row.text)
          edit = Outline.insertBeside row.id next doc
        apply (edit { caret = edit.caret { offset = length next } })

      dropFirst row = do
        next <- Outline.caretBelow row.id doc
        if row.text == "" && not (Outline.hasChildren row.id doc) then Just { doc: Outline.remove (Outline.single row.id) doc, caret: next }
        else Nothing

      belowIsWidget row = fromMaybe false do
        below <- Outline.caretBelow row.id doc
        found <- Array.find (\r -> r.id == below.id) doc.rows
        pure (isWidget found)

      aboveIsWidget row = fromMaybe false do
        above <- Outline.caretAbove row.id doc
        found <- Array.find (\r -> r.id == above.id) doc.rows
        pure (isWidget found && row.text /= "")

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
                , runAll: if Array.null runnables then Nothing else Just runAll
                }
            , if tools then toolbar (saveLabel saveState) actions else empty
            , R.div
                { id: outlineId
                , className: "outline"
                , tabIndex: -1
                , onKeyDown: onBlockKey selectionKey
                , onPaste: onBlockPaste pastedBeside
                , children: map rowView visible
                }
            , selectionBar
            , finishing
            , if tools then writeHere else empty
            , footer page.backlinks
            ]
        }

opening :: Doc -> Edit
opening doc = case Array.head doc.rows of
  Just row | row.text == "" -> { doc, caret: { id: row.id, offset: 0 } }
  _ ->
    { doc: doc { rows = Array.cons { id: doc.nextId, indent: 0, text: "", color: Nothing } doc.rows, nextId = doc.nextId + 1 }
    , caret: { id: doc.nextId, offset: 0 }
    }

linkSpan :: String -> String -> Maybe { start :: Int, end :: Int }
linkSpan url text = do
  middle <- String.indexOf (Pattern ("](" <> url <> ")")) text
  at <- String.lastIndexOf (Pattern "[") (String.take middle text)
  pure { start: at + 1, end: middle }

unlinked :: String -> String -> Maybe String
unlinked url text = linkSpan url text <#> \{ start, end } ->
  String.take (start - 1) text <> String.slice start end text <> String.drop (end + String.length ("](" <> url <> ")")) text

shortUrl :: String -> String
shortUrl url = fromMaybe trimmed (stripSuffix (Pattern "/") trimmed)
  where
  bare = fromMaybe url (stripPrefix (Pattern "https://") url <|> stripPrefix (Pattern "http://") url)
  trimmed = fromMaybe bare (stripPrefix (Pattern "www.") bare)

prefixLength :: String -> Int
prefixLength = String.length <<< Format.prefix <<< Format.kindOf

caretIn :: Row -> KeyPress -> Caret
caretIn row press = { id: row.id, offset: prefixLength row.text + press.start }

isWidget :: Row -> Boolean
isWidget row = isJust (Code.fromText row.text) || isJust (Table.fromText row.text) || isJust (Picture.fromText row.text)

nesting :: Row -> Doc -> Int
nesting row doc
  | row.indent == 0 = 0
  | otherwise = Array.length (Array.filter isAlike parents)
      where
      above = Outline.ancestors row.id doc
      parents = Array.filter (\other -> Array.elem other.id above) doc.rows
      isAlike other = Format.isSameKind (Format.kindOf other.text) (Format.kindOf row.text)

isLetter :: Char -> Boolean
isLetter letter = (letter >= '0' && letter <= '9') || toLower text /= toUpper text
  where
  text = String.singleton letter

flipTask :: String -> String
flipTask text = Format.turnInto (if Format.kindOf text == Format.Done then Format.Task else Format.Done) text

saveLabel :: SaveState -> String
saveLabel = case _ of
  Saved -> words.saved
  Unsaved -> words.saving
  Failed -> words.unsaved

insideFence :: KeyPress -> Boolean
insideFence press =
  Array.length (split (Pattern "```") (String.take press.start press.value)) `mod` 2 == 0

fenceOf :: String -> Maybe String
fenceOf text = do
  language <- stripPrefix (Pattern "```") text
  if contains (Pattern "`") language || contains (Pattern "\n") language || contains (Pattern " ") (trim language) then Nothing
  else Just (languageNamed (trim language))

languageNamed :: String -> String
languageNamed = case _ of
  "hs" -> "haskell"
  "py" -> "python"
  "js" -> "javascript"
  "ts" -> "typescript"
  "rs" -> "rust"
  "sh" -> "bash"
  "c++" -> "cpp"
  "" -> "texto"
  language -> language
