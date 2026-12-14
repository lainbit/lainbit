module Lainbit.View.Notes (Props, Header, Live, LiveNote, mkNotes) where

import Prelude

import Control.Alt ((<|>))
import Data.Array as Array
import Data.Foldable (foldl, for_)
import Data.Int (fromString)
import Data.Maybe (Maybe(..), fromMaybe, isJust, maybe)
import Data.String (Pattern(..), contains, split, stripPrefix, toLower, trim)
import Data.String.CodeUnits (length)
import Data.String.CodeUnits as String
import Effect (Effect)
import Effect.Class (liftEffect)
import Effect.Timer (TimeoutId)
import Foreign.Object (Object)
import Foreign.Object as Object
import Lainbit.Api as Api
import Lainbit.Autosave (SaveState(..))
import Lainbit.Autosave as Autosave
import Lainbit.Code as Code
import Lainbit.Completion (Item, Match)
import Lainbit.Completion as Completion
import Lainbit.Dom (KeyPress, copyText, focusAt, focusTitle, foldsOf, isAwaited, isNarrow, keepFolds, keyHandler, landOn, liftIntoView, now, onBlockKey, onBlockPaste, onDragOver, onEdit, onEscape, onLeave, onLooseHistory, onPageHide, onPasteLines, onPoint, onPress, pageTitle, onPressOutside, onSweep, placeMenu, reveal, selectAt, selectionIn)
import Lainbit.Format as Format
import Lainbit.History as History
import Lainbit.Look as Look
import Lainbit.Markup as Markup
import Lainbit.Moment as Moment
import Lainbit.Outline (Caret, Doc, Edit, Place(..), Row, Span)
import Lainbit.Outline as Outline
import Lainbit.Properties (Properties)
import Lainbit.Route (todayIso)
import Lainbit.Stage as Stage
import Lainbit.Types (Backlink)
import Lainbit.View.BlockMenu (blockMenu)
import Lainbit.View.Bubble (mkBubble)
import Lainbit.View.Finish (listFinish)
import Lainbit.View.Icon as Icon
import Lainbit.View.Swatches (swatches)
import Lainbit.View.Toolbar (toolbar)
import React.Basic (JSX, Ref, empty)
import React.Basic.DOM as R
import React.Basic.DOM.Events (preventDefault, stopPropagation)
import React.Basic.Events (handler, handler_)
import React.Basic.Hooks (Component, component, useEffect, useEffectOnce, useLayoutEffect, readRef, useRef, useState, useState', writeRef, (/\))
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
  }

type Live = Ref (Object LiveNote)

type LiveNote =
  { edit :: (Doc -> Doc) -> Effect Unit
  , insert :: (Maybe Int -> Doc -> Edit) -> Effect Unit
  , rename :: String -> Effect Unit
  , remove :: Effect Unit
  , settle :: Effect Unit
  }

data Landing = Stay | At Int Int | OnFirstLine | OnLastLine

type Menu = { match :: Match, selected :: Int }

mkNotes :: Component Props
mkNotes = do
  codeEditor <- Code.mkCodeEditor
  bubble <- mkBubble
  today <- todayIso
  component "Notes" \{ name, pages, onError, onSaved, onRenamed, onRemoved, onNewPage, live, tools, eager, tone, header, footer } -> React.do
    loaded /\ setLoaded <- useState' Nothing
    history /\ setHistory <- useState (History.start (Outline.fromBlocks []))
    caret /\ setCaret <- useState (Nothing :: Maybe Caret)
    moves /\ setMoves <- useState 0
    typingIn /\ setTypingIn <- useState' (Nothing :: Maybe Int)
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

    let
      doc = history.current

      rowId id = name <> "/" <> show id
      outlineId = name <> "/outline"

      saver =
        { refs: { pending, timer, saving }
        , save: \saved -> do
            current <- liftEffect (readRef target)
            void (Api.savePage current (Outline.toBlocks saved))
        , setSaveState
        , onError
        , onSaved
        }

      land spot id offset = do
        writeRef landing spot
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

      change new = do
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
        land (At selection.start selection.end) id edit.caret.offset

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
        case spot of
          Stay -> pure unit
          At start end -> selectAt (rowId c.id) start end
          OnFirstLine -> landOn (rowId c.id) false
          OnLastLine -> landOn (rowId c.id) true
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
        liftIntoView "block-menu"
        onEscape (setOpened Nothing)

    useLayoutEffect (map (\open -> { selected: open.selected, query: open.match.query }) menu) do
      placeMenu "completions"
      reveal "chosen-completion"
      pure (pure unit)

    let
      visible = Outline.visibleRows collapsed doc
      visibleDoc = doc { rows = visible }

      toggle id = setCollapsed \ids -> if Array.elem id ids then Array.delete id ids else Array.cons id ids

      choices = case menu of
        Nothing -> []
        Just open -> Completion.items today pages open.match

      writeHere = R.button
        { className: "write-here"
        , title: "Escrever no fim"
        , type: "button"
        , onClick: handler_ writeAtEnd
        , children: [ R.text (if endsBlank then "" else "Escreva aqui") ]
        }

      place = case caret >>= \c -> Array.find (\row -> row.id == c.id) doc.rows of
        Just row
          | Code.fromText row.text == Nothing -> do
              selection <- selectionIn (rowId row.id)
              let before = prefixLength row.text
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
        { bold: format Format.bold
        , italic: format Format.italic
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
          _ -> accepted ""

      edited row { value, caret: at } = do
        let
          before = Format.prefix (Format.kindOf row.text)
          typed = before <> value
          text = Format.autoformat typed
          offset = length before + at + length text - length typed
        typeIn row.id (Outline.setText row.id text doc)
        if prefixLength text == length before then
          setMenu (map { match: _, selected: 0 } (Completion.detect text offset))
        else moveIn (Outline.setText row.id text doc) { id: row.id, offset }

      pasted row lines range = do
        let
          before = prefixLength row.text
          isBare = Format.body row.text == ""
          start = if range.start == 0 then 0 else before + range.start
          end = if range.end == 0 then 0 else before + range.end
          target = if isBare then Outline.setText row.id "" doc else doc
          at = if isBare then { id: row.id, start: 0, end: 0 } else { id: row.id, start, end }
        for_ (Outline.paste at (Outline.fromPlain lines) target) apply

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
              [ R.strong_ [ R.text (if Array.length chosenIds == 1 then "1 bloco" else show (Array.length chosenIds) <> " blocos") ]
              , swatches Nothing (recolor chosen)
              , R.button { type: "button", title: "Duplicar (Ctrl+D)", onClick: handler_ (change (Outline.duplicate chosen doc)), children: [ Icon.copy ] }
              , R.button
                  { type: "button"
                  , title: "Excluir (Delete)"
                  , onClick: handler_ do
                      change (Outline.remove chosen doc)
                      unselect
                  , children: [ Icon.trash ]
                  }
              , R.button { type: "button", title: "Fechar (Esc)", onClick: handler_ unselect, children: [ Icon.close ] }
              ]
          }

      finishing = case finished of
        Just { id, kept } | kept || isJust (Outline.finishedList id doc) -> listFinish
          { count: maybe 0 (\list -> Array.length list.items) (Outline.finishedList id doc)
          , kept
          , keep: for_ (Outline.finishedList id doc) \list -> do
              change (Outline.recallList ("O que tinha na lista de " <> pageTitle name <> "?") list doc)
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
            , case Code.fromText row.text of
                Just snippet -> codeView row snippet
                Nothing -> if isFocused row then editor row else display row
            , if opened == Just row.id then menuFor row else empty
            ]
        }

      lead row = case Format.kindOf row.text of
        Format.Task -> checkbox row false
        Format.Done -> checkbox row true
        Format.Bullet -> R.span { className: "list-dot" }
        Format.Moment _ -> maybe empty Markup.moment (Moment.read row.text)
        _ -> empty

      classes row =
        [ "block"
        , case Format.kindOf row.text of
            Format.Title -> "is-title"
            Format.Subtitle -> "is-subtitle"
            Format.Quote -> "is-quote"
            Format.Done -> "is-checked"
            _ -> ""
        , if isFocused row then "is-focused" else ""
        , maybe "" (\color -> "is-colored " <> Look.toneOf color) row.color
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
        , title: "Arraste para mover, clique para opções (Ctrl+/)"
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
        , title: "Adicionar embaixo"
        , tabIndex: -1
        , onMouseDown: handler (preventDefault <<< stopPropagation) \_ -> pure unit
        , onClick: handler_ (openCommands (if row.text == "" then { doc, caret: { id: row.id, offset: 0 } } else Outline.insertAfter row.id "" doc))
        , children: [ Icon.plus ]
        }

      menuFor row = blockMenu
        { kind: if Code.fromText row.text == Nothing then Just (Format.kindOf row.text) else Nothing
        , color: row.color
        , onKind: closing \kind -> change (Outline.setText row.id (Format.turnInto kind row.text) doc)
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
        | Outline.hasChildren row.id doc = R.button
            { className: if Array.elem row.id collapsed then "handle has-children is-collapsed" else "handle has-children"
            , type: "button"
            , title: if Array.elem row.id collapsed then "Expandir" else "Recolher"
            , onClick: handler_ (toggle row.id)
            , children: [ R.span { className: "bullet", children: [] } ]
            }
        | otherwise = R.span { className: "handle", children: [ R.span { className: "bullet", children: [] } ] }

      codeView row snippet = codeEditor
        { snippet
        , focused: isFocused row
        , atEnd: maybe false (\c -> c.offset > 0) caret
        , onEscape: select row.id
        , onChange: \new -> typeIn row.id (Outline.setText row.id (Code.toText new) doc)
        , onFocus: unless (isFocused row) (moveTo { id: row.id, offset: 0 })
        , onLeaveUp: for_ (Outline.caretAbove row.id visibleDoc) moveTo
        , onLeaveDown: case Outline.caretBelow row.id visibleDoc of
            Just below -> moveTo below
            Nothing -> for_ (Outline.split { id: row.id, start: end, end } doc) apply
        , onRemove: do
            change (Outline.setText row.id "" doc)
            moveIn (Outline.setText row.id "" doc) { id: row.id, offset: 0 }
        }
        where
        end = String.length row.text

      display row = R.div
        { className: "block-text"
        , onClick: onPoint (Format.body row.text) \{ start, end } ->
            land (At start end) row.id (prefixLength row.text + end)
        , children: rowContent row
        }

      rowContent row
        | row.text == "" = [ R.span { className: "placeholder", children: [ R.text "Escreva aqui" ] } ]
        | row.text == "---" = [ R.hr {} ]
        | otherwise = Markup.render (Format.body row.text)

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
            , R.textarea
                { id: rowId row.id
                , value: Format.body row.text
                , onPaste: onPasteLines (pasted row)
                , rows: 1
                , spellCheck: false
                , placeholder: case Format.kindOf row.text of
                    Format.Title -> "Título"
                    Format.Subtitle -> "Subtítulo"
                    Format.Task -> "Tarefa"
                    _ -> "Escreva, ou digite / para ver tudo"
                , onChange: onEdit (edited row)
                , onKeyDown: keyHandler \press -> onKey row press
                , onFocus: handler_ (setCaret \c -> if map _.id c == Just row.id then c else Just { id: row.id, offset: 0 })
                , onBlur: onLeave do
                    setMenu Nothing
                    setCaret \c -> if map _.id c == Just row.id then Nothing else c
                }
            , completionMenu row
            , bubble
                { area: rowId row.id
                , text: Format.body row.text
                , format
                , onMore: setOpened (Just row.id)
                }
            ]
        }

      completionMenu row = case menu of
        Just open | not (Array.null choices) -> R.div
          { id: "completions"
          , className: "menu"
          , role: "listbox"
          , children: Array.concat (Array.mapWithIndex (choiceView row open.selected) choices)
          }
        _ -> empty

      choiceView row selected index item = heading <>
        [ choiceRow row selected index item ]
        where
        before = map _.group (Array.index choices (index - 1))
        heading
          | item.group /= "" && before /= Just item.group = [ R.div { key: "group-" <> item.group, className: "menu-group", children: [ R.text item.group ] } ]
          | otherwise = []

      choiceRow row selected index item = R.div
        { key: show index
        , id: if index == selected then "chosen-completion" else ""
        , className: if index == selected then "menu-item is-active" else "menu-item"
        , role: "option"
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
            "Enter" -> Just (mark row.id (Outline.cycleTask row.text))
            "b" -> Just (format Format.bold)
            "i" -> Just (format Format.italic)
            "e" -> Just (format Format.code)
            "s" | press.shift -> Just (format Format.strike)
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
            "Enter" | not press.shift && Format.afterQuestion { text: row.text, start: before + press.start, end: before + press.end } ->
              Just (apply (Outline.addChild row.id doc))
            "Enter" | not press.shift && not (insideFence press) -> enter row { start: before + press.start, end: before + press.end }
            "Tab" ->
              Just (restructure row.id (if press.shift then Outline.outdentRow (caretIn row press) doc else Outline.indentRow (caretIn row press) doc))
            "Backspace" | press.start == 0 && press.end == 0 && before > 0 ->
              Just do
                let plain = Outline.setText row.id (Format.body row.text) doc
                change plain
                moveIn plain { id: row.id, offset: 0 }
            "Backspace" | isStart && not (aboveIsCode row) -> apply <$> (Outline.mergeUp row.id doc <|> dropFirst row)
            "Delete" | isEnd && not isFolded && not (belowIsCode row) -> apply <$> Outline.mergeDown row.id Format.body doc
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
        isStart = press.start == 0 && press.end == 0
        isEnd = press.start == press.end && press.end == String.length press.value
        isFolded = Array.elem row.id collapsed && Outline.hasChildren row.id doc

      enter row at = case Format.continuing row.text of
        Just { next, own, isBare }
          | isBare -> Just do
              let plain = Outline.setText row.id "" doc
              change plain
              moveIn plain { id: row.id, offset: 0 }
          | at.start >= own -> do
              edit <- Outline.split { id: row.id, start: at.start, end: at.end } doc
              created <- Array.find (\r -> r.id == edit.caret.id) edit.doc.rows
              pure (apply { doc: Outline.setText created.id (next <> created.text) edit.doc, caret: { id: created.id, offset: length next } })
        _ -> apply <$> Outline.split { id: row.id, start: at.start, end: at.end } doc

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

      belowIsCode row = fromMaybe false do
        below <- Outline.caretBelow row.id doc
        found <- Array.find (\r -> r.id == below.id) doc.rows
        pure (isJust (Code.fromText found.text))

      aboveIsCode row = fromMaybe false do
        above <- Outline.caretAbove row.id doc
        found <- Array.find (\r -> r.id == above.id) doc.rows
        _ <- Code.fromText found.text
        pure (row.text /= "")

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

prefixLength :: String -> Int
prefixLength = String.length <<< Format.prefix <<< Format.kindOf

caretIn :: Row -> KeyPress -> Caret
caretIn row press = { id: row.id, offset: prefixLength row.text + press.start }

flipTask :: String -> String
flipTask text = Format.turnInto (if Format.kindOf text == Format.Done then Format.Task else Format.Done) text

saveLabel :: SaveState -> String
saveLabel = case _ of
  Saved -> "Salvo"
  Unsaved -> "Salvando..."
  Failed -> "Não salvo"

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
