module Lainbit.View.Outliner.Session
  ( Session
  , Input
  , Page
  , Cursor
  , Folding
  , BlockSelection
  , Editing
  , Finished
  , MathSpot
  , Keyed
  , UseSession(..)
  , useSession
  ) where

import Prelude
import Prim hiding (Row)

import Data.Array as Array
import Data.Foldable (for_)
import Data.Maybe (Maybe(..), fromMaybe, isJust, maybe)
import Data.Newtype (class Newtype)
import Data.String.CodeUnits (length)
import Effect (Effect)
import Lainbit.Autosave (SaveState)
import Lainbit.Completion as Completion
import Lainbit.Dom (Range, landOn, reveal, selectAt, selectionIn)
import Lainbit.Dom.Element (focusQuietly, withId)
import Lainbit.Editor.Block (Content(..), contentOf)
import Lainbit.Editor.Focus (Focus, Landing(..))
import Lainbit.Editor.Focus as Focus
import Lainbit.Editor.Rows (cleared, opening, prefixLength, recolored, rowOf, textOf)
import Lainbit.Editor.Typing (Swap, typed)
import Lainbit.Format as Format
import Lainbit.Outline (Caret, Doc, Edit, Row, RowId, Span)
import Lainbit.Outline as Outline
import Lainbit.Rich (Mark)
import Lainbit.Rich as Rich
import Lainbit.Stage as Stage
import Lainbit.View.Outliner.Document (Step, UseDocument, useDocument)
import Lainbit.View.Outliner.Ids (blockId)
import React.Basic.Hooks (Hook, UseLayoutEffect, UseRef, UseState, coerceHook, readRef, useLayoutEffect, useRef, useState, useState', writeRef, (/\))
import React.Basic.Hooks as React

type Finished = { id :: RowId, kept :: Boolean }

type MathSpot = { id :: RowId, value :: String, caret :: Int }

type Keyed = { value :: String, caret :: Int }

type Input =
  { name :: String
  , onError :: String -> Effect Unit
  , onSaved :: Effect Unit
  , onSpot :: MathSpot -> Effect Unit
  }

type Page =
  { saveState :: SaveState
  , dueIds :: Array String
  , start :: Doc -> Effect Unit
  , flush :: Effect Unit
  , rename :: String -> Effect Unit -> Effect Unit
  , remove :: Effect Unit -> Effect Unit
  }

type Cursor =
  { focus :: Focus
  , isFocused :: Row -> Boolean
  , setFocus :: (Focus -> Focus) -> Effect Unit
  , land :: Landing -> Caret -> Effect Unit
  , moveTo :: Caret -> Effect Unit
  , moveIn :: Doc -> Caret -> Effect Unit
  , backTo :: { id :: RowId, range :: Range } -> Effect Unit
  , jumpTo :: RowId -> Effect Unit
  , rest :: Caret -> Effect Unit
  , toggleStyle :: Mark -> Effect Unit
  }

type Folding =
  { collapsed :: Array RowId
  , toggle :: RowId -> Effect Unit
  , toggleAll :: Effect Unit
  , unfoldTo :: RowId -> Doc -> Effect Unit
  , setFolded :: Array RowId -> Effect Unit
  }

type BlockSelection =
  { span :: Maybe Span
  , chosen :: Array RowId
  , spanOf :: RowId -> Span
  , press :: RowId -> Effect Unit
  , sweep :: RowId -> Effect Unit
  }

type Editing =
  { change :: Doc -> Effect Unit
  , replace :: Doc -> Caret -> Effect Unit
  , typeIn :: RowId -> Doc -> Effect Unit
  , typeKeystroke :: Row -> Keyed -> Effect Unit
  , apply :: Edit -> Effect Unit
  , restructure :: RowId -> Maybe Edit -> Effect Unit
  , shift :: (Caret -> Doc -> Maybe Edit) -> Effect Unit
  , edit :: (Doc -> Doc) -> Effect Unit
  , insert :: (Maybe RowId -> Doc -> Edit) -> Effect Unit
  , changeLatest :: (Doc -> Doc) -> Effect Unit
  , travel :: Step -> Effect Unit
  , mark :: RowId -> String -> Effect Unit
  , clear :: Row -> Effect Unit
  , recolor :: Span -> Maybe String -> Effect Unit
  , openCommands :: Edit -> Effect Unit
  , writeFirst :: Effect Unit
  , enterFirst :: Effect Unit
  , writeAtEnd :: Effect Unit
  , finished :: Maybe Finished
  , setFinished :: Maybe Finished -> Effect Unit
  }

type Session =
  { name :: String
  , doc :: Doc
  , visible :: Doc
  , page :: Page
  , cursor :: Cursor
  , folding :: Folding
  , selection :: BlockSelection
  , editing :: Editing
  }

newtype UseSession hooks = UseSession
  ( UseLayoutEffect { caret :: Maybe Caret, moves :: Int }
      ( UseRef (Array Mark)
          ( UseRef (Maybe Swap)
              ( UseRef (Maybe Caret)
                  ( UseRef (Maybe RowId)
                      ( UseRef Landing
                          ( UseState (Maybe Finished)
                              (UseState (Array RowId) (UseState Focus (UseDocument hooks)))
                          )
                      )
                  )
              )
          )
      )
  )

derive instance Newtype (UseSession hooks) _

useSession :: Input -> Hook UseSession Session
useSession { name, onError, onSaved, onSpot } = coerceHook React.do
  document <- useDocument { name, onError, onSaved }
  focus /\ setFocus <- useState Focus.none
  collapsed /\ setCollapsed <- useState ([] :: Array RowId)
  finished /\ setFinished <- useState' (Nothing :: Maybe Finished)
  landing <- useRef Stay
  pressed <- useRef (Nothing :: Maybe RowId)
  resting <- useRef (Nothing :: Maybe Caret)
  lastSwap <- useRef (Nothing :: Maybe Swap)
  styles <- useRef ([] :: Array Mark)

  let
    doc = document.doc
    caret = focus.caret
    selected = focus.selection
    area = blockId name

    visible = doc { rows = Outline.visibleRows collapsed doc }

    span = map (\picked -> Outline.ordered picked.anchor picked.head doc) selected
    chosen = maybe [] (\spanned -> map _.id (Outline.spanRows spanned doc)) span
    spanOf id = if Array.elem id chosen then fromMaybe (Outline.single id) span else Outline.single id

    isFocused row = map _.id caret == Just row.id

    land spot spotted = do
      writeRef landing spot
      writeRef styles []
      setFocus (Focus.landed spotted)

    moveTo spotted = moveIn doc spotted

    moveIn current spotted = land (At at at) spotted
      where
      at = max 0 (spotted.offset - maybe 0 (prefixLength <<< _.text) (rowOf spotted.id current))

    backTo { id, range } =
      let
        text = textOf id doc
      in
        land (Shown range.start range.end) { id, offset: prefixLength text + (Rich.sourceRange (Format.body text) range).end }

    unfoldTo id current = do
      let hiding = Outline.ancestors id current
      setCollapsed (Array.filter (\folded -> not (Array.elem folded hiding)))

    change = document.record

    replace altered spotted = change altered *> moveIn altered spotted

    typeIn id new = do
      setFinished Nothing
      document.recordTyping id new

    apply step = do
      change step.doc
      unfoldTo step.caret.id step.doc
      moveIn step.doc step.caret

    restructure id step = for_ step \moved -> do
      range <- selectionIn (area id)
      change moved.doc
      unfoldTo id moved.doc
      land (Shown range.start range.end) { id, offset: moved.caret.offset }

    shift step = for_ caret \spotted -> restructure spotted.id (step spotted doc)

    edit alter = do
      let altered = alter doc
      when (Outline.toBlocks altered /= Outline.toBlocks doc) (change altered)

    insert step = apply (step (map _.id caret) doc)

    mark id text = do
      let new = Outline.setText id text doc
      change new
      case Outline.finishedList id new of
        Just _ -> setFinished (Just { id, kept: false }) *> Stage.shower
        Nothing -> setFinished Nothing *> when (Format.kindOf text == Format.Done) Stage.petalsFrom

    travel step = do
      kept <- keptSelection
      moved <- document.travel step
      for_ moved \current -> do
        setFinished Nothing
        setFocus Focus.closedMenu
        for_ (Outline.changedAt doc current) \spotted -> do
          unfoldTo spotted.id current
          case kept of
            Just held | held.id == spotted.id && sameWords spotted.id current ->
              let
                text = textOf spotted.id current
              in
                land (Shown held.range.start held.range.end) { id: spotted.id, offset: prefixLength text + (Rich.sourceRange (Format.body text) held.range).end }
            _ -> moveIn current spotted

    keptSelection = case caret of
      Just at -> do
        range <- selectionIn (blockId name at.id)
        pure (if range.start /= range.end then Just { id: at.id, range } else Nothing)
      Nothing -> pure Nothing

    sameWords id current = wordsOf doc == wordsOf current
      where
      wordsOf from = Rich.shown (Format.body (textOf id from))

    toggle id = do
      let isHidingCaret = maybe false (\spotted -> Array.elem id (Outline.ancestors spotted.id doc)) caret
      setCollapsed \ids -> if Array.elem id ids then Array.delete id ids else Array.cons id ids
      when isHidingCaret (for_ (rowOf id doc) \row -> moveTo { id, offset: length row.text })

    toggleAll = setCollapsed \ids ->
      if Array.null ids then map _.id (Array.filter (\row -> Outline.hasChildren row.id doc) doc.rows) else []

    clear row = let step = cleared row.id doc in replace step.doc step.caret

    recolor spanned color = change (recolored spanned color doc)

    typeKeystroke row { value, caret: at } = do
      rested <- readRef resting
      swapped <- readRef lastSwap
      pendingStyles <- readRef styles
      let
        result = typed { row, value, caret: at, resting: rested, swapped, styles: pendingStyles }
        new = Outline.setText row.id result.text doc
      typeIn row.id new
      writeRef lastSwap result.swap
      writeRef styles []
      writeRef resting (Just { id: row.id, offset: result.offset - prefixLength result.text })
      case contentOf (row { text = result.text }) of
        Equation inner -> moveIn new { id: row.id, offset: 2 + length inner }
        _ | result.isLiteral -> setFocus (Focus.menuFor (Completion.detect result.text result.offset))
        _ -> moveIn new { id: row.id, offset: result.offset }

    toggleStyle style = do
      current <- readRef styles
      writeRef styles (if Array.elem style current then Array.delete style current else Array.snoc current style)

    sweep id = do
      origin <- readRef pressed
      for_ origin \from -> when (from /= id || isJust selected) do
        setFocus (Focus.selected { anchor: from, head: id })

    press id = do
      writeRef pressed (Just id)
      setFocus Focus.unselected

    jumpTo id = for_ (rowOf id doc) \row -> do
      unfoldTo row.id doc
      moveTo { id: row.id, offset: prefixLength row.text }
      reveal (area row.id)

    openCommands step = do
      let written = Outline.setText step.caret.id "/" step.doc
      change written
      unfoldTo step.caret.id written
      moveIn written { id: step.caret.id, offset: 1 }
      setFocus (Focus.menuFor (Completion.detect "/" 1))

    writeAtEnd = case Array.last doc.rows of
      Just row | row.text == "" -> moveTo { id: row.id, offset: 0 }
      _ -> apply (Outline.append "" doc)

    writeFirst = case Array.head doc.rows of
      Just row | row.text == "" -> moveTo { id: row.id, offset: 0 }
      Just _ -> apply (opening doc)
      Nothing -> writeAtEnd

    enterFirst = case Array.head doc.rows of
      Just row -> moveTo { id: row.id, offset: prefixLength row.text }
      Nothing -> writeAtEnd

  useLayoutEffect { caret, moves: focus.moves } do
    for_ caret \spotted -> do
      spot <- readRef landing
      writeRef landing Stay
      let
        source = Format.body (textOf spotted.id doc)
        visibleAt = Rich.shownAt source
        spotArea = area spotted.id
      case spot of
        Stay -> pure unit
        Quietly -> do
          writeRef resting (Just { id: spotted.id, offset: 0 })
          withId spotArea focusQuietly
          onSpot { id: spotted.id, value: Rich.shown source, caret: 0 }
        Shown start end -> do
          writeRef resting Nothing
          selectAt spotArea start end
          onSpot { id: spotted.id, value: Rich.shown source, caret: end }
        At start end -> do
          writeRef resting (if start == end then Just { id: spotted.id, offset: start } else Nothing)
          selectAt spotArea (visibleAt start) (visibleAt end)
          onSpot { id: spotted.id, value: Rich.shown source, caret: visibleAt end }
        OnFirstLine -> landOn spotArea false
        OnLastLine -> landOn spotArea true
    pure (pure unit)

  pure
    { name
    , doc
    , visible
    , page:
        { saveState: document.saveState
        , dueIds: document.dueIds
        , start: document.start
        , flush: document.flush
        , rename: document.rename
        , remove: document.remove
        }
    , cursor:
        { focus
        , isFocused
        , setFocus
        , land
        , moveTo
        , moveIn
        , backTo
        , jumpTo
        , rest: \spot -> writeRef resting (Just spot)
        , toggleStyle
        }
    , folding:
        { collapsed
        , toggle
        , toggleAll
        , unfoldTo
        , setFolded: \ids -> setCollapsed \_ -> ids
        }
    , selection:
        { span
        , chosen
        , spanOf
        , press
        , sweep
        }
    , editing:
        { change
        , replace
        , typeIn
        , typeKeystroke
        , apply
        , restructure
        , shift
        , edit
        , insert
        , changeLatest: document.recordOnLatest
        , travel
        , mark
        , clear
        , recolor
        , openCommands
        , writeFirst
        , enterFirst
        , writeAtEnd
        , finished
        , setFinished
        }
    }
