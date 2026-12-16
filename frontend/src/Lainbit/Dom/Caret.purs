module Lainbit.Dom.Caret
  ( KeyPress
  , Range
  , Highlight
  , keyHandler
  , landOn
  , onPoint
  , watchSelection
  ) where

import Prelude

import Data.Array as Array
import Data.Foldable (foldM, foldl, for_, maximum, minimum, traverse_)
import Data.Maybe (Maybe(..), fromMaybe, isJust, maybe)
import Data.Number (abs)
import Data.String (Pattern(..), stripPrefix, toCodePointArray)
import Data.String as String
import Data.String.CodeUnits (drop, indexOf', length, take)
import Data.Traversable (for, traverse)
import Effect (Effect)
import Effect.Ref (Ref)
import Effect.Ref as Ref
import Effect.Timer (setTimeout)
import Effect.Unsafe (unsafePerformEffect)
import Lainbit.Dom.Element (active, box, byId, first, focus, lineHeight, nearest, same, withId)
import Lainbit.Dom.Event (current, handling, isComposing, onTarget, onWindow, onWindowFirst, point, pressOf, prevent, target)
import Lainbit.Dom.Field as Field
import Lainbit.Dom.Range as DomRange
import React.Basic.Events (EventHandler)
import Unsafe.Reference (unsafeRefEq)
import Web.DOM (Element, Node)
import Web.DOM.DOMTokenList as Tokens
import Web.DOM.Element as Element
import Web.DOM.Node as Node
import Web.DOM.NodeList as NodeList
import Web.DOM.NonDocumentTypeChildNode (previousElementSibling)
import Web.DOM.CharacterData as CharacterData
import Web.DOM.Text as Text
import Web.HTML (window)
import Web.HTML.HTMLDocument as HTMLDocument
import Web.HTML.Window as Window

type KeyPress =
  { key :: String
  , code :: String
  , shift :: Boolean
  , alt :: Boolean
  , command :: Boolean
  , value :: String
  , start :: Int
  , end :: Int
  , first :: Boolean
  , last :: Boolean
  }

type Range = { start :: Int, end :: Int }

type Highlight = { x :: Number, y :: Number, isBelow :: Boolean, start :: Int, end :: Int }

type Point = { x :: Number, y :: Number }

column :: Ref (Maybe Number)
column = unsafePerformEffect (Ref.new Nothing)

textsIn :: Node -> Effect (Array Node)
textsIn node = do
  children <- Node.childNodes node >>= NodeList.toArray
  Array.concat <$> for children \child -> if isJust (Text.fromNode child) then pure [ child ] else textsIn child

dataOf :: Node -> Effect String
dataOf node = maybe (pure "") (CharacterData.data_ <<< Text.toCharacterData) (Text.fromNode node)

charactersOf :: Element -> Effect (Maybe (Array Point))
charactersOf area = do
  before <- previousElementSibling (Element.toNonDocumentTypeChildNode area)
  isMirror <- maybe (pure false) (Element.classList >=> \names -> Tokens.contains names "block-mirror") before
  if not isMirror then pure Nothing
  else do
    range <- DomRange.new
    texts <- maybe (pure []) (textsIn <<< Element.toNode) before
    Just <<< Array.concat <$> for texts \text -> do
      size <- length <$> dataOf text
      for (Array.filter (_ < size) (Array.range 0 size)) (placeIn range text)

placeIn :: DomRange.Range -> Node -> Int -> Effect Point
placeIn range text index = do
  DomRange.around text index (index + 1) range
  { left, top, height } <- DomRange.box range
  pure { x: left, y: top + height / 2.0 }

sharesLine :: Number -> Point -> Point -> Boolean
sharesLine height a b = abs (a.y - b.y) < height / 2.0

isVertical :: String -> Boolean
isVertical key = Array.elem key [ "ArrowUp", "ArrowDown" ]

linesAround :: Element -> Range -> Effect { first :: Boolean, last :: Boolean }
linesAround area { start, end } = do
  found <- charactersOf area
  height <- lineHeight area
  case found of
    Just characters
      | Just from <- Array.index characters start
      , Just to <- Array.index characters end
      , Just opening <- Array.head characters
      , Just closing <- Array.last characters -> do
          backward <- Field.isBackward area
          Ref.modify_ (Just <<< fromMaybe (if backward then from else to).x) column
          pure { first: sharesLine height from opening, last: sharesLine height to closing }
    _ -> pure { first: true, last: true }

keyHandler :: (KeyPress -> Maybe (Effect Unit)) -> EventHandler
keyHandler decide = handling \event -> do
  composing <- isComposing event
  pointed <- target event
  unless composing $ for_ pointed \area -> do
    { key, code, shift, alt, command } <- pressOf event
    unless (isVertical key) (Ref.write Nothing column)
    { value, start, end } <- fieldIn area
    lines <- if isVertical key then linesAround area { start, end } else pure { first: true, last: true }
    for_ (decide { key, code, shift, alt, command, value, start, end, first: lines.first, last: lines.last }) \effect -> do
      prevent event
      effect

fieldIn :: Element -> Effect Field.Field
fieldIn area = fromMaybe { value: "", start: 0, end: 0 } <$> Field.fieldOf area

selectionOf :: Element -> Effect Range
selectionOf area = fieldIn area <#> \{ start, end } -> { start, end }

landOn :: String -> Boolean -> Effect Unit
landOn id onLastLine = withId id \area -> do
  focus area
  found <- charactersOf area
  height <- lineHeight area
  aim <- Ref.read column
  for_ found \characters -> do
    let
      edge = if onLastLine then Array.last characters else Array.head characters
      offset = fromMaybe 0 (edge >>= \line -> nearestTo (fromMaybe line.x aim) (sharesLine height line) characters)
    Field.select offset offset area

nearestTo :: Number -> (Point -> Boolean) -> Array Point -> Maybe Int
nearestTo x isOnLine characters = _.index <$> foldl closer Nothing (Array.mapWithIndex (\index point -> { index, point }) characters)
  where
  distance { point } = abs (point.x - x)
  closer best next
    | not (isOnLine next.point) = best
    | otherwise = case best of
        Just kept | distance kept <= distance next -> best
        _ -> Just next

afterFormula :: String -> Int -> Int
afterFormula source from = case indexOf' (Pattern "$") from source of
  Nothing -> from
  Just open ->
    let
      mark = if isJust (stripPrefix (Pattern "$$") (drop open source)) then "$$" else "$"
    in
      maybe (length source) (_ + length mark) (indexOf' (Pattern mark) (open + length mark) source)

sourceOffset :: String -> Element -> Maybe DomRange.Spot -> Effect Int
sourceOffset source root = case _ of
  Nothing -> pure (length source)
  Just spot -> do
    isInside <- Node.contains (Element.toNode root) spot.node
    placeholder <- first ".placeholder" (Element.toParentNode root)
    if not isInside || isJust placeholder then pure (length source)
    else do
      before <- DomRange.new
      DomRange.aroundContents (Element.toNode root) before
      DomRange.endAt spot before
      texts <- textsIn (Element.toNode root)
      _.at <$> foldM (advance before spot) { at: 0, formula: Nothing, isOver: false } texts
  where
  advance before spot state text
    | state.isOver = pure state
    | otherwise = do
        isIn <- DomRange.isBefore text before
        formula <- Node.parentElement text >>= maybe (pure Nothing) (nearest ".katex")
        content <- dataOf text
        pure case formula of
          _ | not isIn -> state { isOver = true }
          Just around | same around state.formula -> state
          Just _ -> state { at = afterFormula source state.at, formula = formula }
          Nothing -> state { at = foldl skip state.at (map String.singleton (toCodePointArray (if unsafeRefEq text spot.node then take spot.offset content else content))) }

  skip at character = maybe at (_ + length character) (indexOf' (Pattern character) at source)

onPoint :: String -> (Range -> Effect Unit) -> EventHandler
onPoint source effect = handling \event -> current event >>= traverse_ \root -> do
  { isCollapsed, anchor, focus: focused } <- DomRange.chosen
  inside <- traverse (maybe (pure false) (\spot -> Node.contains (Element.toNode root) spot.node)) [ anchor, focused ]
  spots <- if not isCollapsed && Array.all identity inside then pure [ anchor, focused ] else Array.singleton <$> (point event >>= DomRange.spotAt)
  offsets <- traverse (sourceOffset source root) spots
  DomRange.clear
  Ref.write Nothing column
  effect { start: fromMaybe 0 (minimum offsets), end: fromMaybe 0 (maximum offsets) }

watchSelection :: String -> (Maybe Highlight -> Effect Unit) -> Effect (Effect Unit)
watchSelection id effect = do
  pressing <- Ref.new false
  let
    measure = do
      found <- byId id
      isPressing <- Ref.read pressing
      unless isPressing (for_ found \area -> highlightIn area >>= traverse_ effect)
  document <- HTMLDocument.toEventTarget <$> (window >>= Window.document)
  changed <- onTarget "selectionchange" document (const measure)
  pressed <- onWindowFirst "pointerdown" \event -> do
    pointed <- target event
    for_ pointed \element -> do
      bubble <- nearest ".bubble" element
      Ref.write (not (isJust bubble)) pressing
  released <- onWindowFirst "pointerup" \_ -> do
    Ref.write false pressing
    void (setTimeout 0 measure)
  typed <- onWindow "keyup" (const measure)
  pure (changed *> pressed *> released *> typed)

highlightIn :: Element -> Effect (Maybe (Maybe Highlight))
highlightIn area = do
  { start, end } <- selectionOf area
  isFocused <- same area <$> active
  if not isFocused || start == end then pure (Just Nothing)
  else do
    characters <- fromMaybe [] <$> charactersOf area
    height <- lineHeight area
    parent <- Node.parentElement (Element.toNode area)
    frame <- traverse box parent
    pure do
      { left, top } <- frame
      let chosen = Array.slice start end characters
      opening <- Array.head chosen
      closing <- Array.last chosen
      let line = Array.filter (\character -> sharesLine height character opening) chosen
      from <- Array.head line
      to <- Array.last line
      let
        half = height / 2.0
        isBelow = opening.y - half < 130.0
      pure $ Just
        { x: (from.x + to.x) / 2.0 - left
        , y: if isBelow then closing.y + half - top else opening.y - half - top
        , isBelow
        , start
        , end
        }
