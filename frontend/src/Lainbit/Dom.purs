module Lainbit.Dom
  ( module Lainbit.Dom.Caret
  , module Lainbit.Dom.Day
  , focusAt
  , selectAt
  , selectionIn
  , onLeave
  , onCopyRange
  , fieldKeys
  , menuKeys
  , onMouseOver
  , onSweep
  , onPressOutside
  , onLooseHistory
  , keepInView
  , liftIntoView
  , nudgeIntoView
  , focusTitle
  , awaitWriting
  , isAwaited
  , foldsOf
  , keepFolds
  , onWindowKey
  , onPageHide
  , onEdit
  , onShortcut
  , onAltShortcut
  , onEscape
  , reveal
  , startWriting
  , placeMenu
  , onDragOver
  , onBlockKey
  , onPasteLines
  , onBlockPaste
  , onPress
  , onMenu
  , blur
  , isNarrow
  ) where

import Prelude

import Control.Alt ((<|>))
import Data.Array as Array
import Data.Foldable (for_, traverse_)
import Data.Int as Int
import Data.Maybe (Maybe(..), fromMaybe, isJust, maybe)
import Data.String (Pattern(..), Replacement(..), contains, replaceAll, split, toLower, trim)
import Data.String.CodeUnits (drop, dropRight, length, slice, take, takeRight)
import Data.String.Regex (Regex, test)
import Data.String.Regex.Flags (noFlags)
import Data.String.Regex.Unsafe (unsafeRegex)
import Effect (Effect)
import Effect.Exception (try)
import Effect.Ref (Ref)
import Effect.Ref as Ref
import Effect.Unsafe (unsafePerformEffect)
import Lainbit.Dom.Caret (Highlight, KeyPress, Range, keyHandler, landOn, onPoint, watchSelection)
import Lainbit.Dom.Day (hour, journalDay, lastDays, monthTitle, pageTitle, weekday)
import Lainbit.Dom.Element (active, body, box, byId, click, first, focus, media, nearest, pixels, same, scrollTo, style, toggled, unfocus, unstyle, viewport, withId)
import Lainbit.Dom.Event (Event, Press, button, buttons, current, handling, hits, isDirect, isHandled, isRepeated, isShifted, kind, onWindow, pasted, point, pressOf, prevent, putCopied, related, stop, target)
import Lainbit.Dom.Field (fieldOf)
import Lainbit.Dom.Field as Field
import Lainbit.Dom.Range as Range
import React.Basic.Events (EventHandler)
import Web.DOM.Element as Element
import Web.DOM.Node (parentElement)
import Lainbit.Storage (Key)
import Lainbit.Storage as Storage

focusAt :: String -> Int -> Effect Unit
focusAt id offset = selectAt id offset offset

selectAt :: String -> Int -> Int -> Effect Unit
selectAt id start end = withId id \area -> do
  focus area
  Field.select start end area

selectionIn :: String -> Effect Range
selectionIn id = do
  area <- byId id
  found <- maybe (pure Nothing) fieldOf area
  pure (maybe { start: 0, end: 0 } (\{ start, end } -> { start, end }) found)

onLeave :: Effect Unit -> EventHandler
onLeave effect = handling \event -> do
  left <- target event
  focused <- active
  next <- related event
  isInBubble <- maybe (pure false) (map isJust <<< nearest ".bubble") next
  unless (isInBubble || maybe false (\element -> same element focused) left) effect

onCopyRange :: (Range -> Maybe String) -> EventHandler
onCopyRange choose = handling \event -> do
  area <- target event
  found <- maybe (pure Nothing) fieldOf area
  happened <- kind event
  for_ found \{ start, end } -> when (start /= end) $ for_ (choose { start, end }) \text -> do
    prevent event
    putCopied text event
    when (happened == "cut") Field.deleteSelected

fieldKeys :: { onEnter :: Effect Unit, onEscape :: Effect Unit } -> EventHandler
fieldKeys { onEnter, onEscape: leave } = handling \event -> do
  { key } <- pressOf event
  stop event
  when (key == "Enter") (prevent event *> onEnter)
  when (key == "Escape") (prevent event *> leave)

menuKeys :: (String -> Maybe (Effect Unit)) -> EventHandler
menuKeys decide = handling \event -> do
  { key } <- pressOf event
  stop event
  for_ (decide key) \effect -> prevent event *> effect

onMouseOver :: Effect Unit -> EventHandler
onMouseOver effect = handling \_ -> do
  canHover <- media "(hover: hover)"
  when canHover effect

onSweep :: Effect Unit -> EventHandler
onSweep effect = handling \event -> do
  held <- buttons event
  when (held == 1) do
    Range.clear
    effect

onPressOutside :: Effect Unit -> Effect (Effect Unit)
onPressOutside effect = onWindow "mousedown" \event -> do
  isInside <- hits ".block, .selection-bar, .popover-layer, .top-bar" event
  unless isInside effect

onLooseHistory :: Effect Unit -> Effect Unit -> Effect (Effect Unit)
onLooseHistory undo redo = onWindow "keydown" \event -> do
  handled <- isHandled event
  isWriting <- hits "input, textarea, [contenteditable]" event
  { key, shift, alt, command } <- pressOf event
  when (not handled && not alt && command && not isWriting) case toLower key of
    "y" -> prevent event *> redo
    "z" -> prevent event *> if shift then redo else undo
    _ -> pure unit

keepInView :: String -> Effect Unit
keepInView id = withId id \element -> do
  unstyle "translate" element
  nearby <- nearest "main, .beside" element
  page <- body
  { width } <- viewport
  room <- maybe (pure { left: 0.0, right: width }) (map (\{ left, right } -> { left, right }) <<< box) (nearby <|> page)
  own <- box element
  let
    left = max room.left 0.0 + 10.0
    right = min room.right width - 10.0
    shift = if own.left < left then left - own.left else min 0.0 (right - own.right)
  style "translate" (pixels shift <> " 0") element

liftIntoView :: String -> Effect Unit
liftIntoView id = withId id \element -> do
  toggled "is-above" false element
  unstyle "margin-block" element
  { height } <- viewport
  { bottom } <- box element
  when (bottom > height - 12.0) do
    toggled "is-above" true element
    { top } <- box element
    when (top < 12.0) (style "margin-bottom" (pixels (top - 12.0)) element)

nudgeIntoView :: String -> Effect Unit
nudgeIntoView id = withId id \element -> do
  unstyle "translate" element
  { width, height } <- viewport
  { right, bottom } <- box element
  let
    left = min 0.0 (width - 12.0 - right)
    up = min 0.0 (height - 12.0 - bottom)
  style "translate" (pixels left <> " " <> pixels up) element

focusTitle :: String -> Effect Unit
focusTitle id = withId id \element -> do
  writing <- nearest ".writing" element
  title <- maybe (pure Nothing) (first "#page-title" <<< Element.toParentNode) writing
  for_ title \found -> do
    focus found
    size <- maybe 0 (length <<< _.value) <$> fieldOf found
    Field.select size size found

awaited :: Ref (Maybe String)
awaited = unsafePerformEffect (Ref.new Nothing)

awaitWriting :: String -> Effect Unit
awaitWriting name = Ref.write (Just name) awaited

isAwaited :: String -> Effect Boolean
isAwaited name = do
  isNamed <- eq (Just name) <$> Ref.read awaited
  when isNamed (Ref.write Nothing awaited)
  pure isNamed

foldsOf :: String -> Effect (Array String)
foldsOf name = fromMaybe [] <$> Storage.read (foldsKey name)

keepFolds :: String -> Array String -> Effect Unit
keepFolds name texts = void $ try
  if Array.null texts then Storage.remove (foldsKey name)
  else Storage.write (foldsKey name) texts

foldsKey :: String -> Key (Array String)
foldsKey name = Storage.key ("lainbit.folded." <> name)

onWindowKey :: (String -> Maybe (Effect Unit)) -> Effect (Effect Unit)
onWindowKey decide = onWindow "keydown" \event -> do
  repeated <- isRepeated event
  { key, alt, command } <- pressOf event
  isWriting <- hits "input, textarea" event
  unless (repeated || command || alt || isWriting) do
    for_ (decide key) \effect -> do
      prevent event
      effect

onPageHide :: Effect Unit -> Effect (Effect Unit)
onPageHide effect = onWindow "pagehide" (const effect)

onEdit :: ({ value :: String, caret :: Int } -> Effect Unit) -> EventHandler
onEdit effect = handling \event -> do
  area <- target event
  found <- maybe (pure Nothing) fieldOf area
  for_ found \{ value, start } -> effect { value, caret: start }

onShortcut :: String -> Effect Unit -> Effect (Effect Unit)
onShortcut letter effect = onWindow "keydown" \event -> do
  { key, alt, command } <- pressOf event
  handled <- isHandled event
  when (command && not alt && not handled && toLower key == letter) do
    prevent event
    effect

onAltShortcut :: String -> Effect Unit -> Effect (Effect Unit)
onAltShortcut code effect = onWindow "keydown" \event -> do
  press <- pressOf event
  when (press.alt && not press.command && press.code == code) do
    prevent event
    effect

onEscape :: Effect Unit -> Effect (Effect Unit)
onEscape effect = onWindow "keydown" \event -> do
  { key } <- pressOf event
  when (key == "Escape") effect

reveal :: String -> Effect Unit
reveal id = withId id (scrollTo "nearest")

startWriting :: String -> Effect Unit
startWriting id = withId id \notes -> do
  scrollTo "start" notes
  first ".write-here" (Element.toParentNode notes) >>= traverse_ click

placeMenu :: String -> Effect Unit
placeMenu id = withId id \menu -> do
  parent <- parentElement (Element.toNode menu)
  for_ parent \line -> do
    { top, bottom } <- box line
    { height } <- viewport
    full <- Element.scrollHeight menu
    let
      below = height - bottom - 24.0
      above = top - 84.0
      isAbove = below < min full 340.0 && above > below
    toggled "is-above" isAbove menu
    style "max-height" (pixels (max 140.0 (min 340.0 (if isAbove then above else below)))) menu

onDragOver :: (Number -> Effect Unit) -> EventHandler
onDragOver effect = handling \event -> do
  prevent event
  stop event
  over <- current event
  { y } <- point event
  for_ over \element -> do
    { top, height } <- box element
    effect ((y - top) / height)

onBlockKey :: (Press -> Maybe (Effect Unit)) -> EventHandler
onBlockKey decide = handling \event -> do
  isOwn <- isDirect event
  press <- pressOf event
  when isOwn do
    for_ (decide press) \effect -> do
      prevent event
      effect

onPasteLines :: (String -> Range -> Effect Unit) -> EventHandler
onPasteLines effect = handling \event -> do
  area <- target event
  text <- pasted event
  found <- maybe (pure Nothing) fieldOf area
  for_ found \{ value, start, end } -> pasteInto effect event text value { start, end }

pasteInto :: (String -> Range -> Effect Unit) -> Event -> String -> String -> Range -> Effect Unit
pasteInto effect event text value { start, end } = do
  let
    chosen = slice start end value
    isInsideFence = Int.even (Array.length (split (Pattern "```") (take start value)))
    words = trim chosen
    lead = spacesBefore chosen
    trail = spacesAfter chosen
    isLinking = words /= "" && not (hasBreak chosen) && test address (trim text)
  unless isInsideFence do
    if isLinking then do
      prevent event
      insert (lead <> "[" <> words <> "](" <> trim text <> ")" <> trail)
    else when (hasBreak text) do
      prevent event
      if hasBreak (trim text) then effect text { start, end }
      else insert (replaceAll (Pattern "\n") (Replacement "") text)
  where
  hasBreak = contains (Pattern "\n")
  insert = Field.insert
  spacesBefore part = if take 1 part == " " then " " <> spacesBefore (drop 1 part) else ""
  spacesAfter part = if takeRight 1 part == " " then spacesAfter (dropRight 1 part) <> " " else ""

address :: Regex
address = unsafeRegex "^https?:\\/\\/[^\\s()]+$" noFlags

onBlockPaste :: (String -> Effect Unit) -> EventHandler
onBlockPaste effect = handling \event -> do
  isOwn <- isDirect event
  when isOwn do
    text <- pasted event
    when (trim text /= "") do
      prevent event
      effect text

onPress :: Effect Unit -> Effect Unit -> EventHandler
onPress plain shifted = handling \event -> do
  pressed <- button event
  isControl <- hits "a, button, input, select" event
  isShift <- isShifted event
  isTyping <- hits "textarea" event
  when (pressed == 0 && not isControl) do
    if isShift && not isTyping then do
      prevent event
      shifted
    else plain

onMenu :: ({ x :: Number, y :: Number } -> Effect Unit) -> EventHandler
onMenu effect = handling \event -> do
  prevent event
  stop event
  happened <- kind event
  over <- current event
  spot <- point event
  for_ over \element -> do
    { left, bottom } <- box element
    effect (if happened == "contextmenu" then spot else { x: left, y: bottom })

blur :: String -> Effect Unit
blur id = withId id unfocus

isNarrow :: Effect Boolean
isNarrow = media "(max-width: 900px)"
