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
  , now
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
  , stored
  , store
  , onDragOver
  , onBlockKey
  , onPasteLines
  , onBlockPaste
  , onPress
  , onMenu
  , copyText
  , blur
  , isNarrow
  ) where

import Prelude

import Data.Argonaut.Core (stringify)
import Data.Argonaut.Decode (decodeJson, parseJson)
import Data.Argonaut.Encode (encodeJson)
import Data.Array as Array
import Data.Either (hush)
import Data.Foldable (for_, traverse_)
import Data.Int as Int
import Data.Maybe (Maybe(..), fromMaybe, isJust, maybe)
import Data.String (Pattern(..), Replacement(..), contains, replaceAll, split, toLower, trim)
import Data.String.CodeUnits (length, slice, take)
import Data.String.Regex (Regex, test)
import Data.String.Regex.Flags (noFlags)
import Data.String.Regex.Unsafe (unsafeRegex)
import Effect (Effect)
import Effect.Exception (try)
import Effect.Ref (Ref)
import Effect.Ref as Ref
import Effect.Uncurried (mkEffectFn1)
import Effect.Unsafe (unsafePerformEffect)
import Lainbit.Browser (Thing, call, find, get, page, run, thing)
import Lainbit.Dom.Caret (Highlight, KeyPress, Range, keyHandler, landOn, onPoint, watchSelection)
import Lainbit.Dom.Day (hour, journalDay, lastDays, monthTitle, pageTitle, weekday)
import Lainbit.Dom.Element (active, box, byId, click, first, focus, media, nearest, pixels, same, style, toggled, unstyle, viewport, withId)
import Lainbit.Dom.Event (Press, current, hits, onWindow, pressOf, prevent, stop, target)
import React.Basic.Events (EventHandler)
import Unsafe.Reference (unsafeRefEq)
import Web.DOM (Element)
import Web.DOM.Element as Element
import Web.DOM.Node (parentElement)
import Web.HTML (window)
import Web.HTML.Window as Window
import Web.Storage.Storage as Storage

handling :: (Thing -> Effect Unit) -> EventHandler
handling effect = mkEffectFn1 (effect <<< thing)

focusAt :: String -> Int -> Effect Unit
focusAt id offset = selectAt id offset offset

selectAt :: String -> Int -> Int -> Effect Unit
selectAt id start end = withId id \area -> do
  focus area
  selects <- find "setSelectionRange" (thing area)
  when (isJust (selects :: Maybe Thing)) (run "setSelectionRange" [ thing start, thing end ] (thing area))

selectionIn :: String -> Effect Range
selectionIn id = do
  area <- byId id
  let edge name = maybe (pure 0) (map (fromMaybe 0) <<< find name <<< thing) area
  { start: _, end: _ } <$> edge "selectionStart" <*> edge "selectionEnd"

onLeave :: Effect Unit -> EventHandler
onLeave effect = handling \event -> do
  left <- target event
  focused <- active
  next <- find "relatedTarget" event
  isInBubble <- maybe (pure false) (map isJust <<< nearest ".bubble") next
  unless (isInBubble || maybe false (\element -> same element focused) left) effect

onCopyRange :: (Range -> Maybe String) -> EventHandler
onCopyRange choose = handling \event -> do
  area <- get "target" event
  start <- get "selectionStart" area
  end <- get "selectionEnd" area
  kind :: String <- get "type" event
  when (start /= end) $ for_ (choose { start, end }) \text -> do
    prevent event
    get "clipboardData" event >>= run "setData" [ thing "text/plain", thing text ]
    when (kind == "cut") (get "document" page >>= run "execCommand" [ thing "delete" ])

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
  buttons <- get "buttons" event
  when (buttons == 1) do
    call "getSelection" [] page >>= run "removeAllRanges" []
    effect

onPressOutside :: Effect Unit -> Effect (Effect Unit)
onPressOutside effect = onWindow "mousedown" \event -> do
  isInside <- hits ".block, .selection-bar, .popover-layer, .top-bar" event
  unless isInside effect

onLooseHistory :: Effect Unit -> Effect Unit -> Effect (Effect Unit)
onLooseHistory undo redo = onWindow "keydown" \event -> do
  isHandled <- get "defaultPrevented" event
  isWriting <- hits "input, textarea, [contenteditable]" event
  { key, shift, alt, command } <- pressOf event
  when (not isHandled && not alt && command && not isWriting) case toLower key of
    "y" -> prevent event *> redo
    "z" -> prevent event *> if shift then redo else undo
    _ -> pure unit

now :: Effect Number
now = get "performance" page >>= call "now" []

keepInView :: String -> Effect Unit
keepInView id = withId id \element -> do
  unstyle "translate" element
  nearby <- nearest "main, .beside" element
  body <- get "document" page >>= get "body"
  { width } <- viewport
  room <- box (fromMaybe body nearby)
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
    size <- length <$> get "value" (thing found)
    run "setSelectionRange" [ thing size, thing size ] (thing found)

awaited :: Ref (Maybe String)
awaited = unsafePerformEffect (Ref.new Nothing)

awaitWriting :: String -> Effect Unit
awaitWriting name = Ref.write (Just name) awaited

isAwaited :: String -> Effect Boolean
isAwaited name = do
  isNamed <- eq (Just name) <$> Ref.read awaited
  when isNamed (Ref.write Nothing awaited)
  pure isNamed

stored :: String -> Effect (Maybe String)
stored key = window >>= Window.localStorage >>= Storage.getItem key

store :: String -> String -> Effect Unit
store key content = window >>= Window.localStorage >>= Storage.setItem key content

foldsOf :: String -> Effect (Array String)
foldsOf name = do
  saved <- try (stored (foldsKey name))
  pure (fromMaybe [] (join (hush saved) >>= \text -> hush (parseJson text >>= decodeJson)))

keepFolds :: String -> Array String -> Effect Unit
keepFolds name texts = void $ try
  if Array.null texts then window >>= Window.localStorage >>= Storage.removeItem (foldsKey name)
  else store (foldsKey name) (stringify (encodeJson texts))

foldsKey :: String -> String
foldsKey name = "lainbit.folded." <> name

onWindowKey :: (String -> Maybe (Effect Unit)) -> Effect (Effect Unit)
onWindowKey decide = onWindow "keydown" \event -> do
  isRepeated <- get "repeat" event
  { key, alt, command } <- pressOf event
  isWriting <- hits "input, textarea" event
  unless (isRepeated || command || alt || isWriting) do
    for_ (decide key) \effect -> do
      prevent event
      effect

onPageHide :: Effect Unit -> Effect (Effect Unit)
onPageHide effect = onWindow "pagehide" (const effect)

onEdit :: ({ value :: String, caret :: Int } -> Effect Unit) -> EventHandler
onEdit effect = handling \event -> do
  area <- get "target" event
  value <- get "value" area
  caret <- get "selectionStart" area
  effect { value, caret }

onShortcut :: String -> Effect Unit -> Effect (Effect Unit)
onShortcut letter effect = onWindow "keydown" \event -> do
  { key, alt, command } <- pressOf event
  isHandled <- get "defaultPrevented" event
  when (command && not alt && not isHandled && toLower key == letter) do
    prevent event
    effect

onAltShortcut :: String -> Effect Unit -> Effect (Effect Unit)
onAltShortcut code effect = onWindow "keydown" \event -> do
  { alt, command } <- pressOf event
  pressed <- get "code" event
  when (alt && not command && pressed == code) do
    prevent event
    effect

onEscape :: Effect Unit -> Effect (Effect Unit)
onEscape effect = onWindow "keydown" \event -> do
  key <- get "key" event
  when (key == "Escape") effect

reveal :: String -> Effect Unit
reveal id = withId id (scrollTo "nearest")

scrollTo :: String -> Element -> Effect Unit
scrollTo block element = run "scrollIntoView" [ thing { block } ] (thing element)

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
  { top, height } <- current event >>= box
  y <- get "clientY" event
  effect ((y - top) / height)

isDirect :: Thing -> Effect Boolean
isDirect event = do
  pressed :: Thing <- get "target" event
  unsafeRefEq pressed <$> get "currentTarget" event

onBlockKey :: (Press -> Maybe (Effect Unit)) -> EventHandler
onBlockKey decide = handling \event -> do
  isOwn <- isDirect event
  press <- pressOf event
  when isOwn do
    for_ (decide press) \effect -> do
      prevent event
      effect

pastedText :: Thing -> Effect String
pastedText event = replaceAll (Pattern "\r") (Replacement "") <$> (get "clipboardData" event >>= call "getData" [ thing "text/plain" ])

onPasteLines :: (String -> Range -> Effect Unit) -> EventHandler
onPasteLines effect = handling \event -> do
  area <- get "target" event
  text <- pastedText event
  value <- get "value" area
  start <- get "selectionStart" area
  end <- get "selectionEnd" area
  let
    chosen = slice start end value
    isInsideFence = Int.even (Array.length (split (Pattern "```") (take start value)))
    isLinking = chosen /= "" && not (hasBreak chosen) && test address (trim text)
  unless isInsideFence do
    if isLinking then do
      prevent event
      insert ("[" <> chosen <> "](" <> trim text <> ")")
    else when (hasBreak text) do
      prevent event
      if hasBreak (trim text) then effect text { start, end }
      else insert (replaceAll (Pattern "\n") (Replacement "") text)
  where
  hasBreak = contains (Pattern "\n")
  insert text = get "document" page >>= run "execCommand" [ thing "insertText", thing false, thing text ]

address :: Regex
address = unsafeRegex "^https?:\\/\\/[^\\s()]+$" noFlags

onBlockPaste :: (String -> Effect Unit) -> EventHandler
onBlockPaste effect = handling \event -> do
  isOwn <- isDirect event
  when isOwn do
    text <- pastedText event
    when (trim text /= "") do
      prevent event
      effect text

onPress :: Effect Unit -> Effect Unit -> EventHandler
onPress plain shifted = handling \event -> do
  button <- get "button" event
  isControl <- hits "a, button, input, select" event
  isShift <- get "shiftKey" event
  when (button == 0 && not isControl) do
    if isShift then do
      prevent event
      shifted
    else plain

onMenu :: ({ x :: Number, y :: Number } -> Effect Unit) -> EventHandler
onMenu effect = handling \event -> do
  prevent event
  stop event
  kind <- get "type" event
  { left, bottom } <- current event >>= box
  x <- get "clientX" event
  y <- get "clientY" event
  effect (if kind == "contextmenu" then { x, y } else { x: left, y: bottom })

copyText :: String -> Effect Unit
copyText text = do
  clipboard <- get "navigator" page >>= find "clipboard"
  for_ clipboard (run "writeText" [ thing text ])

blur :: String -> Effect Unit
blur id = withId id (run "blur" [] <<< thing)

isNarrow :: Effect Boolean
isNarrow = media "(max-width: 900px)"
