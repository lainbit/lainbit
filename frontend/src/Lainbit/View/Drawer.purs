module Lainbit.View.Drawer
  ( hold
  , onToggleKey
  , pullDown
  ) where

import Prelude

import Data.Array as Array
import Data.Foldable (for_, sequence_, traverse_)
import Data.Maybe (Maybe(..), fromMaybe, isJust, isNothing, maybe)
import Data.Traversable (sequence, traverse)
import Effect (Effect)
import Effect.Ref as Ref
import Lainbit.Browser (Thing, call, find, get, hear, page, run, thing)
import Lainbit.Dom.Element (active, byId, click, contains, every, first, focus, focusQuietly, media, nearest, pixels, root, same, style, unstyle, withId)
import Lainbit.Dom.Event (Press, hits, onWindow, pressOf, prevent, stop, target)
import Web.DOM (Element)
import Web.DOM.Element as Element

type Pull = { from :: Number, at :: Number, time :: Number, speed :: Number }

hold :: String -> String -> Effect Unit -> Effect (Effect Unit)
hold id fallback close = byId id >>= maybe (pure (pure unit)) \drawer -> do
  opener <- active
  block <- join <$> traverse (nearest ".block") opener
  dragging <- Ref.new false
  let
    isInside event = target event >>= maybe (pure false) (contains drawer)

    onPress event = isInside event >>= \isIn -> Ref.write isIn dragging

    onClick event = do
      isDraggingOut <- Ref.read dragging
      isOut <- isOutside drawer event
      when (not isDraggingOut && isOut) do
        prevent event
        stop event
        close

    onKey event = do
      press <- pressOf event
      isComposing <- get "isComposing" event
      isIn <- isInside event
      if press.key == "Escape" && not isComposing then do
        stop event
        prevent event
        close
      else if press.key == "Tab" then turn drawer press event
      else unless isIn (keepKey event)

  stops <- sequence
    [ hear "mousedown" true page onPress
    , hear "click" true page onClick
    , hear "keydown" true page onKey
    , hear "keydown" false (thing drawer) keepKey
    ]
  focusQuietly drawer
  pure do
    sequence_ stops
    goBackTo opener block fallback

keepKey :: Thing -> Effect Unit
keepKey event = do
  { alt, command } <- pressOf event
  unless (alt || command) (stop event)

isOutside :: Element -> Thing -> Effect Boolean
isOutside drawer event = target event >>= case _ of
  Nothing -> pure false
  Just pressed -> do
    everything <- root
    isIn <- contains drawer pressed
    isError <- hits ".error-bar" event
    pure (not (same pressed (Just everything)) && not isIn && not isError)

turn :: Element -> Press -> Thing -> Effect Unit
turn drawer { shift } event = do
  stops <- every reachable (Element.toParentNode drawer) >>= Array.filterA isShown
  focused <- active
  isIn <- maybe (pure false) (contains drawer) focused
  let
    last = if shift then Array.head stops else Array.last stops
    next = if shift then Array.last stops else Array.head stops
    isAtStart = shift && same drawer focused
    isAtEnd = maybe (isNothing focused) (\element -> same element focused) last
  when (not isIn || isAtStart || isAtEnd) do
    prevent event
    for_ next focus

reachable :: String
reachable = "button, summary, textarea, input, select, a[href], [tabindex='0']"

isShown :: Element -> Effect Boolean
isShown element = do
  checks :: Maybe Thing <- find "checkVisibility" (thing element)
  parent :: Maybe Element <- find "offsetParent" (thing element)
  if isJust checks then call "checkVisibility" [] (thing element) else pure (isJust parent)

goBackTo :: Maybe Element -> Maybe Element -> String -> Effect Unit
goBackTo opener block fallback = do
  body <- get "document" page >>= get "body"
  kept <- Array.filterA isConnected (Array.filter (not <<< same body <<< Just) (Array.fromFoldable opener))
  text <- map join $ Array.filterA isConnected (Array.fromFoldable block) >>= Array.head >>> traverse (first ".block-text" <<< Element.toParentNode)
  case Array.head kept, text of
    Just element, _ -> focusQuietly element
    _, Just writing -> click writing
    _, _ -> withId fallback focusQuietly
  where
  isConnected = get "isConnected" <<< thing

onToggleKey :: String -> Effect Unit -> Effect (Effect Unit)
onToggleKey key toggle = onWindow "keydown" \event -> do
  press <- pressOf event
  isRepeated <- get "repeat" event
  when (press.command && not press.alt && press.key == key) do
    prevent event
    unless isRepeated toggle

pullDown :: String -> Effect Unit -> Effect (Effect Unit)
pullDown id close = do
  drawer <- byId id
  grip <- join <$> traverse (first ":scope > header" <<< Element.toParentNode) drawer
  fromMaybe (pure (pure unit)) (slide close <$> drawer <*> grip)

slide :: Effect Unit -> Element -> Element -> Effect (Effect Unit)
slide close drawer grip = do
  pulling <- Ref.new Nothing
  let
    start event = do
      isPrimary <- get "isPrimary" event
      isButton <- hits "button" event
      isSmall <- media "(max-width: 760px)"
      when (isPrimary && not isButton && isSmall) do
        { y, time } <- momentOf event
        Ref.write (Just { from: y, at: y, time, speed: 0.0 }) pulling
        pointer :: Thing <- get "pointerId" event
        run "setPointerCapture" [ pointer ] (thing grip)
        style "transition" "none" drawer

    move event = Ref.read pulling >>= traverse_ \pull -> do
      { y, time } <- momentOf event
      let next = { from: pull.from, at: y, time, speed: (y - pull.at) / max (time - pull.time) 1.0 }
      Ref.write (Just next) pulling
      style "transform" ("translateY(" <> pixels (max (next.at - next.from) 0.0) <> ")") drawer

    end event = Ref.read pulling >>= traverse_ \pull -> do
      { time } <- momentOf event
      kind <- get "type" event
      height <- get "offsetHeight" (thing drawer)
      Ref.write Nothing pulling
      unstyle "transition" drawer
      unstyle "transform" drawer
      when (kind == "pointerup" && isPulled height time pull) close

  stops <- sequence
    [ hear "pointerdown" false (thing grip) start
    , hear "pointermove" false (thing grip) move
    , hear "pointerup" false (thing grip) end
    , hear "pointercancel" false (thing grip) end
    ]
  pure (sequence_ stops)

momentOf :: Thing -> Effect { y :: Number, time :: Number }
momentOf event = { y: _, time: _ } <$> get "clientY" event <*> get "timeStamp" event

isPulled :: Number -> Number -> Pull -> Boolean
isPulled height time pull = distance > 0.0 && (isThrown || distance > height / 4.0)
  where
  distance = pull.at - pull.from
  isThrown = pull.speed > 0.5 && time - pull.time < 80.0
