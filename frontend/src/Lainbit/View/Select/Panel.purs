module Lainbit.View.Select.Panel
  ( present
  , focusTrigger
  , showActive
  ) where

import Prelude

import Data.Foldable (sequence_, traverse_)
import Data.Int (ceil, toNumber)
import Data.Maybe (Maybe(..), fromMaybe, maybe)
import Data.Number (fromString)
import Data.Traversable (sequence)
import Effect (Effect)
import Lainbit.Dom.Animation (Frame, animate, frame)
import Lainbit.Dom.Animation as Animation
import Lainbit.Dom.Element (box, contains, first, focusQuietly, heightOf, isConnected, isStill, media, offsetTop, pixels, scrollNear, style, styled, unstyle, widthOf)
import Lainbit.Dom.Event (onTarget, onTargetFirst, onWindow, onWindowFirst, related, target)
import Lainbit.Dom.Popover as Popover
import Lainbit.Dom.Viewport (onChange, onLeaveView, visible)
import Web.DOM (Element, Node)
import Web.DOM.Element as Element
import Web.HTML (window)
import Web.HTML.HTMLDocument as HTMLDocument
import Web.HTML.Window as Window

type Size = { width :: Number, height :: Number }

type Parts = { trigger :: Element, panel :: Element, list :: Element, search :: Maybe Element }

withParts :: forall a. a -> Node -> (Element -> Parts -> Effect a) -> Effect a
withParts fallback node effect = case Element.fromNode node of
  Nothing -> pure fallback
  Just root -> do
    let inside selector = first selector (Element.toParentNode root)
    trigger <- inside ".select-trigger"
    panel <- inside ".select-panel"
    list <- inside ".select-options"
    search <- inside ".select-search input"
    maybe (pure fallback) (effect root) ({ trigger: _, panel: _, list: _, search } <$> trigger <*> panel <*> list)

present :: { atEnd :: Boolean, close :: Effect Unit } -> Node -> Effect (Effect Unit)
present { atEnd, close } node = withParts (pure unit) node \root parts@{ trigger, panel, list, search } -> do
  scrollNear root
  Animation.cancelAll panel
  raise panel

  wanted <- measure root parts
  let
    follow = place root panel wanted atEnd
    leave = focusQuietly trigger *> close
  follow
  showChosen list

  isTouch <- media "(pointer: coarse)"
  focusQuietly (if isTouch then list else fromMaybe list search)

  isCalm <- isStill
  unless isCalm do
    hidden <- hiddenPose panel
    void (animate [ hidden, shownPose ] { duration: 180.0, easing: "cubic-bezier(0.2, 1.2, 0.4, 1)", fill: "none" } panel)

  unseen <- onLeaveView root leave
  document <- HTMLDocument.toEventTarget <$> (window >>= Window.document)
  let
    onScroll event = target event >>= maybe (pure false) (contains panel) >>= \isOwn -> unless isOwn follow
    onPress event = target event >>= maybe (pure false) (contains root) >>= \isOwn -> unless isOwn leave
    onFocusOut event = related event >>= traverse_ \next -> do
      isOwn <- contains root next
      unless isOwn close

  stops <- sequence
    [ onWindowFirst "scroll" onScroll
    , onWindow "resize" (const follow)
    , onTargetFirst "pointerdown" document onPress
    , onTarget "focusout" (Element.toEventTarget root) onFocusOut
    , onChange follow
    , pure unseen
    ]

  pure do
    sequence_ stops
    dismiss panel

dismiss :: Element -> Effect Unit
dismiss panel = do
  isHere <- isConnected panel
  isCalm <- isStill
  if not isHere || isCalm then lower panel
  else do
    hidden <- hiddenPose panel
    leaving <- animate [ shownPose, hidden ] { duration: 110.0, easing: "ease-in", fill: "forwards" } panel
    Animation.onFinish leaving do
      lower panel
      Animation.cancel leaving

shownPose :: Frame
shownPose = frame "none" 1.0

hiddenPose :: Element -> Effect Frame
hiddenPose panel = do
  side <- Element.getAttribute "data-side" panel
  pure (frame ("translateY(" <> (if side == Just "above" then "6px" else "-6px") <> ") scale(0.97)") 0.0)

raise :: Element -> Effect Unit
raise panel = do
  Element.setAttribute "data-open" "" panel
  Popover.raise panel

lower :: Element -> Effect Unit
lower panel = do
  Popover.lower panel
  Element.removeAttribute "data-open" panel

measure :: Element -> Parts -> Effect Size
measure root { panel, list } = do
  traverse_ (\name -> unstyle name panel) [ "width", "height", "max-height" ]
  outer <- heightOf panel
  inner <- Element.clientHeight list
  content <- Element.scrollHeight list
  own <- box panel
  least <- widthOf root
  tallest <- fromString <$> styled "--tallest" panel
  let full = outer - inner + content
  pure { width: toNumber (ceil (max own.width least)) + 1.0, height: maybe full (min full) tallest }

showChosen :: Element -> Effect Unit
showChosen list = do
  chosen <- first "[aria-selected=\"true\"]" (Element.toParentNode list)
  middle <- case chosen of
    Nothing -> pure 0.0
    Just option -> do
      top <- offsetTop option
      tall <- heightOf option
      room <- Element.clientHeight list
      pure (top - (room - tall) / 2.0)
  Element.setScrollTop middle list

place :: Element -> Element -> Size -> Boolean -> Effect Unit
place root panel wanted atEnd = do
  view <- visible
  own <- box root
  let
    floor = view.top + view.height - edge
    ceiling = view.top + edge
    below = floor - own.bottom - gap
    above = own.top - gap - ceiling
    isAbove = wanted.height > below && above > below
    height = min wanted.height (max (if isAbove then above else below) least)
    width = min wanted.width (view.width - 2.0 * edge)
    top = if isAbove then own.top - gap - height else own.bottom + gap
    left = if atEnd then own.right - width else own.left
  Element.setAttribute "data-side" (if isAbove then "above" else "below") panel
  style "width" (pixels width) panel
  style "height" (if isAbove then pixels height else "") panel
  style "max-height" (pixels height) panel
  style "top" (pixels (max ceiling (min top (floor - height)))) panel
  style "left" (pixels (max (view.left + edge) (min left (view.left + view.width - edge - width)))) panel
  where
  gap = 6.0
  edge = 8.0
  least = 140.0

focusTrigger :: Node -> Effect Unit
focusTrigger node = withParts unit node \_ { trigger } -> focusQuietly trigger

showActive :: Node -> Effect Unit
showActive node = withParts unit node \_ { list } -> first ".is-active" (Element.toParentNode list) >>= traverse_ \option -> do
  offset <- offsetTop option
  size <- heightOf option
  shownFrom <- Element.scrollTop list
  room <- Element.clientHeight list
  let
    top = offset - edge
    bottom = offset + size + edge
  if top < shownFrom then Element.setScrollTop top list
  else when (bottom > shownFrom + room) (Element.setScrollTop (bottom - room) list)
  where
  edge = 6.0
