module Lainbit.View.Select.Panel
  ( present
  , focusTrigger
  , showActive
  ) where

import Prelude

import Data.Array as Array
import Data.Foldable (for_, sequence_, traverse_)
import Data.Int (ceil, toNumber)
import Data.Maybe (Maybe(..), fromMaybe, isJust, maybe)
import Data.Number (fromString)
import Data.Traversable (sequence)
import Effect (Effect)
import Effect.Uncurried (mkEffectFn1)
import Lainbit.Browser (Thing, call, find, get, hear, make, page, run, set, thing)
import Lainbit.Dom.Element (box, contains, first, focusQuietly, isStill, media, pixels, style, styled, unstyle, viewport)
import Lainbit.Dom.Event (target)
import Web.DOM (Element, Node)
import Web.DOM.Element as Element

type Size = { width :: Number, height :: Number }

type Parts = { trigger :: Element, panel :: Element, list :: Element, search :: Maybe Element }

type Pose = { opacity :: Int, transform :: String }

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
  run "scrollIntoView" [ thing { block: "nearest", inline: "nearest" } ] (thing root)
  running :: Array Thing <- call "getAnimations" [] (thing panel)
  for_ running (run "cancel" [])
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
    void (animate panel [ hidden, shownPose ] { duration: 180, easing: "cubic-bezier(0.2, 1.2, 0.4, 1)", fill: "none" })

  sight <- make "IntersectionObserver"
    [ thing $ mkEffectFn1 \entries -> for_ (Array.last entries) \entry -> do
        isSeen <- get "isIntersecting" entry
        unless isSeen leave
    ]
  run "observe" [ thing root ] sight

  document <- get "document" page
  view :: Maybe Thing <- find "visualViewport" page
  let
    onScroll event = target event >>= maybe (pure false) (contains panel) >>= \isOwn -> unless isOwn follow
    onPress event = target event >>= maybe (pure false) (contains root) >>= \isOwn -> unless isOwn leave
    onFocusOut event = find "relatedTarget" event >>= traverse_ \next -> do
      isOwn <- contains root next
      unless isOwn close

  stops <- sequence
    ( [ hear "scroll" true page onScroll
      , hear "resize" false page (const follow)
      , hear "pointerdown" true document onPress
      , hear "focusout" false (thing root) onFocusOut
      ] <> maybe [] (\area -> [ hear "resize" false area (const follow), hear "scroll" false area (const follow) ]) view
    )

  pure do
    run "disconnect" [] sight
    sequence_ stops
    dismiss panel

dismiss :: Element -> Effect Unit
dismiss panel = do
  isHere <- get "isConnected" (thing panel)
  isCalm <- isStill
  if not isHere || isCalm then lower panel
  else do
    hidden <- hiddenPose panel
    leaving <- animate panel [ shownPose, hidden ] { duration: 110, easing: "ease-in", fill: "forwards" }
    void $ hear "finish" false leaving \_ -> do
      lower panel
      run "cancel" [] leaving

animate :: Element -> Array Pose -> { duration :: Int, easing :: String, fill :: String } -> Effect Thing
animate panel poses options = call "animate" [ thing poses, thing options ] (thing panel)

shownPose :: Pose
shownPose = { opacity: 1, transform: "none" }

hiddenPose :: Element -> Effect Pose
hiddenPose panel = do
  side <- Element.getAttribute "data-side" panel
  pure { opacity: 0, transform: "translateY(" <> (if side == Just "above" then "6px" else "-6px") <> ") scale(0.97)" }

raise :: Element -> Effect Unit
raise panel = do
  Element.setAttribute "data-open" "" panel
  rises <- canRise panel
  when rises do
    set "popover" "manual" (thing panel)
    isUp <- isRaised panel
    unless isUp (run "showPopover" [] (thing panel))

lower :: Element -> Effect Unit
lower panel = do
  rises <- canRise panel
  isUp <- if rises then isRaised panel else pure false
  when isUp (run "hidePopover" [] (thing panel))
  Element.removeAttribute "data-open" panel

canRise :: Element -> Effect Boolean
canRise panel = isJust <$> (find "showPopover" (thing panel) :: Effect (Maybe Thing))

isRaised :: Element -> Effect Boolean
isRaised panel = call "matches" [ thing ":popover-open" ] (thing panel)

measure :: Element -> Parts -> Effect Size
measure root { panel, list } = do
  traverse_ (\name -> unstyle name panel) [ "width", "height", "max-height" ]
  outer <- get "offsetHeight" (thing panel)
  inner <- Element.clientHeight list
  content <- Element.scrollHeight list
  own <- box panel
  least <- get "offsetWidth" (thing root)
  tallest <- fromString <$> styled "--tallest" panel
  let full = outer - inner + content
  pure { width: toNumber (ceil (max own.width least)) + 1.0, height: maybe full (min full) tallest }

showChosen :: Element -> Effect Unit
showChosen list = do
  chosen <- first "[aria-selected=\"true\"]" (Element.toParentNode list)
  middle <- case chosen of
    Nothing -> pure 0.0
    Just option -> do
      top <- get "offsetTop" (thing option)
      height <- get "offsetHeight" (thing option)
      room <- Element.clientHeight list
      pure (top - (room - height) / 2.0)
  Element.setScrollTop middle list

visible :: Effect { top :: Number, left :: Number, width :: Number, height :: Number }
visible = find "visualViewport" page >>= case _ of
  Nothing -> viewport <#> \{ width, height } -> { top: 0.0, left: 0.0, width, height }
  Just view -> { top: _, left: _, width: _, height: _ } <$> get "offsetTop" view <*> get "offsetLeft" view <*> get "width" view <*> get "height" view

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
  offset <- get "offsetTop" (thing option)
  size <- get "offsetHeight" (thing option)
  shownFrom <- Element.scrollTop list
  room <- Element.clientHeight list
  let
    top = offset - edge
    bottom = offset + size + edge
  if top < shownFrom then Element.setScrollTop top list
  else when (bottom > shownFrom + room) (Element.setScrollTop (bottom - room) list)
  where
  edge = 6.0
