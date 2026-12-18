module Lainbit.Stage
  ( open
  , travel
  , repaint
  , fold
  , present
  , Throw(..)
  , deal
  , petalsFrom
  , shower
  , follow
  ) where

import Prelude

import Control.Alt ((<|>))
import Control.Parallel (parTraverse_, parallel, sequential)
import Data.Array as Array
import Data.Array.NonEmpty as NonEmpty
import Data.Foldable (for_, traverse_)
import Data.Int (toNumber)
import Data.Maybe (Maybe(..), fromMaybe, isJust, isNothing, maybe)
import Data.Number (cos, pi, sin, sqrt)
import Data.String (Pattern(..), split)
import Data.String.CodeUnits (length, slice)
import Data.String.Regex (Regex, match)
import Data.String.Regex.Flags (global)
import Data.String.Regex.Unsafe (unsafeRegex)
import Data.Traversable (for, traverse)
import Effect (Effect)
import Effect.Aff (Aff, Milliseconds(..), attempt, delay, launchAff_)
import Effect.Class (liftEffect)
import Effect.Ref (Ref)
import Effect.Ref as Ref
import Effect.Timer (setTimeout)
import Effect.Unsafe (unsafePerformEffect)
import Lainbit.Dom.Animation (Animation, animate, frame)
import Lainbit.Dom.Animation as Animation
import Lainbit.Dom.Element (appendTo, body, box, create, digits, elementAt, every, first, focusQuietly, isHidden, isStill, media, nearest, pixels, remove, root, same, style, styled, toggled, unstyle, viewport)
import Lainbit.Dom.Event (Event, clickAt, fromNative, onWindowFirst, point, target)
import Lainbit.Dom.Image (decoded, sourceOf)
import Lainbit.Dom.Transition (Transition)
import Lainbit.Dom.Transition as Transition
import Lainbit.Global (random)
import React.Basic.DOM (flushSync)
import Unsafe.Reference (unsafeRefEq)
import Web.DOM (Element)
import Web.DOM.Element as Element
import Web.DOM.ParentNode (ParentNode)
import Web.Event.Event (EventType(..))
import Web.Event.EventTarget (EventListener, addEventListener, eventListener, removeEventListener)
import Web.HTML (window)
import Web.HTML.HTMLDocument as HTMLDocument
import Web.HTML.HTMLElement as HTMLElement
import Web.HTML.Location as Location
import Web.HTML.Window (document)
import Web.HTML.Window as Window

data Throw = Back | Away

kinds :: Array String
kinds = [ "is-repainting", "is-travelling", "is-diving", "is-forward", "is-backward", "is-folding", "is-dealing", "is-back", "is-away", "is-presenting" ]

touched :: Ref (Maybe Element)
touched = unsafePerformEffect (Ref.new Nothing)

follow :: Effect (Effect Unit)
follow = do
  pressed <- onWindowFirst "pointerdown" keep
  typed <- onWindowFirst "keydown" keep
  pure (pressed *> typed)
  where
  keep event = target event >>= flip Ref.write touched

running :: Ref (Maybe Transition)
running = unsafePerformEffect (Ref.new Nothing)

shown :: Ref String
shown = unsafePerformEffect (currentHash >>= Ref.new)

currentHash :: Effect String
currentHash = window >>= Window.location >>= Location.hash

wholePage :: Effect ParentNode
wholePage = HTMLDocument.toParentNode <$> (window >>= document)

flushed :: Effect Unit -> Aff Unit
flushed = liftEffect <<< flushSync

passing :: EventListener
passing = unsafePerformEffect (eventListener (passClick <<< fromNative))

passClick :: Event -> Effect Unit
passClick event = do
  playing <- Ref.read running
  everything <- root
  clicked <- target event
  spot <- point event
  for_ playing \transition -> when (same everything clicked) do
    Transition.skip transition
    launchAff_ do
      Transition.finished transition
      liftEffect do
        below <- elementAt spot
        for_ below \element -> do
          when (isJust (HTMLElement.fromElement element)) (focusQuietly element)
          clickAt element

play :: Array String -> Aff Unit -> Effect Unit -> Effect Unit
play chosen update clean = do
  canPlay <- Transition.isSupported
  away <- isHidden
  isCalm <- isStill
  if not canPlay || away || isCalm then do
    Ref.read running >>= traverse_ Transition.skip
    clean
    launchAff_ update
  else do
    wear chosen
    transition <- Transition.start update
    Ref.write (Just transition) running
    everything <- root
    addEventListener (EventType "click") passing false (Element.toEventTarget everything)
    launchAff_ (void (attempt (Transition.ready transition)))
    launchAff_ do
      void (attempt (Transition.finished transition))
      liftEffect do
        clean
        latest <- Ref.read running
        when (maybe false (unsafeRefEq transition) latest) do
          Ref.write Nothing running
          removeEventListener (EventType "click") passing false (Element.toEventTarget everything)
          wear []

wear :: Array String -> Effect Unit
wear chosen = do
  everything <- root
  for_ kinds \kind -> toggled kind false everything
  for_ chosen \kind -> toggled kind true everything

open :: Effect Unit
open = do
  isCalm <- isStill
  unless isCalm do
    everything <- root
    toggled "is-opening" true everything
    void (setTimeout 2600 (toggled "is-opening" false everything))

eventTarget :: Effect (Maybe Element)
eventTarget = Ref.read touched

repaint :: Effect Unit -> Effect Unit
repaint update = do
  clicked <- eventTarget
  button <- join <$> traverse (nearest "button") clicked
  { width, height } <- viewport
  from <- maybe (pure { x: width / 2.0, y: height / 2.0 }) (map middle <<< box) button
  let
    across = max from.x (width - from.x)
    down = max from.y (height - from.y)
  everything <- root
  style "--spread-x" (pixels from.x) everything
  style "--spread-y" (pixels from.y) everything
  style "--spread-reach" (pixels (sqrt (across * across + down * down))) everything
  play [ "is-repainting" ] (liftEffect update) (pure unit)

middle :: Element.DOMRect -> { x :: Number, y :: Number }
middle { left, top, width, height } = { x: left + width / 2.0, y: top + height / 2.0 }

isVisible :: Element -> Effect Boolean
isVisible element = do
  { width, top, bottom } <- box element
  { height } <- viewport
  pure (width > 0.0 && bottom > 0.0 && top < height)

coverNow :: Effect (Maybe Element)
coverNow = do
  cover <- wholePage >>= first "main :is(.cover, .banner)"
  Array.head <$> Array.filterA isVisible (Array.fromFoldable cover)

pictureTo :: String -> Effect (Maybe Element)
pictureTo hash = do
  links <- wholePage >>= every "main a" >>= Array.filterA (map (eq (Just hash)) <<< Element.getAttribute "href")
  pictures <- traverse pictureOf links
  Array.head <$> Array.filterA isVisible (Array.catMaybes pictures)
  where
  pictureOf link = artOf link >>= case _ of
    Just own -> pure (Just own)
    Nothing -> nearest ".subject" link >>= maybe (pure Nothing) artOf
  artOf = first ":scope > .art" <<< Element.toParentNode

placeOf :: String -> Int
placeOf hash = fromMaybe (-1) (Array.elemIndex (fromMaybe "" (Array.index (split (Pattern "/") hash) 1)) places)
  where
  places = [ "", "vestibular", "notas", "mapa", "pagina", "trilha", "assunto", "revisao", "progresso" ]

scenesOf :: Element -> Effect (Array String)
scenesOf cover = do
  painted <- styled "background-image" cover
  images <- every ":scope > img" (Element.toParentNode cover)
  drawings <- traverse sourceOf images
  pure (map address (maybe [] (Array.catMaybes <<< NonEmpty.toArray) (match painting painted)) <> drawings)
  where
  address found = slice 5 (length found - 2) found

painting :: Regex
painting = unsafeRegex "url\\(\"([^\"]+)\"\\)" global

coverReady :: Int -> Aff Unit
coverReady tries = when (tries > 0) do
  cover <- liftEffect (wholePage >>= first "main :is(.cover, .banner, .review)")
  case cover of
    Just found -> do
      scenes <- liftEffect (scenesOf found)
      sequential (parallel (parTraverse_ decoded scenes) <|> parallel (delay (Milliseconds 350.0)))
    Nothing -> delay (Milliseconds 16.0) *> coverReady (tries - 1)

naming :: Element -> Effect Unit
naming = style "view-transition-name" "land"

unnaming :: Element -> Effect Unit
unnaming = unstyle "view-transition-name"

travel :: Effect Unit -> Effect Unit
travel update = do
  from <- Ref.read shown
  to <- currentHash
  Ref.write to shown
  named <- Ref.new []
  let
    name = traverse_ \element -> do
      naming element
      Ref.modify_ (flip Array.snoc element) named
    clean = Ref.read named >>= traverse_ unnaming
  cover <- coverNow
  opened <- maybe (pure Nothing) (const (pictureTo to)) cover
  canPlay <- Transition.isSupported
  isCalm <- isStill
  when (canPlay && not isCalm) (name (opened <|> cover))
  let direction = if placeOf to >= placeOf from then "is-forward" else "is-backward"
  play [ "is-travelling", if isNothing opened then direction else "is-diving" ] (arrive { from, to, direction, isOpening: isJust opened, name, clean, update }) clean

type Trip =
  { from :: String
  , to :: String
  , direction :: String
  , isOpening :: Boolean
  , name :: Maybe Element -> Effect Unit
  , clean :: Effect Unit
  , update :: Effect Unit
  }

arrive :: Trip -> Aff Unit
arrive { from, to, direction, isOpening, name, clean, update } = do
  flushed update
  playing <- liftEffect (Ref.read running)
  when (isJust playing) do
    coverReady 12
    liftEffect do
      clean
      closed <- if isOpening then pure Nothing else pictureTo from
      if isJust closed && placeOf to < placeOf from then do
        everything <- root
        toggled direction false everything
        toggled "is-diving" true everything
        name closed
      else coverNow >>= name

fold :: Effect Unit -> Effect Unit
fold update = do
  isSmall <- media "(max-width: 900px)"
  if isSmall then update
  else do
    cover <- coverNow
    for_ cover naming
    play [ "is-folding" ] (flushed update) (for_ cover unnaming)

present :: Effect Unit -> Effect Unit
present update = do
  before <- scenery
  play [ "is-presenting", if isJust before.screen then "is-away" else "is-back" ] (move before) (pure unit)
  where
  scenery = do
    page <- wholePage
    moon <- first ".together-stage:not(.is-mini) .grove-moon" page >>= traverse box
    screen <- first ":is(.together-screen, .together-faces)" page >>= traverse box
    pure { moon, screen }

  move before = do
    flushed update
    liftEffect do
      after <- scenery
      for_ (before.moon <|> after.moon) \moon -> do
        for_ (before.screen <|> after.screen) (aim (middle moon))
        when (isJust before.moon) (scatter (middle moon) 40 (moon.width * 0.75))

  aim moon screen = do
    everything <- root
    let
      x = moon.x - screen.left
      y = moon.y - screen.top
      across = max x (screen.width - x)
      down = max y (screen.height - y)
    style "--spread-x" (pixels x) everything
    style "--spread-y" (pixels y) everything
    style "--spread-reach" (pixels (sqrt (across * across + down * down))) everything

deal :: Throw -> Effect Unit -> Effect Unit
deal throw update = play [ "is-dealing", way ] (flushed update) (pure unit)
  where
  way = case throw of
    Back -> "is-back"
    Away -> "is-away"

luck :: Effect Number
luck = random

scatter :: { x :: Number, y :: Number } -> Int -> Number -> Effect Unit
scatter from count spread = do
  isCalm <- isStill
  unless isCalm do
    layer <- create "div"
    Element.setClassName "scattered" layer
    body >>= traverse_ \top -> appendTo top layer
    flights <- for (Array.range 0 (count - 1)) (fly from count spread layer)
    launchAff_ do
      parTraverse_ (void <<< attempt <<< Animation.finished) flights
      liftEffect (remove layer)

fly :: { x :: Number, y :: Number } -> Int -> Number -> Element -> Int -> Effect Animation
fly { x, y } count spread layer index = do
  petal <- create "span"
  angle <- luck <#> \chance -> -pi * (0.1 + (0.8 * (toNumber index + chance)) / toNumber count)
  reach <- luck <#> \chance -> spread * (0.55 + chance * 0.6)
  turn <- luck <#> \chance -> (chance - 0.5) * 540.0
  size <- luck <#> \chance -> 8.0 + chance * 7.0
  let
    across = cos angle * reach
    up = sin angle * reach
    moved right down = "translate(" <> pixels right <> ", " <> pixels down <> ")"
    turned degrees = " rotate(" <> digits degrees <> "deg)"
  style "left" (pixels x) petal
  style "top" (pixels y) petal
  style "width" (pixels size) petal
  style "height" (pixels (size * 0.66)) petal
  appendTo layer petal
  duration <- luck <#> \chance -> 900.0 + chance * 500.0
  animate
    [ (frame "translate(-50%, -50%) scale(0.2)" 1.0) { easing = "cubic-bezier(0.1, 0.8, 0.3, 1)" }
    , (frame (moved across up <> turned (turn * 0.5)) 1.0) { offset = Just 0.4, easing = "cubic-bezier(0.4, 0, 0.8, 0.6)" }
    , frame (moved (across * 1.35 - 14.0) (up + spread * 1.3) <> turned turn <> " scaleX(0.5)") 0.0
    ]
    { duration, easing: "linear", fill: "both" }
    petal

petalsFrom :: Effect Unit
petalsFrom = do
  clicked <- eventTarget
  top <- body
  for_ clicked \element -> unless (same element top) do
    place <- box element
    scatter (middle place) 9 46.0

shower :: Effect Unit
shower = eventTarget >>= traverse_ \clicked -> do
  friend <- wholePage >>= first "main .cover > .art"
  visible <- Array.filterA isVisible (Array.fromFoldable friend)
  place <- box (fromMaybe clicked (Array.head visible))
  scatter (middle place) 34 170.0
