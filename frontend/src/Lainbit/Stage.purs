module Lainbit.Stage
  ( open
  , travel
  , repaint
  , fold
  , Throw(..)
  , deal
  , petalsFrom
  , shower
  ) where

import Prelude

import Control.Alt ((<|>))
import Control.Parallel (parTraverse_, parallel, sequential)
import Control.Promise (fromAff, toAffE)
import Data.Array as Array
import Data.Array.NonEmpty as NonEmpty
import Data.Foldable (for_, traverse_)
import Data.Int (toNumber)
import Data.Maybe (Maybe(..), fromMaybe, isJust, isNothing, maybe)
import Data.Nullable (toMaybe)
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
import Lainbit.Browser (Thing, call, find, get, make, page, run, set, thing)
import Lainbit.Dom.Element (box, digits, every, first, focusQuietly, isStill, media, nearest, pixels, root, same, style, styled, toggled, unstyle, viewport)
import Lainbit.Dom.Event (target)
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
import Web.HTML.Window (document)

data Throw = Back | Away

kinds :: Array String
kinds = [ "is-repainting", "is-travelling", "is-diving", "is-forward", "is-backward", "is-folding", "is-dealing", "is-back", "is-away" ]

running :: Ref (Maybe Thing)
running = unsafePerformEffect (Ref.new Nothing)

shown :: Ref String
shown = unsafePerformEffect (currentHash >>= Ref.new)

currentHash :: Effect String
currentHash = get "location" page >>= get "hash"

wholePage :: Effect ParentNode
wholePage = HTMLDocument.toParentNode <$> (window >>= document)

flushed :: Effect Unit -> Aff Unit
flushed = liftEffect <<< flushSync

transitions :: Effect Boolean
transitions = do
  current <- get "document" page
  starts :: Maybe Thing <- find "startViewTransition" current
  pure (isJust starts)

passing :: EventListener
passing = unsafePerformEffect (eventListener (passClick <<< thing))

passClick :: Thing -> Effect Unit
passClick event = do
  playing <- Ref.read running
  everything <- root
  clicked <- target event
  x :: Number <- get "clientX" event
  y :: Number <- get "clientY" event
  for_ playing \transition -> when (same everything clicked) do
    run "skipTransition" [] transition
    launchAff_ do
      void (toAffE (get "finished" transition) :: Aff Thing)
      liftEffect do
        below <- toMaybe <$> (get "document" page >>= call "elementFromPoint" [ thing x, thing y ])
        for_ below \element -> do
          when (isJust (HTMLElement.fromElement element)) (focusQuietly element)
          press <- make "MouseEvent" [ thing "click", thing { bubbles: true, cancelable: true, clientX: x, clientY: y } ]
          run "dispatchEvent" [ press ] (thing element)

play :: Array String -> Aff Unit -> Effect Unit -> Effect Unit
play chosen update clean = do
  canPlay <- transitions
  current <- get "document" page
  isHidden <- get "hidden" current
  isCalm <- isStill
  if not canPlay || isHidden || isCalm then do
    Ref.read running >>= traverse_ (run "skipTransition" [])
    clean
    launchAff_ update
  else do
    wear chosen
    transition <- call "startViewTransition" [ thing (fromAff update) ] current
    Ref.write (Just transition) running
    everything <- root
    addEventListener (EventType "click") passing false (Element.toEventTarget everything)
    launchAff_ (void (attempt (toAffE (get "ready" transition) :: Aff Thing)))
    launchAff_ do
      void (attempt (toAffE (get "finished" transition) :: Aff Thing))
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
eventTarget = find "event" page >>= maybe (pure Nothing) target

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
  drawings <- for images \image -> do
    current <- get "currentSrc" (thing image)
    if current == "" then get "src" (thing image) else pure current
  pure (map address (maybe [] (Array.catMaybes <<< NonEmpty.toArray) (match painting painted)) <> drawings)
  where
  address found = slice 5 (length found - 2) found

painting :: Regex
painting = unsafeRegex "url\\(\"([^\"]+)\"\\)" global

decoded :: String -> Aff Unit
decoded source = void $ attempt do
  image <- liftEffect (make "Image" [])
  liftEffect (set "src" source image)
  toAffE (call "decode" [] image) :: Aff Thing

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
  canPlay <- transitions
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

deal :: Throw -> Effect Unit -> Effect Unit
deal throw update = play [ "is-dealing", way ] (flushed update) (pure unit)
  where
  way = case throw of
    Back -> "is-back"
    Away -> "is-away"

luck :: Effect Number
luck = get "Math" page >>= call "random" []

scatter :: { x :: Number, y :: Number } -> Int -> Number -> Effect Unit
scatter from count spread = do
  isCalm <- isStill
  unless isCalm do
    current <- get "document" page
    layer <- call "createElement" [ thing "div" ] current
    set "className" "scattered" layer
    get "body" current >>= run "append" [ layer ]
    flights <- for (Array.range 0 (count - 1)) (fly from count spread layer)
    launchAff_ do
      parTraverse_ (\flight -> void (attempt (toAffE (get "finished" flight) :: Aff Thing))) flights
      liftEffect (run "remove" [] layer)

fly :: { x :: Number, y :: Number } -> Int -> Number -> Thing -> Int -> Effect Thing
fly { x, y } count spread layer index = do
  petal <- get "document" page >>= call "createElement" [ thing "span" ]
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
  run "append" [ thing petal ] layer
  duration <- luck <#> \chance -> 900.0 + chance * 500.0
  call "animate"
    [ thing
        [ thing { transform: "translate(-50%, -50%) scale(0.2)", opacity: 1, easing: "cubic-bezier(0.1, 0.8, 0.3, 1)" }
        , thing { transform: moved across up <> turned (turn * 0.5), opacity: 1, offset: 0.4, easing: "cubic-bezier(0.4, 0, 0.8, 0.6)" }
        , thing { transform: moved (across * 1.35 - 14.0) (up + spread * 1.3) <> turned turn <> " scaleX(0.5)", opacity: 0 }
        ]
    , thing { duration, fill: "both" }
    ]
    (thing petal)

petalsFrom :: Effect Unit
petalsFrom = do
  clicked <- eventTarget
  body <- get "document" page >>= get "body"
  for_ clicked \element -> unless (same element (Just body)) do
    place <- box element
    scatter (middle place) 9 46.0

shower :: Effect Unit
shower = eventTarget >>= traverse_ \clicked -> do
  friend <- wholePage >>= first "main .cover > .art"
  visible <- Array.filterA isVisible (Array.fromFoldable friend)
  place <- box (fromMaybe clicked (Array.head visible))
  scatter (middle place) 34 170.0
