module Lainbit.Dom.Element
  ( byId
  , withId
  , first
  , every
  , nearest
  , active
  , same
  , contains
  , root
  , box
  , viewport
  , lineHeight
  , focus
  , focusQuietly
  , click
  , style
  , unstyle
  , styled
  , digits
  , pixels
  , toggled
  , media
  , isStill
  ) where

import Prelude

import Data.Array as Array
import Data.Foldable (for_)
import Data.Int (toNumber)
import Data.Int as Int
import Data.Maybe (Maybe, fromMaybe, maybe)
import Data.Number (fromString, nan)
import Effect (Effect)
import Lainbit.Browser (Thing, call, get, page, run, thing)
import Unsafe.Reference (unsafeRefEq)
import Web.DOM (Element)
import Web.DOM.DOMTokenList as Tokens
import Web.DOM.Element as Element
import Web.DOM.Node as Node
import Web.DOM.NodeList as NodeList
import Web.DOM.NonElementParentNode (getElementById)
import Web.DOM.ParentNode (ParentNode, QuerySelector(..), querySelector, querySelectorAll)
import Web.HTML (window)
import Web.HTML.HTMLDocument as HTMLDocument
import Web.HTML.HTMLElement as HTMLElement
import Web.HTML.Window as Window

byId :: String -> Effect (Maybe Element)
byId id = window >>= Window.document >>= HTMLDocument.toNonElementParentNode >>> getElementById id

withId :: String -> (Element -> Effect Unit) -> Effect Unit
withId id effect = byId id >>= \found -> for_ found effect

first :: String -> ParentNode -> Effect (Maybe Element)
first selector = querySelector (QuerySelector selector)

every :: String -> ParentNode -> Effect (Array Element)
every selector parent = Array.mapMaybe Element.fromNode <$> (querySelectorAll (QuerySelector selector) parent >>= NodeList.toArray)

nearest :: String -> Element -> Effect (Maybe Element)
nearest selector = Element.closest (QuerySelector selector)

active :: Effect (Maybe Element)
active = map HTMLElement.toElement <$> (window >>= Window.document >>= HTMLDocument.activeElement)

same :: Element -> Maybe Element -> Boolean
same element = maybe false (unsafeRefEq element)

contains :: Element -> Element -> Effect Boolean
contains parent child = Node.contains (Element.toNode parent) (Element.toNode child)

root :: Effect Element
root = get "document" page >>= get "documentElement"

box :: Element -> Effect Element.DOMRect
box = Element.getBoundingClientRect

viewport :: Effect { width :: Number, height :: Number }
viewport = do
  view <- window
  { width: _, height: _ } <$> (toNumber <$> Window.innerWidth view) <*> (toNumber <$> Window.innerHeight view)

lineHeight :: Element -> Effect Number
lineHeight element = fromMaybe nan <<< fromString <$> styled "line-height" element

focus :: Element -> Effect Unit
focus = run "focus" [] <<< thing

focusQuietly :: Element -> Effect Unit
focusQuietly = run "focus" [ thing { preventScroll: true } ] <<< thing

click :: Element -> Effect Unit
click = run "click" [] <<< thing

style :: String -> String -> Element -> Effect Unit
style name value element = sheetOf element >>= run "setProperty" [ thing name, thing value ]

unstyle :: String -> Element -> Effect Unit
unstyle name = style name ""

sheetOf :: Element -> Effect Thing
sheetOf = get "style" <<< thing

styled :: String -> Element -> Effect String
styled name element = call "getComputedStyle" [ thing element ] page >>= call "getPropertyValue" [ thing name ]

digits :: Number -> String
digits number = maybe (show number) show (Int.fromNumber number)

pixels :: Number -> String
pixels number = digits number <> "px"

toggled :: String -> Boolean -> Element -> Effect Unit
toggled name isOn element = do
  names <- Element.classList element
  void (Tokens.toggleForce names name isOn)

media :: String -> Effect Boolean
media query = call "matchMedia" [ thing query ] page >>= get "matches"

isStill :: Effect Boolean
isStill = media "(prefers-reduced-motion: reduce)"
