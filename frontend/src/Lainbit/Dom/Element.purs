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
  , body
  , head
  , create
  , appendTo
  , remove
  , setText
  , elementAt
  , isHidden
  , datum
  , setDatum
  , scrollTo
  , unfocus
  , isConnected
  , heightOf
  , widthOf
  , offsetTop
  , scrollNear
  ) where

import Prelude

import Data.Array as Array
import Data.Foldable (for_)
import Data.Int (toNumber)
import Data.Int as Int
import Data.Maybe (Maybe, fromMaybe, maybe)
import Data.Nullable (Nullable, toMaybe)
import Data.Number (fromString, nan)
import Effect (Effect)
import Effect.Exception (throw)
import Unsafe.Reference (unsafeRefEq)
import Web.CSSOM.CSSStyleDeclaration as Declaration
import Web.CSSOM.ElementCSSInlineStyle as Inline
import Web.DOM (Element)
import Web.DOM.ChildNode as ChildNode
import Web.DOM.DOMTokenList as Tokens
import Web.DOM.Document as Document
import Web.DOM.Element as Element
import Web.DOM.Node as Node
import Web.DOM.NodeList as NodeList
import Web.DOM.NonElementParentNode (getElementById)
import Web.DOM.ParentNode (ParentNode, QuerySelector(..), querySelector, querySelectorAll)
import Web.HTML (HTMLDocument, window)
import Web.HTML.HTMLDocument as HTMLDocument
import Web.HTML.HTMLDocument.VisibilityState (VisibilityState(..))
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
root = currentDocument >>= HTMLDocument.toDocument >>> Document.documentElement >>= maybe (throw "Document has no root") pure

box :: Element -> Effect Element.DOMRect
box = Element.getBoundingClientRect

viewport :: Effect { width :: Number, height :: Number }
viewport = do
  view <- window
  { width: _, height: _ } <$> (toNumber <$> Window.innerWidth view) <*> (toNumber <$> Window.innerHeight view)

lineHeight :: Element -> Effect Number
lineHeight element = fromMaybe nan <<< fromString <$> styled "line-height" element

focus :: Element -> Effect Unit
focus element = for_ (HTMLElement.fromElement element) HTMLElement.focus

foreign import focusQuietly :: Element -> Effect Unit

click :: Element -> Effect Unit
click element = for_ (HTMLElement.fromElement element) HTMLElement.click

style :: String -> String -> Element -> Effect Unit
style name value element = for_ (HTMLElement.fromElement element) \found ->
  Inline.style (Inline.fromHTMLElement found) >>= Declaration.setProperty name value

unstyle :: String -> Element -> Effect Unit
unstyle name element = for_ (HTMLElement.fromElement element) \found ->
  Inline.style (Inline.fromHTMLElement found) >>= Declaration.removeProperty name

styled :: String -> Element -> Effect String
styled = computedStyle

foreign import computedStyle :: String -> Element -> Effect String

digits :: Number -> String
digits number = maybe (show number) show (Int.fromNumber number)

pixels :: Number -> String
pixels number = digits number <> "px"

toggled :: String -> Boolean -> Element -> Effect Unit
toggled name isOn element = do
  names <- Element.classList element
  void (Tokens.toggleForce names name isOn)

foreign import media :: String -> Effect Boolean

isStill :: Effect Boolean
isStill = media "(prefers-reduced-motion: reduce)"

currentDocument :: Effect HTMLDocument
currentDocument = window >>= Window.document

body :: Effect (Maybe Element)
body = map HTMLElement.toElement <$> (currentDocument >>= HTMLDocument.body)

head :: Effect (Maybe Element)
head = map HTMLElement.toElement <$> (currentDocument >>= HTMLDocument.head)

create :: String -> Effect Element
create tag = currentDocument >>= HTMLDocument.toDocument >>> Document.createElement tag

appendTo :: Element -> Element -> Effect Unit
appendTo parent child = void (Node.appendChild (Element.toNode child) (Element.toNode parent))

remove :: Element -> Effect Unit
remove = ChildNode.remove <<< Element.toChildNode

setText :: String -> Element -> Effect Unit
setText text = Node.setTextContent text <<< Element.toNode

elementAt :: { x :: Number, y :: Number } -> Effect (Maybe Element)
elementAt { x, y } = toMaybe <$> elementAtImpl x y

foreign import elementAtImpl :: Number -> Number -> Effect (Nullable Element)

isHidden :: Effect Boolean
isHidden = eq Hidden <$> (currentDocument >>= HTMLDocument.visibilityState)

datum :: String -> Element -> Effect (Maybe String)
datum name element = toMaybe <$> datumImpl name element

foreign import datumImpl :: String -> Element -> Effect (Nullable String)

foreign import setDatum :: String -> String -> Element -> Effect Unit

foreign import scrollIntoView :: forall options. { | options } -> Element -> Effect Unit

scrollTo :: String -> Element -> Effect Unit
scrollTo block = scrollIntoView { block }

unfocus :: Element -> Effect Unit
unfocus element = for_ (HTMLElement.fromElement element) HTMLElement.blur

isConnected :: Element -> Effect Boolean
isConnected element = root >>= \top -> contains top element

heightOf :: Element -> Effect Number
heightOf element = maybe (pure 0.0) HTMLElement.offsetHeight (HTMLElement.fromElement element)

widthOf :: Element -> Effect Number
widthOf element = maybe (pure 0.0) HTMLElement.offsetWidth (HTMLElement.fromElement element)

offsetTop :: Element -> Effect Number
offsetTop element = maybe (pure 0.0) HTMLElement.offsetTop (HTMLElement.fromElement element)

scrollNear :: Element -> Effect Unit
scrollNear = scrollIntoView { block: "nearest", inline: "nearest" }
