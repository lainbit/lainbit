module Lainbit.Dom.Event
  ( Event
  , Press
  , Point
  , handling
  , preventing
  , stopping
  , containing
  , fromSynthetic
  , pastedFiles
  , fromNative
  , onWindow
  , onWindowFirst
  , onTarget
  , onTargetFirst
  , pressOf
  , isComposing
  , isRepeated
  , isHandled
  , isShifted
  , isDirect
  , button
  , buttons
  , kind
  , prevent
  , stop
  , target
  , current
  , related
  , hits
  , point
  , pasted
  , putCopied
  , clickAt
  , stopInReact
  , hasMoved
  , isPrimary
  , capturePointer
  , timeOf
  ) where

import Prelude

import Control.Alt ((<|>))
import Data.Foldable (for_)
import Data.DateTime.Instant (unInstant)
import Data.Int (toNumber)
import Data.Newtype (unwrap)
import Data.Maybe (Maybe(..), isJust, maybe)
import Data.MediaType.Common (textPlain)
import Data.String (Pattern(..), Replacement(..), replaceAll)
import Effect (Effect)
import Effect.Uncurried (mkEffectFn1)
import Lainbit.Dom.Element (nearest)
import React.Basic.DOM.Events (nativeEvent)
import React.Basic.Events (EventHandler, SyntheticEvent)
import Unsafe.Coerce (unsafeCoerce)
import Unsafe.Reference (unsafeRefEq)
import Web.Clipboard.ClipboardEvent as Clipboard
import Web.DOM (Element)
import Web.DOM.Element as Element
import Web.Event.Event (EventType(..))
import Web.Event.Event as Native
import Web.Event.EventTarget (EventTarget, addEventListener, eventListener, removeEventListener)
import Web.HTML (window)
import Web.File.File (File)
import Web.File.FileList as FileList
import Web.HTML.Event.DataTransfer as Transfer
import Web.HTML.HTMLElement as HTMLElement
import Web.HTML.Window as Window
import Web.UIEvent.FocusEvent as Focus
import Web.UIEvent.KeyboardEvent as Keyboard
import Web.PointerEvent.Element (setPointerCapture)
import Web.PointerEvent.PointerEvent as Pointer
import Web.UIEvent.MouseEvent as Mouse

newtype Event = Event { event :: Native.Event, native :: Native.Event }

type Press = { key :: String, code :: String, shift :: Boolean, alt :: Boolean, command :: Boolean }

type Point = { x :: Number, y :: Number }

handling :: (Event -> Effect Unit) -> EventHandler
handling effect = mkEffectFn1 (effect <<< fromSynthetic)

preventing :: Effect Unit -> EventHandler
preventing effect = handling \event -> prevent event *> effect

stopping :: Effect Unit -> EventHandler
stopping effect = handling \event -> stop event *> effect

containing :: Effect Unit -> EventHandler
containing effect = handling \event -> prevent event *> stop event *> effect

fromSynthetic :: SyntheticEvent -> Event
fromSynthetic synthetic = Event { event: unsafeCoerce synthetic, native: nativeOf synthetic }
  where
  nativeOf :: SyntheticEvent -> Native.Event
  nativeOf = unsafeCoerce nativeEvent

fromNative :: Native.Event -> Event
fromNative event = Event { event, native: event }

onTarget :: String -> EventTarget -> (Event -> Effect Unit) -> Effect (Effect Unit)
onTarget = listen false

onTargetFirst :: String -> EventTarget -> (Event -> Effect Unit) -> Effect (Effect Unit)
onTargetFirst = listen true

onWindow :: String -> (Event -> Effect Unit) -> Effect (Effect Unit)
onWindow name effect = window >>= \view -> listen false name (Window.toEventTarget view) effect

onWindowFirst :: String -> (Event -> Effect Unit) -> Effect (Effect Unit)
onWindowFirst name effect = window >>= \view -> listen true name (Window.toEventTarget view) effect

listen :: Boolean -> String -> EventTarget -> (Event -> Effect Unit) -> Effect (Effect Unit)
listen early name on effect = do
  listener <- eventListener (effect <<< fromNative)
  addEventListener (EventType name) listener early on
  pure (removeEventListener (EventType name) listener early on)

keyboard :: Event -> Maybe Keyboard.KeyboardEvent
keyboard (Event { native }) = Keyboard.fromEvent native

mouse :: Event -> Maybe Mouse.MouseEvent
mouse (Event { native }) = Mouse.fromEvent native

pressOf :: Event -> Effect Press
pressOf event = pure case keyboard event, mouse event of
  Just press, _ ->
    { key: Keyboard.key press
    , code: Keyboard.code press
    , shift: Keyboard.shiftKey press
    , alt: Keyboard.altKey press
    , command: Keyboard.ctrlKey press || Keyboard.metaKey press
    }
  _, Just click ->
    { key: ""
    , code: ""
    , shift: Mouse.shiftKey click
    , alt: Mouse.altKey click
    , command: Mouse.ctrlKey click || Mouse.metaKey click
    }
  _, _ -> { key: "", code: "", shift: false, alt: false, command: false }

isComposing :: Event -> Effect Boolean
isComposing event = pure (maybe false Keyboard.isComposing (keyboard event))

isRepeated :: Event -> Effect Boolean
isRepeated event = pure (maybe false Keyboard.repeat (keyboard event))

isHandled :: Event -> Effect Boolean
isHandled (Event { event }) = Native.defaultPrevented event

isShifted :: Event -> Effect Boolean
isShifted event = pure case keyboard event, mouse event of
  Just press, _ -> Keyboard.shiftKey press
  _, Just click -> Mouse.shiftKey click
  _, _ -> false

isDirect :: Event -> Effect Boolean
isDirect (Event { event }) = pure (maybe false (\at -> maybe false (unsafeRefEq at) (Native.currentTarget event)) (Native.target event))

button :: Event -> Effect Int
button event = pure (maybe 0 Mouse.button (mouse event))

buttons :: Event -> Effect Int
buttons event = pure (maybe 0 Mouse.buttons (mouse event))

kind :: Event -> Effect String
kind (Event { event }) = pure (unwrapType (Native.type_ event))
  where
  unwrapType (EventType name) = name

prevent :: Event -> Effect Unit
prevent (Event { event }) = Native.preventDefault event

stop :: Event -> Effect Unit
stop (Event { event }) = Native.stopPropagation event

target :: Event -> Effect (Maybe Element)
target (Event { event }) = pure (Native.target event >>= Element.fromEventTarget)

current :: Event -> Effect (Maybe Element)
current (Event { event }) = pure (Native.currentTarget event >>= Element.fromEventTarget)

related :: Event -> Effect (Maybe Element)
related event@(Event { native }) = pure (fromFocus <|> fromMouse)
  where
  fromFocus = Focus.fromEvent native >>= Focus.relatedTarget >>= Element.fromEventTarget
  fromMouse = mouse event >>= Mouse.relatedTarget >>= Element.fromEventTarget

hits :: String -> Event -> Effect Boolean
hits selector event = target event >>= maybe (pure false) (map isJust <<< nearest selector)

point :: Event -> Effect Point
point event = pure case mouse event of
  Just click -> { x: toNumber (Mouse.clientX click), y: toNumber (Mouse.clientY click) }
  Nothing -> { x: 0.0, y: 0.0 }

transfer :: Event -> Maybe Transfer.DataTransfer
transfer (Event { native }) = Clipboard.fromEvent native >>= Clipboard.clipboardData

pasted :: Event -> Effect String
pasted event = case transfer event of
  Nothing -> pure ""
  Just data_ -> replaceAll (Pattern "\r") (Replacement "") <$> Transfer.getData textPlain data_

putCopied :: String -> Event -> Effect Unit
putCopied text event = case transfer event of
  Nothing -> pure unit
  Just data_ -> Transfer.setData textPlain text data_

clickAt :: Element -> Effect Unit
clickAt element = for_ (HTMLElement.fromElement element) HTMLElement.click

pointer :: Event -> Maybe Pointer.PointerEvent
pointer (Event { native }) = Pointer.fromEvent native

isPrimary :: Event -> Effect Boolean
isPrimary event = pure (maybe false Pointer.isPrimary (pointer event))

capturePointer :: Event -> Element -> Effect Unit
capturePointer event element = for_ (pointer event) \pressed -> setPointerCapture (Pointer.pointerId pressed) element

timeOf :: Event -> Effect Number
timeOf (Event { native }) = pure (unwrap (unInstant (Native.timeStamp native)))

foreign import stopReact :: Native.Event -> Effect Unit

foreign import movement :: Native.Event -> Effect { x :: Number, y :: Number }

stopInReact :: Event -> Effect Unit
stopInReact (Event { event }) = stopReact event

hasMoved :: Event -> Effect Boolean
hasMoved (Event { native }) = movement native <#> \{ x, y } -> x /= 0.0 || y /= 0.0

pastedFiles :: Event -> Array File
pastedFiles event = maybe [] FileList.items (transfer event >>= Transfer.files)
