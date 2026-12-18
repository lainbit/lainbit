module Lainbit.View.Together.Grip (mkGrip) where

import Prelude

import Data.Array as Array
import Data.Foldable (for_, sequence_, traverse_)
import Data.Int (round)
import Data.Maybe (Maybe(..), maybe)
import Data.Traversable (sequence)
import Effect (Effect)
import Effect.Ref as Ref
import Foreign.Object as Object
import Lainbit.Dom.Element (box, byId, nearest, pixels, style, toggled, unstyle)
import Lainbit.Dom.Event (capturePointer, isPrimary, onTarget, point, pressOf, prevent)
import Lainbit.Storage (Key)
import Lainbit.Storage as Storage
import Lainbit.Words.Together (words)
import React.Basic.DOM as R
import React.Basic.Hooks (Component, component, useEffectOnce)
import React.Basic.Hooks as React
import Web.DOM (Element)
import Web.DOM.Element as Element

mkGrip :: Component {}
mkGrip = component "TogetherGrip" \_ -> React.do
  useEffectOnce (byId gripId >>= maybe (pure (pure unit)) attach)

  pure $ R.div
    { id: gripId
    , className: "together-grip"
    , role: "separator"
    , tabIndex: 0
    , title: words.resizeTalk
    , _aria: Object.fromHomogeneous { label: words.resizeTalk, orientation: "vertical", valuemin: show (round narrowest), valuemax: show (round widest) }
    }

attach :: Element -> Effect (Effect Unit)
attach grip = do
  dock <- nearest ".together-dock" grip
  page <- nearest ".together" grip
  case dock, page of
    Just talk, Just whole -> connect grip talk whole
    _, _ -> pure (pure unit)

connect :: Element -> Element -> Element -> Effect (Effect Unit)
connect grip talk whole = do
  pulling <- Ref.new Nothing
  let
    current = _.width <$> box talk

    tell width = Element.setAttribute "aria-valuenow" (show (round width)) grip

    resize width = do
      room <- _.width <$> box whole
      let fitting = clamp narrowest (min widest (room / 2.0)) width
      style "--talk" (pixels fitting) whole
      tell fitting

    save = current >>= round >>> Storage.write widthKey

    reset = do
      unstyle "--talk" whole
      Storage.remove widthKey
      current >>= tell

    start event = whenM (isPrimary event) do
      prevent event
      { x } <- point event
      width <- current
      Ref.write (Just (x + width)) pulling
      capturePointer event grip
      toggled "is-pulled" true grip

    move event = Ref.read pulling >>= traverse_ \edge -> do
      { x } <- point event
      resize (edge - x)

    end _ = Ref.read pulling >>= traverse_ \_ -> do
      Ref.write Nothing pulling
      toggled "is-pulled" false grip
      save

    onKey event = do
      { key } <- pressOf event
      for_ (Array.find (\step -> step.key == key) steps) \{ by } -> do
        prevent event
        width <- current
        resize (width + by)
        save

  Storage.read widthKey >>= traverse_ \(width :: Int) -> style "--talk" (show width <> "px") whole
  current >>= tell
  stops <- sequence
    [ onTarget "pointerdown" (Element.toEventTarget grip) start
    , onTarget "pointermove" (Element.toEventTarget grip) move
    , onTarget "pointerup" (Element.toEventTarget grip) end
    , onTarget "pointercancel" (Element.toEventTarget grip) end
    , onTarget "mousedown" (Element.toEventTarget grip) prevent
    , onTarget "dblclick" (Element.toEventTarget grip) (const reset)
    , onTarget "keydown" (Element.toEventTarget grip) onKey
    ]
  pure (sequence_ stops)

steps :: Array { key :: String, by :: Number }
steps = [ { key: "ArrowLeft", by: 24.0 }, { key: "ArrowRight", by: -24.0 } ]

narrowest :: Number
narrowest = 280.0

widest :: Number
widest = 680.0

widthKey :: Key Int
widthKey = Storage.key "lainbit.together.talk"

gripId :: String
gripId = "together-grip"
