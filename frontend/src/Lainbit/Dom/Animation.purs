module Lainbit.Dom.Animation (Animation, Frame, Timing, frame, animate, finished, onFinish, cancel, cancelAll) where

import Prelude

import Control.Promise (Promise, toAffE)
import Data.Maybe (Maybe(..))
import Data.Nullable (Nullable, toNullable)
import Effect (Effect)
import Effect.Aff (Aff)
import Web.DOM (Element)

foreign import data Animation :: Type

type Frame = { transform :: String, opacity :: Number, easing :: String, offset :: Maybe Number }

type Timing = { duration :: Number, easing :: String, fill :: String }

frame :: String -> Number -> Frame
frame transform opacity = { transform, opacity, easing: "linear", offset: Nothing }

foreign import animateImpl :: Array { transform :: String, opacity :: Number, easing :: String, offset :: Nullable Number } -> Timing -> Element -> Effect Animation

foreign import finishedImpl :: Animation -> Effect (Promise Unit)

foreign import onFinish :: Animation -> Effect Unit -> Effect Unit

foreign import cancel :: Animation -> Effect Unit

foreign import cancelAll :: Element -> Effect Unit

animate :: Array Frame -> Timing -> Element -> Effect Animation
animate frames = animateImpl (map plain frames)
  where
  plain { transform, opacity, easing, offset } = { transform, opacity, easing, offset: toNullable offset }

finished :: Animation -> Aff Unit
finished = toAffE <<< finishedImpl
