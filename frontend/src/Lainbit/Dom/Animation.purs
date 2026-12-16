module Lainbit.Dom.Animation (Animation, Frame, Timing, frame, animate, finished, onFinish, cancel, cancelAll) where

import Prelude

import Control.Promise (toAffE)
import Data.Foldable (for_)
import Data.Maybe (Maybe(..))
import Data.Nullable (toNullable)
import Effect (Effect)
import Effect.Aff (Aff)
import Lainbit.Browser (Thing, call, get, hear, run, thing)
import Web.DOM (Element)

newtype Animation = Animation Thing

type Frame = { transform :: String, opacity :: Number, easing :: String, offset :: Maybe Number }

type Timing = { duration :: Number, easing :: String, fill :: String }

frame :: String -> Number -> Frame
frame transform opacity = { transform, opacity, easing: "linear", offset: Nothing }

animate :: Array Frame -> Timing -> Element -> Effect Animation
animate frames timing element = Animation <$> call "animate" [ thing (map plain frames), thing timing ] (thing element)
  where
  plain { transform, opacity, easing, offset } = { transform, opacity, easing, offset: toNullable offset }

finished :: Animation -> Aff Unit
finished (Animation animation) = void (toAffE (get "finished" animation) :: Aff Thing)

onFinish :: Animation -> Effect Unit -> Effect Unit
onFinish (Animation animation) effect = void (hear "finish" false animation (const effect))

cancel :: Animation -> Effect Unit
cancel (Animation animation) = run "cancel" [] animation

cancelAll :: Element -> Effect Unit
cancelAll element = do
  running :: Array Thing <- call "getAnimations" [] (thing element)
  for_ running (run "cancel" [])
