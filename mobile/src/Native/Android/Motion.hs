module Native.Android.Motion
  ( animate
  , cancelMotions
  ) where

import Control.Monad (void)
import Data.Foldable (for_)
import Data.Text (Text)
import Native.Android.Constants
import Native.Android.State
import Native.Java
import Native.Jni (Jni, Ref, call, floats, forget, global, new, static, upcast)
import Native.View (Axis (..), Curve (..), Cycle (..), Tween (..))
import Prelude hiding (cycle)

animate :: Stage -> [Tween] -> Live -> Jni ()
animate stage tweens live = do
  cancelMotions live
  motions <- traverse (begin stage live) tweens
  void (update stage live (\l -> l {motions}))

begin :: Stage -> Live -> Tween -> Jni (Ref Animator)
begin stage live tween = do
  points <- floats (map (realToFrac . measured) tween.values)
  animator <- static animating (upcast live.view) (propertyOf tween.axis) points
  void (call animator setDuration (millis tween.seconds))
  curve <- new pathInterpolator (realToFrac x1) (realToFrac y1) (realToFrac x2) (realToFrac y2)
  call animator setInterpolator (upcast curve)
  call animator setRepeatCount (if tween.cycle == Once then playOnce else playForever)
  call animator setRepeatMode (if tween.cycle == Returning then reversing else restarting)
  call animator setCurrentPlayTime (millis tween.elapsed)
  call animator startAnimator
  global (upcast animator)
  where
    Curve x1 y1 x2 y2 = tween.curve
    millis seconds = round (seconds * 1000)
    measured
      | tween.axis `elem` [Across, Down] = (* stage.scale)
      | otherwise = id

propertyOf :: Axis -> Text
propertyOf = \case
  Across -> "translationX"
  Down -> "translationY"
  Opacity -> "alpha"
  Turn -> "rotation"
  Squeeze -> "scaleX"
  Flatten -> "scaleY"

cancelMotions :: Live -> Jni ()
cancelMotions live = for_ live.motions $ \animator -> do
  call animator cancelAnimator
  forget animator
