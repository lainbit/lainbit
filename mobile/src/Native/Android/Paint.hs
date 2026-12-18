module Native.Android.Paint
  ( paint
  ) where

import Data.Foldable (for_)
import Data.Maybe (isNothing)
import Native.Android.Constants
import Native.Android.State
import Native.Java
import Native.Jni (Jni, Ref, call, floats, ints, new, nil, upcast)
import Native.View (Color)

paint :: Stage -> Live -> Jni ()
paint stage live
  | Just (done, rest, fraction) <- live.sweep = ring done rest fraction >>= wear
  | Just (from, to) <- live.fade = do
      drawable <- new gradient
      ints [channels from, channels to] >>= call drawable setEvenColors
      wear drawable
  | live.fill == 0 && live.corner == 0 && isNothing live.stroke = do
      call live.view setBackground nil
      call live.view setClipToOutline False
  | otherwise = do
      drawable <- new gradient
      call drawable setColor live.fill
      call drawable setCornerRadius (fromIntegral (pixels stage live.corner))
      for_ live.stroke (outline drawable)
      wear drawable
      call live.view setClipToOutline (live.corner > 0)
  where
    wear drawable = call live.view setBackground (upcast drawable)
    outline drawable edge
      | edge.isDashed =
          call drawable setDashes thickness color (3 * fromIntegral thickness) (2 * fromIntegral thickness)
      | otherwise = call drawable setStroke thickness color
      where
        thickness = pixels stage edge.thickness
        color = channels edge.color

ring :: Color -> Color -> Double -> Jni (Ref GradientDrawable)
ring done rest fraction = do
  drawable <- new gradient
  call drawable setShape oval
  call drawable setGradientType sweepGradient
  colors <- ints (map (channels . snd) stops)
  offsets <- floats (map fst stops)
  call drawable setColors colors offsets
  pure drawable
  where
    noon = 0.75
    finish = noon + realToFrac fraction
    stops
      | fraction >= 1 = [(0, done), (1, done)]
      | fraction <= 0 = [(0, rest), (1, rest)]
      | finish <= 1 =
          [ (0, rest)
          , (noon, rest)
          , (noon, done)
          , (finish, done)
          , (finish, rest)
          , (1, rest)
          ]
      | otherwise =
          [(0, done), (finish - 1, done), (finish - 1, rest), (noon, rest), (noon, done), (1, done)]
