module Native.Android.Layout
  ( place
  , layout
  , inset
  ) where

import Control.Monad (void, when)
import Data.Bits ((.|.))
import Data.Int (Int32)
import Native.Android.Constants
import Native.Android.State
import Native.Java
import Native.Jni (Jni, Ref, call, new, nil, set, upcast)
import Native.View (Extent (..), Spot (..), Widget (..))

place :: Stage -> Live -> Jni ()
place stage live = when live.attached $ layout stage live >>= call live.view setLayoutParams

layout :: Stage -> Live -> Jni (Ref LayoutParams)
layout stage live = do
  params <- case live.within of
    Just Row -> weighted (shared live.wide (sized live.wide wrapContent)) (sized live.high wrapContent)
    Just Column -> weighted (sized live.wide matchParent) (shared live.high (sized live.high wrapContent))
    Just Stack -> framing (sized live.wide wrapContent) (sized live.high wrapContent) (gravity True True)
    Just Scroll -> framing matchParent (sized live.high wrapContent) noGravity
    Just Slide -> framing (sized live.wide wrapContent) (sized live.high wrapContent) noGravity
    Just parent
      | parent `elem` [Flow, Supple] ->
          flexible (sized live.wide wrapContent) (sized live.high wrapContent)
    _ -> new marginParams (sized live.wide matchParent) (sized live.high wrapContent)
  call
    params
    setMargins
    (px live.margin.left + leadIn Row + leadIn Supple)
    (px live.margin.above + leadIn Column + live.trim)
    (px live.margin.right + leadIn Flow)
    (px live.margin.below + leadIn Flow + live.trim)
  pure (upcast params)
  where
    px = pixels stage
    leadIn parent = if live.within == Just parent then px live.lead else 0

    sized :: Maybe Extent -> Int32 -> Int32
    sized extent fallback = case extent of
      Just Hugging -> wrapContent
      Just Filling -> matchParent
      Just (Exactly points) | points > 0 -> px points
      _ -> fallback

    shared :: Maybe Extent -> Int32 -> Int32
    shared extent alone
      | live.grow > 0 && extent /= Just Hugging = 0
      | otherwise = alone

    gravity :: Bool -> Bool -> Int32
    gravity across down = case live.spot of
      Nothing -> noGravity
      Just (sideways, upright) ->
        (if across then horizontalGravity sideways else 0)
          .|. (if down then verticalGravity upright else 0)

    weighted :: Int32 -> Int32 -> Jni (Ref MarginParams)
    weighted w h = do
      params <- new linearParams w h (realToFrac live.grow)
      set params linearParamsGravity (gravity (live.within == Just Column) (live.within == Just Row))
      pure (upcast params)

    framing :: Int32 -> Int32 -> Int32 -> Jni (Ref MarginParams)
    framing w h anchored = upcast <$> new frameParams w h anchored

    flexible :: Int32 -> Int32 -> Jni (Ref MarginParams)
    flexible w h = do
      params <- new flexParams w h
      when (live.grow > 0) $ call params setFlexGrow (realToFrac live.grow)
      when (live.within == Just Supple && not live.shrinks) $ call params setFlexShrink 0
      pure (upcast params)

horizontalGravity, verticalGravity :: Spot -> Int32
horizontalGravity = \case
  Start -> gravityLeading
  Middle -> centerHorizontal
  End -> gravityTrailing
verticalGravity = \case
  Start -> gravityTop
  Middle -> centerVertical
  End -> gravityBottom

inset :: Stage -> Live -> Jni ()
inset stage live = do
  half <- halfLeading
  let room = max 0 half
      trim = min 0 half
      Edges {above, right, below, left} = live.padding
  call live.view setPadding (px left) (px above + room) (px right) (px below + room)
  when (live.trim /= trim) . void $
    update stage live (\l -> l {trim}) >>= place stage
  where
    px = pixels stage
    halfLeading
      | live.leading > 0 && isText live = do
          call (label live) setLineHeight (px live.leading)
          brush <- call (label live) getPaint
          natural <- call brush getFontMetricsInt nil
          pure ((px live.leading - natural) `div` 2)
      | otherwise = pure 0
