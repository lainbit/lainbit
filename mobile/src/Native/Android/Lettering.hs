{-# LANGUAGE ExplicitNamespaces #-}

module Native.Android.Lettering
  ( styled
  , changeFlags
  , typefaceOf
  ) where

import Control.Monad (void, when)
import Control.Monad.IO.Class (MonadIO (..))
import Data.Foldable (for_)
import Data.IORef (modifyIORef', readIORef)
import Data.Int (Int32)
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Text qualified as T
import Native.Android.Constants
import Native.Android.State
import Native.Java
import Native.Jni (Chars (..), Jni, Object, Ref, call, global, new, upcast, type (<:))
import Native.View (Run (..))

styled :: Stage -> [Run] -> Live -> Jni ()
styled stage runs live = do
  joined <- new spannable
  for_ runs $ \run -> do
    from <- call joined spannedLength
    void (call joined append (Chars run.content))
    to <- call joined spannedLength
    let spread :: c <: Object => Ref c -> Jni ()
        spread made = call joined setSpan (upcast made) from to exclusive
    for_ run.color $ \color -> new foregroundSpan (channels color) >>= spread
    for_ run.ground $ \color -> new backgroundSpan (channels color) >>= spread
    for_ run.typeface $ \(family, weight) ->
      typefaceOf stage family weight >>= new typefaceSpan >>= spread
    when (run.scale /= 1) $ new sizeSpan (realToFrac run.scale) >>= spread
    when run.slanted $ new styleSpan italicStyle >>= spread
    when run.crossed $ new strikeSpan >>= spread
  call (label live) setStyledText (upcast joined)

changeFlags :: (Int32 -> Int32) -> Live -> Jni ()
changeFlags change live = call (label live) getPaintFlags >>= call (label live) setPaintFlags . change

typefaceOf :: Stage -> Text -> Double -> Jni (Ref Typeface)
typefaceOf stage family weight = do
  known <- liftIO (readIORef stage.faces)
  maybe load pure (Map.lookup (family, rounded) known)
  where
    rounded = round weight :: Int
    load = do
      assets <- call stage.activity getAssets
      builder <- new typefaceBuilder assets ("fonts/" <> family <> ".ttf")
      void (call builder setFontVariationSettings ("'wght' " <> T.pack (show rounded)))
      typeface <- call builder build >>= global
      liftIO (modifyIORef' stage.faces (Map.insert (family, rounded) typeface))
      pure typeface
