module Native.Android.Picture
  ( display
  , hide
  , bounded
  , fitting
  , frameImage
  , resized
  , readAsset
  , forgotten
  , errand
  , drain
  ) where

import Control.Concurrent.Chan (readChan, writeChan)
import Control.Monad (forever, unless, void, when)
import Control.Monad.IO.Class (MonadIO (..))
import Data.ByteString (ByteString)
import Data.Foldable (for_)
import Data.IORef (atomicModifyIORef', modifyIORef', readIORef)
import Data.Int (Int32)
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import Native.Android.State
import Native.Diff (NodeId)
import Native.Java
import Native.Jni
  ( Constant
  , Jni
  , Machine
  , Ref
  , attached
  , bytes
  , call
  , constant
  , forget
  , framed
  , global
  , isNil
  , new
  , nil
  , runJni
  , static
  , upcast
  )
import Native.View (Framing (..), Keeping (..))

display :: Stage -> Keeping -> Text -> Live -> Jni ()
display stage keeping source live
  | keeping == Passing = do
      void (update stage live (\l -> l {wanted = Nothing, bitmap = nil}))
      openedAsset stage source >>= decoded >>= call (imageView live) setImageBitmap
  | isDistant source = do
      waiting <- update stage live (\l -> l {wanted = Just source})
      known <- liftIO (readIORef stage.pictures)
      case Map.lookup source known of
        Just bitmap -> wear stage waiting bitmap
        Nothing -> do
          call (imageView live) setImageDrawable nil
          request stage source
  | otherwise = do
      settled <- update stage live (\l -> l {wanted = Nothing})
      asset stage source >>= wear stage settled

isDistant :: Text -> Bool
isDistant source = any (`T.isPrefixOf` source) ["http", "file:"]

wear :: Stage -> Live -> Ref Bitmap -> Jni ()
wear stage live bitmap = do
  call (imageView live) setImageBitmap bitmap
  update stage live (\l -> l {bitmap}) >>= frameImage stage

hide :: Stage -> Live -> Jni ()
hide stage live = do
  void (update stage live (\l -> l {wanted = Nothing}))
  call (imageView live) setImageDrawable nil

bounded :: Ref View -> Jni ()
bounded view = do
  constant boundsOutline >>= call view setOutlineProvider
  call view setClipToOutline True

fitting :: Ref ImageView -> Constant ScaleType ScaleType -> Jni ()
fitting view mode = constant mode >>= call view setScaleType

frameImage :: Stage -> Live -> Jni ()
frameImage stage live = for_ live.crop $ \framing ->
  unless (isNil live.bitmap || width <= 0) $ do
    drawn <- call (imageView live) getDrawable
    imageWidth <- fromIntegral <$> call drawn getIntrinsicWidth
    imageHeight <- fromIntegral <$> call drawn getIntrinsicHeight
    let (factor, across, down) = case framing of
          Grounded least overhang ->
            let reach = width + px overhang
                scale = maximum [px least / imageHeight, height / imageHeight, reach / imageWidth]
             in (scale, reach - imageWidth * scale, height - imageHeight * scale)
          Covering sideways upright ->
            let scale = max (width / imageWidth) (height / imageHeight)
             in (scale, (width - imageWidth * scale) * sideways, (height - imageHeight * scale) * upright)
    transform <- new matrix
    call transform setScale (realToFrac factor) (realToFrac factor)
    void (call transform postTranslate (realToFrac across) (realToFrac down))
    call (imageView live) setImageMatrix transform
  where
    width, height :: Double
    width = fromIntegral (fst live.extent)
    height = fromIntegral (snd live.extent)
    px = fromIntegral . pixels stage

resized :: Stage -> NodeId -> (Int32, Int32) -> Jni ()
resized stage node extent = withLive stage node $ \live ->
  unless (live.extent == extent) $
    update stage live (\l -> l {extent}) >>= frameImage stage

asset :: Stage -> Text -> Jni (Ref Bitmap)
asset stage path = do
  known <- liftIO (readIORef stage.pictures)
  maybe load pure (Map.lookup path known)
  where
    load = do
      bitmap <- openedAsset stage path >>= decoded >>= kept
      unless (isNil bitmap) $ liftIO (modifyIORef' stage.pictures (Map.insert path bitmap))
      pure bitmap

openedAsset :: Stage -> Text -> Jni (Ref InputStream)
openedAsset stage path = call stage.activity getAssets >>= \assets -> call assets openAsset path

readAsset :: Stage -> Text -> Jni ByteString
readAsset stage path = do
  stream <- openedAsset stage path
  if isNil stream
    then pure mempty
    else (call stream readAllBytes >>= bytes) <* call stream closeStream

decoded :: Ref InputStream -> Jni (Ref Bitmap)
decoded stream
  | isNil stream = pure nil
  | otherwise = static decodeStream stream <* call stream closeStream

kept :: Ref Bitmap -> Jni (Ref Bitmap)
kept bitmap = if isNil bitmap then pure nil else global bitmap

request :: Stage -> Text -> Jni ()
request stage address = liftIO $ do
  isNew <- atomicModifyIORef' stage.requested $ \asked ->
    (Set.insert address asked, Set.notMember address asked)
  when isNew $ writeChan stage.errands (Fetch address)

forgotten :: Stage -> Live -> Jni ()
forgotten stage live = for_ live.wanted $ \address -> when ("file:" `T.isPrefixOf` address) $ do
  others <- liftIO (readIORef stage.lives)
  unless (any ((== Just address) . (.wanted)) others) $ do
    liftIO (atomicModifyIORef' stage.requested (\asked -> (Set.delete address asked, ())))
    bitmap <- liftIO . atomicModifyIORef' stage.pictures $ \known ->
      (Map.delete address known, Map.lookup address known)
    for_ bitmap forget

errand :: Stage -> Machine -> IO ()
errand stage vm = attached vm $ \env -> forever $ do
  next <- readChan stage.errands
  runJni stage.cache env . framed $ do
    arrival <- case next of
      Fetch address -> fmap (Fetched address) <$> loaded address
      Keep from path -> do
        isSaved <- call stage.activity shrink from (T.pack path) longest
        pure (if isSaved then Just (Stored path) else Nothing)
      Carry from to path -> Just . Carried path <$> call stage.activity carry from to
    for_ arrival $ \found -> do
      liftIO (atomicModifyIORef' stage.arrived (\waiting -> (found : waiting, ())))
      call stage.activity runOnUiThread (upcast stage.activity)
  where
    longest = 1600

loaded :: Text -> Jni (Maybe (Ref Bitmap))
loaded address = do
  link <- new url address
  bitmap <- if isNil link then pure nil else call link openStream >>= decoded >>= kept
  if isNil bitmap
    then pure Nothing
    else Just bitmap <$ call bitmap setBitmapDensity pixelPerPoint
  where
    pixelPerPoint = 160

drain :: Stage -> Jni [Arrival]
drain stage = do
  arrivals <- liftIO (atomicModifyIORef' stage.arrived ([],))
  for_ [(address, bitmap) | Fetched address bitmap <- arrivals] $ \(address, bitmap) -> do
    liftIO (modifyIORef' stage.pictures (Map.insert address bitmap))
    known <- liftIO (readIORef stage.lives)
    for_ known $ \live -> when (live.wanted == Just address) $ wear stage live bitmap
  pure (reverse (filter (not . isBitmap) arrivals))
  where
    isBitmap = \case
      Fetched _ _ -> True
      _ -> False
