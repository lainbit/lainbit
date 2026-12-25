{-# LANGUAGE ExplicitNamespaces #-}

module Native.Android.Nodes
  ( create
  , insert
  , detach
  , destroy
  , root
  , listen
  , reveal
  , respectBars
  , measure
  , viewIdOf
  , nodeOf
  ) where

import Control.Monad (void, when)
import Control.Monad.IO.Class (MonadIO (..))
import Data.Foldable (for_)
import Data.IORef (atomicModifyIORef', modifyIORef', readIORef, writeIORef)
import Data.Int (Int32)
import Data.Map.Strict qualified as Map
import Native.Android.Constants
import Native.Android.Layout
import Native.Android.Motion
import Native.Android.Picture
import Native.Android.State
import Native.Diff (NodeId (..))
import Native.Java
import Native.Jni (Java, Jni, Ref, call, forget, get, global, new, nil, upcast, type (<:))
import Native.Runtime (Window (..))
import Native.View (Event (..), Widget (..))

viewIdOf :: NodeId -> Int32
viewIdOf (NodeId node) = fromIntegral node + 1

nodeOf :: Int32 -> NodeId
nodeOf viewId = NodeId (fromIntegral viewId - 1)

create :: Stage -> NodeId -> Widget -> Jni ()
create stage node kind = do
  view <- widget stage kind
  call view setId (viewIdOf node)
  call view setDefaultFocusHighlightEnabled False
  live <- fresh node kind <$> global view
  when (isText live) $ do
    call (label live) setBreakStrategy simpleBreaks
    call (label live) setHyphenationFrequency 0
  liftIO (modifyIORef' stage.lives (Map.insert node live))

widget :: Stage -> Widget -> Jni (Ref View)
widget stage = \case
  Column -> do
    box <- make @LinearLayout
    call box setOrientation vertical
    unclipped box
  Row -> do
    box <- make @LinearLayout
    call box setOrientation horizontal
    call box linearGravity centerVertical
    unclipped box
  Flow -> do
    box <- make @Flexbox
    call box setFlexWrap wrapping
    call box setAlignItems stretching
    unclipped box
  Supple -> do
    box <- make @Flexbox
    call box setAlignItems centering
    unclipped box
  Stack -> make @FrameLayout >>= unclipped
  Scroll -> do
    box <- make @ScrollView
    bounded (upcast box)
    call box setFillViewport True
    call box setVerticalScrollBarEnabled False
    pure (upcast box)
  Slide -> do
    box <- make @HorizontalScrollView
    bounded (upcast box)
    call box setHorizontalScrollBarEnabled False
    call box setClipToPadding False
    pure (upcast box)
  Image -> do
    shown <- make @ImageView
    fitting shown centerCrop
    pure (upcast shown)
  Field -> do
    input <- new entry stage.activity
    call input setInputType proseInput
    call input setIncludeFontPadding False
    call input setBackground nil
    pure (upcast input)
  Slider -> upcast <$> make @SeekBar
  Player -> upcast <$> new theater stage.activity
  Sculpture -> upcast <$> new figure stage.activity
  Button -> do
    wording <- make @TextView
    call wording setIncludeFontPadding False
    call wording textGravity center
    pure (upcast wording)
  Label -> do
    wording <- make @TextView
    call wording setIncludeFontPadding False
    pure (upcast wording)
  where
    make :: forall c. Java c => Jni (Ref c)
    make = new (inContext @c) (upcast stage.activity)

unclipped :: (c <: ViewGroup, c <: View) => Ref c -> Jni (Ref View)
unclipped box = do
  call box setClipChildren False
  call box setClipToPadding False
  pure (upcast box)

insert :: Stage -> NodeId -> Int -> NodeId -> Jni ()
insert stage parentNode index childNode =
  withLive stage parentNode $ \parent ->
    withLive stage childNode $ \found -> do
      child <- update stage found (\l -> l {attached = True})
      params <- layout stage child
      call (group parent) addView child.view (fromIntegral index) params
      reveal child

detach :: Stage -> NodeId -> NodeId -> Jni ()
detach stage parentNode childNode =
  withLive stage parentNode $ \parent ->
    withLive stage childNode $ \child -> do
      call (group parent) removeView child.view
      void (update stage child (\l -> l {attached = False}))

destroy :: Stage -> NodeId -> Jni ()
destroy stage node = do
  gone <- liftIO . atomicModifyIORef' stage.lives $ \known -> (Map.delete node known, Map.lookup node known)
  for_ gone $ \live -> do
    cancelMotions live
    when (live.kind == Player) $ call (webView live) destroyPage
    forgotten stage live
    forget live.view

root :: Stage -> NodeId -> Jni ()
root stage node = withLive stage node $ \live -> do
  call live.view setFocusableInTouchMode True
  call (group live) setDescendantFocusability ownFocusFirst
  call stage.activity setContentView live.view
  liftIO (writeIORef stage.top (Just node))
  respectBars stage

listen :: Stage -> Event -> Bool -> Live -> Jni ()
listen stage event on live = case event of
  Tap -> do
    call live.view setOnClickListener (if on then upcast stage.activity else nil)
    call live.view setClickable on
  Drag -> call (seekBar live) setOnSeekBarChangeListener (if on then upcast stage.activity else nil)
  _ -> pure ()

reveal :: Live -> Jni ()
reveal live = when (live.attached && live.revealing) $ do
  call live.view setFocusableInTouchMode True
  void (call live.view requestFocus)

measure :: Ref MainActivity -> Jni (Double, Window)
measure activity = do
  metrics <- call activity getResources >>= \resources -> call resources getDisplayMetrics
  scale <- realToFrac <$> get metrics density
  across <- fromIntegral <$> get metrics widthPixels
  down <- fromIntegral <$> get metrics heightPixels
  pure (scale, Window {across = across / scale, down = down / scale})

leastRoom :: Double
leastRoom = 100

respectBars :: Stage -> Jni ()
respectBars stage = do
  top <- liftIO (readIORef stage.top)
  bars <- liftIO (readIORef stage.bars)
  (_, window) <- measure stage.activity
  let below = min bars.below (pixels stage (window.down - leastRoom) - bars.above)
  for_ top $ \node -> withLive stage node $ \live -> do
    call live.view setPadding bars.left bars.above bars.right below
    when (isGroup live) $ call (group live) setClipToPadding False
