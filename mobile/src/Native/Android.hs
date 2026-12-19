module Native.Android
  ( Session
  , Env
  , JObject
  , JString
  , open
  , close
  , tapped
  , typed
  , selected
  , erased
  , followed
  , chosen
  , back
  , barsChanged
  , laidOut
  , woken
  , configured
  ) where

import Control.Concurrent (ThreadId, forkOS, killThread)
import Control.Concurrent.Chan (newChan, writeChan)
import Control.Monad (void, when)
import Control.Monad.IO.Class (MonadIO (..))
import Data.Foldable (for_, traverse_)
import Data.IORef (newIORef, readIORef, writeIORef)
import Data.Int (Int32)
import Data.Map.Strict qualified as Map
import Data.Maybe (isNothing)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import GHC.Clock (getMonotonicTime)
import Native.Android.Attributes
import Native.Android.Motion
import Native.Android.Nodes
import Native.Android.Picture
import Native.Android.State
import Native.Diff (Op (..))
import Native.Java
import Native.Jni
  ( Chars (..)
  , Env
  , Jni
  , Method
  , Raw
  , Ref (..)
  , assume
  , call
  , forget
  , framed
  , fromJava
  , global
  , machine
  , new
  , newCache
  , nil
  , runJni
  , static
  , upcast
  )
import Native.Runtime
  ( App
  , Device (..)
  , Platform (..)
  , Runtime
  , Steering (..)
  , Window (..)
  , deliver
  , dispatch
  , pulse
  , resize
  , retreat
  , start
  )
import Native.View (Contact (..), Playback (..), Signal (..), Widget (Player))

type JObject = Raw

type JString = Raw

data Session = Session
  { stage :: Stage
  , runtime :: Runtime
  , runner :: ThreadId
  }

open
  :: Env -> JObject -> JString -> (Device -> App model msg) -> IO Session
open env this folder app = do
  cache <- newCache
  (activity, scale, window, path, vm) <- runJni cache env . framed $ do
    activity <- global (Ref this)
    (scale, window) <- measure activity
    path <- fromJava (Ref folder)
    vm <- machine
    pure (activity, scale, window, path, vm)
  lives <- newIORef Map.empty
  top <- newIORef Nothing
  bars <- newIORef (Edges 0 0 0 0)
  faces <- newIORef Map.empty
  pictures <- newIORef Map.empty
  requested <- newIORef Set.empty
  errands <- newChan
  arrived <- newIORef []
  wished <- newIORef Nothing
  player <- newIORef Nothing
  expected <- newIORef Nothing
  let stage =
        Stage
          { cache
          , activity
          , scale
          , lives
          , top
          , bars
          , faces
          , pictures
          , requested
          , errands
          , arrived
          , wished
          , player
          , expected
          }
  runner <- forkOS (errand stage vm)
  let device =
        Device
          { window
          , folder = T.unpack path
          , browse = onStage stage env . visit stage
          , asset = onStage stage env . readAsset stage
          , copy = onStage stage env . copied stage
          , play = onStage stage env . played stage
          , steer = onStage stage env . steered stage
          , pick = onStage stage env . picturing stage pickPicture
          , snap = onStage stage env . picturing stage takePicture
          }
  runtime <- start (app device) (platform stage env)
  pure Session {stage, runtime, runner}

close :: Env -> Session -> IO ()
close env session = do
  killThread session.runner
  onStage stage env $ do
    lives <- liftIO (readIORef stage.lives)
    for_ lives $ \live -> cancelMotions live >> forget live.view
    liftIO (readIORef stage.faces) >>= traverse_ forget
    liftIO (readIORef stage.pictures) >>= traverse_ forget
    arrivals <- liftIO (readIORef stage.arrived)
    for_ [bitmap | Loaded _ bitmap <- arrivals] forget
    silenced stage
    forget stage.activity
  where
    stage = session.stage

onStage :: Stage -> Env -> Jni a -> IO a
onStage stage env = runJni stage.cache env . framed

platform :: Stage -> Env -> Platform
platform stage env = Platform {apply = perform stage env, awaken = onStage stage env (expecting stage)}

perform :: Stage -> Env -> [Op] -> IO ()
perform stage env = traverse_ $ \op -> onStage stage env $ case op of
  Create node widget -> create stage node widget
  Set node prop -> withLive stage node (assign stage prop)
  Unset node key -> withLive stage node (unassign stage key)
  Listen node event -> withLive stage node (listen stage event True)
  Mute node event -> withLive stage node (listen stage event False)
  Insert parent index child -> insert stage parent index child
  Detach parent child -> detach stage parent child
  Destroy node -> destroy stage node
  Root node -> root stage node

visit :: Stage -> Text -> Jni ()
visit stage address = do
  uri <- static parse address
  new intent "android.intent.action.VIEW" uri >>= call stage.activity startActivity

copied :: Stage -> Text -> Jni ()
copied stage content = do
  service <- call stage.activity getSystemService "clipboard"
  clip <- static newPlainText (Chars "") (Chars content)
  call (assume @_ @Clipboard service) setPrimaryClip clip

played :: Stage -> Text -> Jni ()
played stage path = do
  silenced stage
  assets <- call stage.activity getAssets
  file <- call assets openFile path
  player <- new mediaPlayer >>= global
  call player setDataSource file
  call file closeFile
  call player prepare
  call player startPlaying
  liftIO (writeIORef stage.player (Just player))

silenced :: Stage -> Jni ()
silenced stage = do
  liftIO (readIORef stage.player) >>= traverse_ (\player -> call player release *> forget player)
  liftIO (writeIORef stage.player Nothing)

steered :: Stage -> Steering -> Jni ()
steered stage steering = do
  lives <- liftIO (readIORef stage.lives)
  for_ lives $ \live -> when (live.kind == Player) $ call (webView live) evaluate script nil
  where
    script = case steering of
      Resume -> "resume()"
      Halt -> "halt()"
      SeekTo seconds -> "seek(" <> T.pack (show seconds) <> ")"

picturing :: Stage -> Method MainActivity (Jni ()) -> FilePath -> Jni ()
picturing stage ask path = do
  liftIO (writeIORef stage.wished (Just path))
  call stage.activity ask

expecting :: Stage -> Jni ()
expecting stage = do
  waiting <- liftIO (readIORef stage.expected)
  top <- liftIO (readIORef stage.top)
  when (isNothing waiting) . for_ top $ \node -> withLive stage node $ \live -> do
    now <- liftIO getMonotonicTime
    liftIO (writeIORef stage.expected (Just (now + period - slack)))
    void (call live.view postDelayed (upcast stage.activity) (round (period * 1000)))

period, slack :: Double
period = 1
slack = 0.05

signal :: Env -> Session -> Int32 -> Signal -> IO ()
signal env session viewId = dispatch session.runtime (platform session.stage env) (nodeOf viewId)

tapped :: Env -> Session -> Int32 -> Int32 -> Float -> Float -> IO ()
tapped env session viewId offset x y = do
  bars <- readIORef session.stage.bars
  let points position edge = (realToFrac position - fromIntegral edge) / session.stage.scale
      contact = Contact {offset = fromIntegral offset, across = points x bars.left, down = points y bars.above}
  signal env session viewId (Tapped contact)

typed :: Env -> Session -> Int32 -> JString -> Int32 -> IO ()
typed env session viewId payload caret = do
  content <- onStage session.stage env (fromJava (Ref payload))
  signal env session viewId (Typed content (fromIntegral caret))

selected :: Env -> Session -> Int32 -> Int32 -> Int32 -> IO ()
selected env session viewId from to =
  signal env session viewId (Selected (fromIntegral from) (fromIntegral to))

erased :: Env -> Session -> Int32 -> IO ()
erased env session viewId = signal env session viewId Erased

followed :: Env -> Session -> Int32 -> Int32 -> Int32 -> IO ()
followed env session viewId seconds phase =
  signal env session viewId (Followed (fromIntegral seconds) (phaseOf phase))

chosen :: Env -> Session -> JString -> IO ()
chosen env session address = do
  wished <- readIORef stage.wished
  for_ wished $ \path -> do
    writeIORef stage.wished Nothing
    from <- onStage stage env (fromJava (Ref address))
    writeChan stage.errands (Keep from path)
  where
    stage = session.stage

phaseOf :: Int32 -> Playback
phaseOf = \case
  0 -> Ended
  1 -> Playing
  2 -> Paused
  3 -> Buffering
  10 -> Stuck
  11 -> Blocked
  _ -> Waiting

back :: Env -> Session -> IO Bool
back env session = retreat session.runtime (platform session.stage env)

barsChanged :: Env -> Session -> Int32 -> Int32 -> Int32 -> Int32 -> IO ()
barsChanged env session left above right below = do
  writeIORef session.stage.bars Edges {above, right, below, left}
  onStage session.stage env (respectBars session.stage)

laidOut :: Env -> Session -> Int32 -> Int32 -> Int32 -> IO ()
laidOut env session viewId width height =
  onStage session.stage env (resized session.stage (nodeOf viewId) (width, height))

woken :: Env -> Session -> IO ()
woken env session = do
  onStage stage env (drain stage) >>= traverse_ (deliver session.runtime (platform stage env))
  now <- getMonotonicTime
  expected <- readIORef stage.expected
  when (maybe False (<= now) expected) $ do
    writeIORef stage.expected Nothing
    pulse session.runtime (platform stage env)
  where
    stage = session.stage

configured :: Env -> Session -> IO ()
configured env session = do
  (_, window) <-
    onStage session.stage env (respectBars session.stage *> measure session.stage.activity)
  resize session.runtime (platform session.stage env) window
