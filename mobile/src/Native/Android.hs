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
  , permitted
  , dragged
  , pointed
  , hidden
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
import Data.IORef (IORef, newIORef, readIORef, writeIORef)
import Data.Int (Int32)
import Data.Map.Strict qualified as Map
import Data.Maybe (isNothing)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import GHC.Clock (getMonotonicTime)
import Native.Android.Attributes
import Native.Android.Constants (aac, granted, microphone, mpeg4)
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
  , Tune (..)
  , Window (..)
  , allow
  , deliver
  , dispatch
  , land
  , pulse
  , resize
  , retreat
  , start
  , vanish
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
  voice <- newIORef Nothing
  recorder <- newIORef Nothing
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
          , voice
          , recorder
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
          , pick = \path -> onStage stage env (wishing stage (`Keep` path) (`call` pickPicture))
          , snap = \path -> onStage stage env (wishing stage (`Keep` path) (`call` takePicture))
          , export = \path name ->
              onStage stage env $
                wishing stage (\to -> Carry (fileAt path) to path) (\activity -> call activity saveFile name)
          , bring = \path ->
              onStage stage env (wishing stage (\from -> Carry from (fileAt path) path) (`call` chooseFile))
          , remind = \title details start ->
              onStage stage env (call stage.activity addReminder title details (fromIntegral start))
          , dictate = onStage stage env . taped stage
          , cease = onStage stage env (ceased stage)
          , tune = onStage stage env . tuned stage
          , hear = onStage stage env (heardIn stage)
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
    for_ [bitmap | Fetched _ bitmap <- arrivals] forget
    silenced stage.player
    silenced stage.voice
    ceased stage
    forget stage.activity
  where
    stage = session.stage

onStage :: Stage -> Env -> Jni a -> IO a
onStage stage env = runJni stage.cache env . framed

platform :: Stage -> Env -> Platform
platform stage env = Platform {apply = perform stage env, awaken = onStage stage env . expecting stage}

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
  silenced stage.player
  assets <- call stage.activity getAssets
  file <- call assets openFile path
  player <- new mediaPlayer >>= global
  call player setDataSource file
  call file closeFile
  call player prepare
  call player startPlaying
  liftIO (writeIORef stage.player (Just player))

silenced :: IORef (Maybe (Ref MediaPlayer)) -> Jni ()
silenced holder = do
  liftIO (readIORef holder) >>= traverse_ (\player -> call player release *> forget player)
  liftIO (writeIORef holder Nothing)

tuned :: Stage -> Tune -> Jni ()
tuned stage = \case
  Load path -> do
    silenced stage.voice
    voice <- new mediaPlayer >>= global
    call voice setDataPath (T.pack path)
    call voice prepare
    liftIO (writeIORef stage.voice (Just voice))
  Roll speed -> onVoice $ \voice -> do
    call voice startPlaying
    new playbackParams
      >>= (\params -> call params setSpeed (realToFrac speed))
      >>= call voice setPlaybackParams
  Stay -> onVoice (`call` pausePlaying)
  Jump seconds -> onVoice $ \voice -> call voice seekTo (round (seconds * 1000))
  where
    onVoice act = liftIO (readIORef stage.voice) >>= traverse_ act

heardIn :: Stage -> Jni (Bool, Double)
heardIn stage =
  liftIO (readIORef stage.voice) >>= \case
    Nothing -> pure (False, 0)
    Just voice -> do
      isMoving <- call voice isPlaying
      position <- call voice getCurrentPosition
      pure (isMoving, fromIntegral position / 1000)

taped :: Stage -> FilePath -> Jni Bool
taped stage path = do
  permission <- call stage.activity checkSelfPermission "android.permission.RECORD_AUDIO"
  if permission /= granted
    then False <$ call stage.activity askMicrophone
    else do
      ceased stage
      recorder <- new mediaRecorder (upcast stage.activity) >>= global
      call recorder setAudioSource microphone
      call recorder setOutputFormat mpeg4
      call recorder setAudioEncoder aac
      call recorder setAudioEncodingBitRate 48000
      call recorder setAudioSamplingRate 44100
      call recorder setOutputFile (T.pack path)
      call recorder prepareRecording
      call recorder startRecording
      liftIO (writeIORef stage.recorder (Just recorder))
      pure True

ceased :: Stage -> Jni ()
ceased stage = do
  known <- liftIO (readIORef stage.recorder)
  for_ known $ \recorder -> do
    call recorder stopRecording
    call recorder releaseRecorder
    forget recorder
  liftIO (writeIORef stage.recorder Nothing)

steered :: Stage -> Steering -> Jni ()
steered stage steering = do
  lives <- liftIO (readIORef stage.lives)
  for_ lives $ \live -> when (live.kind == Player) $ call (webView live) evaluate script nil
  where
    script = case steering of
      Resume -> "resume()"
      Halt -> "halt()"
      SeekTo seconds -> "seek(" <> T.pack (show seconds) <> ")"

wishing :: Stage -> (Text -> Errand) -> (Ref MainActivity -> Jni a) -> Jni a
wishing stage errandFor ask = do
  liftIO (writeIORef stage.wished (Just errandFor))
  ask stage.activity

fileAt :: FilePath -> Text
fileAt path = "file://" <> T.pack path

expecting :: Stage -> Double -> Jni ()
expecting stage period = do
  waiting <- liftIO (readIORef stage.expected)
  top <- liftIO (readIORef stage.top)
  when (isNothing waiting) . for_ top $ \node -> withLive stage node $ \live -> do
    now <- liftIO getMonotonicTime
    liftIO (writeIORef stage.expected (Just (now + period - slack)))
    void (call live.view postDelayed (upcast stage.activity) (round (period * 1000)))

slack :: Double
slack = 0.05

signal :: Env -> Session -> Int32 -> Signal -> IO ()
signal env session viewId = dispatch session.runtime (platform session.stage env) (nodeOf viewId)

tapped :: Env -> Session -> Int32 -> Int32 -> (Float, Float) -> (Float, Float) -> IO ()
tapped env session viewId offset (x, y) (inwardX, inwardY) = do
  bars <- readIORef session.stage.bars
  let points position edge = (realToFrac position - fromIntegral edge) / session.stage.scale
      contact =
        Contact
          { offset = fromIntegral offset
          , across = points x bars.left
          , down = points y bars.above
          , fromLeft = points inwardX 0
          , fromTop = points inwardY 0
          }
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
  for_ wished $ \errandFor -> do
    writeIORef stage.wished Nothing
    place <- onStage stage env (fromJava (Ref address))
    writeChan stage.errands (errandFor place)
  where
    stage = session.stage

permitted :: Env -> Session -> Bool -> IO ()
permitted env session isAllowed = allow isAllowed session.runtime (platform session.stage env)

dragged :: Env -> Session -> Int32 -> Int32 -> IO ()
dragged env session viewId position = signal env session viewId (Dragged (fromIntegral position))

pointed :: Env -> Session -> Int32 -> JString -> IO ()
pointed env session viewId payload = do
  name <- onStage session.stage env (fromJava (Ref payload))
  signal env session viewId (Pointed name)

hidden :: Env -> Session -> IO ()
hidden env session = vanish session.runtime (platform session.stage env)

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
  onStage stage env (drain stage)
    >>= traverse_ (\arrival -> announced arrival session.runtime (platform stage env))
  now <- getMonotonicTime
  expected <- readIORef stage.expected
  when (maybe False (<= now) expected) $ do
    writeIORef stage.expected Nothing
    pulse session.runtime (platform stage env)
  where
    stage = session.stage
    announced = \case
      Stored path -> deliver path
      Carried path isWhole -> land path isWhole
      Fetched _ _ -> \_ _ -> pure ()

configured :: Env -> Session -> IO ()
configured env session = do
  (_, window) <-
    onStage session.stage env (respectBars session.stage *> measure session.stage.activity)
  resize session.runtime (platform session.stage env) window
