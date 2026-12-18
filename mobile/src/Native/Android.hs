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
  , back
  , barsChanged
  , laidOut
  , picturesArrived
  , configured
  ) where

import Control.Concurrent (ThreadId, forkOS, killThread)
import Control.Concurrent.Chan (newChan)
import Control.Monad.IO.Class (MonadIO (..))
import Data.Foldable (for_, traverse_)
import Data.IORef (newIORef, readIORef, writeIORef)
import Data.Int (Int32)
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import Native.Android.Attributes
import Native.Android.Motion
import Native.Android.Nodes
import Native.Android.Picture
import Native.Android.State
import Native.Diff (Op (..))
import Native.Java
import Native.Jni
  ( Env
  , Jni
  , Raw
  , Ref (..)
  , call
  , forget
  , framed
  , fromJava
  , global
  , machine
  , new
  , newCache
  , runJni
  , static
  )
import Native.Runtime
  ( App
  , Apply
  , Device (..)
  , Runtime
  , Window (..)
  , dispatch
  , resize
  , retreat
  , start
  )
import Native.View (Contact (..), Signal (..))

type JObject = Raw

type JString = Raw

data Session = Session
  { stage :: Stage
  , runtime :: Runtime
  , downloader :: ThreadId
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
  downloads <- newChan
  arrived <- newIORef []
  let stage =
        Stage {cache, activity, scale, lives, top, bars, faces, pictures, requested, downloads, arrived}
  downloader <- forkOS (download stage vm)
  let device =
        Device
          { window
          , folder = T.unpack path
          , browse = onStage stage env . visit stage
          , asset = onStage stage env . readAsset stage
          }
  runtime <- start (app device) (perform stage env)
  pure Session {stage, runtime, downloader}

close :: Env -> Session -> IO ()
close env session = do
  killThread session.downloader
  onStage stage env $ do
    lives <- liftIO (readIORef stage.lives)
    for_ lives $ \live -> cancelMotions live >> forget live.view
    liftIO (readIORef stage.faces) >>= traverse_ forget
    liftIO (readIORef stage.pictures) >>= traverse_ forget
    liftIO (readIORef stage.arrived) >>= traverse_ (forget . snd)
    forget stage.activity
  where
    stage = session.stage

onStage :: Stage -> Env -> Jni a -> IO a
onStage stage env = runJni stage.cache env . framed

perform :: Stage -> Env -> Apply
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

signal :: Env -> Session -> Int32 -> Signal -> IO ()
signal env session viewId = dispatch session.runtime (perform session.stage env) (nodeOf viewId)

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

back :: Env -> Session -> IO Bool
back env session = retreat session.runtime (perform session.stage env)

barsChanged :: Env -> Session -> Int32 -> Int32 -> Int32 -> Int32 -> IO ()
barsChanged env session left above right below = do
  writeIORef session.stage.bars Edges {above, right, below, left}
  onStage session.stage env (respectBars session.stage)

laidOut :: Env -> Session -> Int32 -> Int32 -> Int32 -> IO ()
laidOut env session viewId width height =
  onStage session.stage env (resized session.stage (nodeOf viewId) (width, height))

picturesArrived :: Env -> Session -> IO ()
picturesArrived env session = onStage session.stage env (drain session.stage)

configured :: Env -> Session -> IO ()
configured env session = do
  (_, window) <-
    onStage session.stage env (respectBars session.stage *> measure session.stage.activity)
  resize session.runtime (perform session.stage env) window
