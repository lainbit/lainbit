module Native.Runtime
  ( App (..)
  , Window (..)
  , Device (..)
  , Steering (..)
  , Tune (..)
  , Platform (..)
  , Runtime
  , start
  , dispatch
  , retreat
  , resize
  , pulse
  , deliver
  , land
  , allow
  , vanish
  ) where

import Control.Exception (bracket_)
import Control.Monad (unless)
import Data.ByteString (ByteString)
import Data.IORef (IORef, newIORef, readIORef, writeIORef)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Native.Diff (Node (..), NodeId, Op, patch, render)
import Native.View
  ( Event
  , Handler (..)
  , Prop (..)
  , Signal (..)
  , View (..)
  , eventOf
  , raisedBy
  , settle
  )

data Window = Window {across :: Double, down :: Double}
  deriving stock (Show, Eq)

data Device = Device
  { window :: Window
  , folder :: FilePath
  , browse :: Text -> IO ()
  , asset :: Text -> IO ByteString
  , copy :: Text -> IO ()
  , play :: Text -> IO ()
  , steer :: Steering -> IO ()
  , pick :: FilePath -> IO ()
  , snap :: FilePath -> IO ()
  , export :: FilePath -> Text -> IO ()
  , bring :: FilePath -> IO ()
  , remind :: Text -> Text -> Int -> IO Bool
  , dictate :: FilePath -> IO Bool
  , cease :: IO ()
  , tune :: Tune -> IO ()
  , hear :: IO (Bool, Double)
  }

data Steering = Resume | Halt | SeekTo Int
  deriving stock (Show, Eq)

data Tune = Load FilePath | Roll Double | Stay | Jump Double
  deriving stock (Show, Eq)

data App model msg = App
  { initial :: IO model
  , update :: msg -> model -> IO model
  , view :: model -> View msg
  , back :: model -> Maybe msg
  , resized :: Window -> msg
  , beat :: model -> Maybe (Double, msg)
  , pictured :: FilePath -> msg
  , carried :: FilePath -> Bool -> msg
  , allowed :: Bool -> msg
  , vanished :: msg
  }

data Platform = Platform
  { apply :: [Op] -> IO ()
  , awaken :: Double -> IO ()
  }

data Live model msg = Live
  { model :: model
  , node :: Node
  , handlers :: Map (NodeId, Event) (Handler msg)
  , next :: Int
  }

data Runtime = forall model msg. Runtime (App model msg) (IORef (Live model msg)) (IORef Bool)

start :: App model msg -> Platform -> IO Runtime
start app platform = do
  model <- app.initial
  let shown = settle (app.view model)
      (node, ops, next) = render 0 shown
  live <- newIORef Live {model, node, handlers = handlersOf node shown, next}
  busy <- newIORef False
  platform.apply ops
  mapM_ (platform.awaken . fst) (app.beat model)
  pure (Runtime app live busy)

dispatch :: Runtime -> Platform -> NodeId -> Signal -> IO ()
dispatch (Runtime app live busy) platform target signal = do
  now <- readIORef live
  let shown = case signal of
        Typed content _ -> typed target content now.node
        _ -> now.node
  mapM_
    (step app live busy platform now {node = shown})
    (Map.lookup (target, raisedBy signal) now.handlers >>= answering signal)

answering :: Signal -> Handler msg -> Maybe msg
answering signal handler = case (signal, handler) of
  (Tapped _, OnTap msg) -> Just msg
  (Tapped at, OnTapAt toMsg) -> Just (toMsg at)
  (Typed content at, OnType toMsg) -> Just (toMsg content at)
  (Selected from to, OnSelect toMsg) -> Just (toMsg from to)
  (Erased, OnErase msg) -> Just msg
  (Followed seconds phase, OnFollow toMsg) -> Just (toMsg seconds phase)
  (Dragged position, OnDrag toMsg) -> Just (toMsg position)
  (Pointed name, OnPoint toMsg) -> Just (toMsg name)
  _ -> Nothing

retreat :: Runtime -> Platform -> IO Bool
retreat (Runtime app live busy) platform = do
  now <- readIORef live
  case app.back now.model of
    Nothing -> pure False
    Just msg -> True <$ step app live busy platform now msg

resize :: Runtime -> Platform -> Window -> IO ()
resize (Runtime app live busy) platform window = do
  now <- readIORef live
  step app live busy platform now (app.resized window)

pulse :: Runtime -> Platform -> IO ()
pulse (Runtime app live busy) platform = do
  now <- readIORef live
  mapM_ (step app live busy platform now . snd) (app.beat now.model)

deliver :: FilePath -> Runtime -> Platform -> IO ()
deliver path = report (\app -> app.pictured path)

land :: FilePath -> Bool -> Runtime -> Platform -> IO ()
land path isWhole = report (\app -> app.carried path isWhole)

allow :: Bool -> Runtime -> Platform -> IO ()
allow isAllowed = report (\app -> app.allowed isAllowed)

vanish :: Runtime -> Platform -> IO ()
vanish = report (.vanished)

report :: (forall model msg. App model msg -> msg) -> Runtime -> Platform -> IO ()
report telling (Runtime app live busy) platform = do
  now <- readIORef live
  step app live busy platform now (telling app)

step
  :: App model msg -> IORef (Live model msg) -> IORef Bool -> Platform -> Live model msg -> msg -> IO ()
step app live busy platform now msg = do
  changing <- readIORef busy
  unless changing . bracket_ (writeIORef busy True) (writeIORef busy False) $ do
    model <- app.update msg now.model
    let shown = settle (app.view model)
        (node, ops, next) = patch now.next now.node shown
    writeIORef live Live {model, node, handlers = handlersOf node shown, next}
    platform.apply ops
    mapM_ (platform.awaken . fst) (app.beat model)

handlersOf :: Node -> View msg -> Map (NodeId, Event) (Handler msg)
handlersOf node view =
  Map.fromList [((node.nodeId, eventOf h), h) | h <- view.handlers]
    <> mconcat (zipWith handlersOf node.children view.children)

typed :: NodeId -> Text -> Node -> Node
typed target content node =
  Node
    { nodeId = node.nodeId
    , widget = node.widget
    , key = node.key
    , props = if isTarget then filter (not . isText) node.props <> [Text content] else node.props
    , events = node.events
    , children = if isTarget then node.children else map (typed target content) node.children
    }
  where
    isTarget = node.nodeId == target
    isText = \case
      Text _ -> True
      _ -> False
