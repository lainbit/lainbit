module Native.Runtime
  ( App (..)
  , Window (..)
  , Device (..)
  , Apply
  , Runtime
  , start
  , dispatch
  , retreat
  , resize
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
  }

data App model msg = App
  { initial :: IO model
  , update :: msg -> model -> IO model
  , view :: model -> View msg
  , back :: model -> Maybe msg
  , resized :: Window -> msg
  }

type Apply = [Op] -> IO ()

data Live model msg = Live
  { model :: model
  , node :: Node
  , handlers :: Map (NodeId, Event) (Handler msg)
  , next :: Int
  }

data Runtime = forall model msg. Runtime (App model msg) (IORef (Live model msg)) (IORef Bool)

start :: App model msg -> Apply -> IO Runtime
start app apply = do
  model <- app.initial
  let shown = settle (app.view model)
      (node, ops, next) = render 0 shown
  live <- newIORef Live {model, node, handlers = handlersOf node shown, next}
  busy <- newIORef False
  apply ops
  pure (Runtime app live busy)

dispatch :: Runtime -> Apply -> NodeId -> Signal -> IO ()
dispatch (Runtime app live busy) apply target signal = do
  now <- readIORef live
  let shown = case signal of
        Typed content _ -> typed target content now.node
        _ -> now.node
  mapM_
    (step app live busy apply now {node = shown})
    (Map.lookup (target, raisedBy signal) now.handlers >>= answering signal)

answering :: Signal -> Handler msg -> Maybe msg
answering signal handler = case (signal, handler) of
  (Tapped _, OnTap msg) -> Just msg
  (Tapped at, OnTapAt toMsg) -> Just (toMsg at)
  (Typed content at, OnType toMsg) -> Just (toMsg content at)
  (Selected from to, OnSelect toMsg) -> Just (toMsg from to)
  (Erased, OnErase msg) -> Just msg
  _ -> Nothing

retreat :: Runtime -> Apply -> IO Bool
retreat (Runtime app live busy) apply = do
  now <- readIORef live
  case app.back now.model of
    Nothing -> pure False
    Just msg -> True <$ step app live busy apply now msg

resize :: Runtime -> Apply -> Window -> IO ()
resize (Runtime app live busy) apply window = do
  now <- readIORef live
  step app live busy apply now (app.resized window)

step
  :: App model msg -> IORef (Live model msg) -> IORef Bool -> Apply -> Live model msg -> msg -> IO ()
step app live busy apply now msg = do
  changing <- readIORef busy
  unless changing . bracket_ (writeIORef busy True) (writeIORef busy False) $ do
    model <- app.update msg now.model
    let shown = settle (app.view model)
        (node, ops, next) = patch now.next now.node shown
    writeIORef live Live {model, node, handlers = handlersOf node shown, next}
    apply ops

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
