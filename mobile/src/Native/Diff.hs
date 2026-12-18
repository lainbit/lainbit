module Native.Diff
  ( NodeId (..)
  , Node (..)
  , Op (..)
  , render
  , patch
  ) where

import Control.Monad (foldM_, forM_, unless, when, zipWithM, zipWithM_)
import Control.Monad.Trans.State.Strict (State, execState, get, modify', put, runState)
import Data.List (delete, find)
import Data.Map.Strict qualified as Map
import Data.Maybe (isNothing)
import Data.Set qualified as Set
import Data.Text (Text)
import Native.View (Event, Prop, PropKey, View (..), Widget (..), eventOf, propKey)

newtype NodeId = NodeId Int
  deriving stock (Show, Eq, Ord)

data Node = Node
  { nodeId :: NodeId
  , widget :: Widget
  , key :: Maybe Text
  , props :: [Prop]
  , events :: [Event]
  , children :: [Node]
  }
  deriving stock (Show, Eq)

data Op
  = Create NodeId Widget
  | Set NodeId Prop
  | Unset NodeId PropKey
  | Listen NodeId Event
  | Mute NodeId Event
  | Insert NodeId Int NodeId
  | Detach NodeId NodeId
  | Destroy NodeId
  | Root NodeId
  deriving stock (Show, Eq)

data Progress = Progress
  { next :: Int
  , done :: [Op]
  , farewells :: Build ()
  }

type Build = State Progress

emit :: Op -> Build ()
emit op = modify' (\now -> now {done = op : now.done})

fresh :: Build NodeId
fresh = do
  now <- get
  put now {next = now.next + 1}
  pure (NodeId now.next)

afterwards :: Build () -> Build ()
afterwards parting = modify' (\now -> now {farewells = now.farewells >> parting})

run :: Int -> Build a -> (a, [Op], Int)
run next build = (made, reverse final.done, final.next)
  where
    (made, built) = runState build Progress {next, done = [], farewells = pure ()}
    final = execState built.farewells built

render :: Int -> View msg -> (Node, [Op], Int)
render next view = run next $ do
  node <- mount view
  emit (Root node.nodeId)
  pure node

patch :: Int -> Node -> View msg -> (Node, [Op], Int)
patch next old view = run next $ do
  node <- update old view
  when (node.nodeId /= old.nodeId) $ do
    emit (Root node.nodeId)
    destroy old
  pure node

mount :: View msg -> Build Node
mount view = do
  self <- fresh
  emit (Create self view.widget)
  let props = latest view.props
      events = eventsOf view
  mapM_ (emit . Set self) props
  mapM_ (emit . Listen self) events
  children <- mapM mount view.children
  zipWithM_ (\index child -> emit (Insert self index child.nodeId)) [0 ..] children
  pure Node {nodeId = self, widget = view.widget, key = view.key, props, events, children}

destroy :: Node -> Build ()
destroy node = do
  mapM_ destroy node.children
  emit (Destroy node.nodeId)

update :: Node -> View msg -> Build Node
update old view
  | old.widget /= view.widget = mount view
  | otherwise = do
      let self = old.nodeId
          props = latest view.props
          events = eventsOf view
          was = Map.fromList [(propKey p, p) | p <- old.props]
          now = Map.fromList [(propKey p, p) | p <- props]
      forM_ (Map.toList now) $ \(k, p) ->
        unless (Map.lookup k was == Just p) (emit (Set self p))
      forM_ (Map.keys (Map.difference was now)) (emit . Unset self)
      forM_ events $ \e -> unless (e `elem` old.events) (emit (Listen self e))
      forM_ old.events $ \e -> unless (e `elem` events) (emit (Mute self e))
      children <- reconcile old view.children
      pure Node {nodeId = self, widget = old.widget, key = view.key, props, events, children}

reconcile :: Node -> [View msg] -> Build [Node]
reconcile owner views = do
  let pairs = matches olds views
      kept = [old.nodeId | Just old <- pairs]
      gone = [old | old <- olds, old.nodeId `notElem` kept]
      leaving = map (.nodeId) gone
      detachGone = mapM_ (emit . Detach parent) leaving
  children <- zipWithM (maybe mount update) pairs views
  if holdsOne owner.widget
    then do
      detachGone
      foldM_ (place []) (kept, 0) (map (.nodeId) children)
    else do
      foldM_ (place leaving) (map (.nodeId) olds, 0) (map (.nodeId) children)
      afterwards detachGone
  afterwards (mapM_ destroy gone)
  pure children
  where
    parent = owner.nodeId
    olds = owner.children
    place leaving (current, from) child
      | take 1 (drop index current) == [child] = pure (current, index + 1)
      | otherwise = do
          when (child `elem` current) (emit (Detach parent child))
          emit (Insert parent index child)
          let (before, after) = splitAt index (delete child current)
          pure (before <> (child : after), index + 1)
      where
        index = from + length (takeWhile (`elem` leaving) (drop from current))

holdsOne :: Widget -> Bool
holdsOne = (`elem` [Scroll, Slide])

matches :: [Node] -> [View msg] -> [Maybe Node]
matches olds views = reverse (go (filter (isNothing . (.key)) olds) [] views)
  where
    go _ found [] = found
    go free found (view : rest) = case view.key of
      Just k ->
        let taken = [old.nodeId | Just old <- found]
            same old = old.key == Just k && old.widget == view.widget && old.nodeId `notElem` taken
         in go free (find same olds : found) rest
      Nothing -> case free of
        old : others -> go others ((if old.widget == view.widget then Just old else Nothing) : found) rest
        [] -> go [] (Nothing : found) rest

latest :: [Prop] -> [Prop]
latest props = Map.elems (Map.fromList [(propKey p, p) | p <- props])

eventsOf :: View msg -> [Event]
eventsOf view = Set.toAscList (Set.fromList (map eventOf view.handlers))
