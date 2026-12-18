module Lainbit.Together.Mesh (Mesh, Handlers, capacity, join) where

import Prelude hiding (join)

import Control.Parallel (parTraverse)
import Data.Array as Array
import Data.Either (Either(..))
import Data.Foldable (for_, traverse_)
import Data.Int (toNumber)
import Data.Map (Map)
import Data.Map as Map
import Data.Maybe (Maybe(..), maybe)
import Data.Nullable (null)
import Data.String as String
import Effect (Effect)
import Effect.Aff (Aff, Milliseconds(..), attempt, delay, joinFiber, launchAff, launchAff_)
import Effect.Class (liftEffect)
import Effect.Ref (Ref)
import Effect.Ref as Ref
import Lainbit.Together.Cipher as Cipher
import Lainbit.Together.Media (Incoming, Outgoing)
import Lainbit.Together.Relay (Relay)
import Lainbit.Together.Relay as Relay
import Lainbit.Together.Socket (Socket)
import Lainbit.Together.Socket as Socket
import Lainbit.Together.Tracker (Heard(..), Place)
import Lainbit.Together.Tracker as Tracker
import Lainbit.Together.Wire (Wire)
import Lainbit.Together.Wire as Wire

type Mesh =
  { send :: String -> String -> Effect Unit
  , broadcast :: String -> Effect Unit
  , feed :: Outgoing -> Effect Unit
  , leave :: Effect Unit
  }

type Handlers =
  { refusal :: String
  , onJoin :: String -> Effect Unit
  , onText :: String -> String -> Effect Unit
  , onMedia :: String -> Incoming -> Effect Unit
  , onLeave :: String -> Effect Unit
  , onReach :: Boolean -> Effect Unit
  , onBlocked :: Boolean -> Effect Unit
  }

type Link = { id :: String, wire :: Wire }

type Attempt = { wire :: Wire, peer :: Ref (Maybe String), isOpen :: Ref Boolean }

type Line = { tracker :: String, socket :: Socket, isLive :: Ref Boolean }

type Net =
  { place :: Place
  , secret :: Cipher.Key
  , handlers :: Handlers
  , isOver :: Ref Boolean
  , waiting :: Ref (Map String Attempt)
  , links :: Ref (Map String Link)
  , lines :: Ref (Map String Line)
  , outgoing :: Ref Outgoing
  , relays :: Array Relay
  , blocked :: Ref (Map String String)
  , isHurrying :: Ref Boolean
  }

capacity :: Int
capacity = 6

trackers :: Array String
trackers = [ "wss://tracker.openwebtorrent.com", "wss://tracker.webtorrent.dev" ]

finders :: Array String
finders = [ "stun:stun.cloudflare.com:3478", "stun:stun.l.google.com:19302" ]

join :: { code :: String, self :: String } -> Handlers -> Aff Mesh
join { code, self } handlers = do
  swarm <- String.take 20 <$> Cipher.fingerprint ("lainbit:room:" <> code)
  secret <- Cipher.key ("lainbit:key:" <> code)
  relays <- Relay.relays
  liftEffect do
    isOver <- Ref.new false
    waiting <- Ref.new Map.empty
    links <- Ref.new Map.empty
    lines <- Ref.new Map.empty
    outgoing <- Ref.new { voice: null, screen: null, camera: null }
    blocked <- Ref.new Map.empty
    isHurrying <- Ref.new false
    let net = { place: { swarm, self }, secret, handlers, isOver, waiting, links, lines, outgoing, relays, blocked, isHurrying }
    for_ trackers \tracker -> dial net tracker 0
    pure
      { send: \peer text -> Ref.read links >>= Map.lookup peer >>> traverse_ (Wire.send text <<< _.wire)
      , broadcast: \text -> Ref.read links >>= traverse_ (Wire.send text <<< _.wire)
      , feed: \streams -> do
          Ref.write streams outgoing
          Ref.read links >>= traverse_ (Wire.feed streams <<< _.wire)
      , leave: do
          Ref.write true isOver
          Ref.read lines >>= traverse_ (Socket.close <<< _.socket)
          Ref.read waiting >>= traverse_ (Wire.close <<< _.wire)
          Ref.read links >>= traverse_ (Wire.close <<< _.wire)
      }

during :: Net -> Effect Unit -> Effect Unit
during net effect = do
  isOver <- Ref.read net.isOver
  unless isOver effect

dial :: Net -> String -> Int -> Effect Unit
dial net tracker failures = do
  isLive <- Ref.new false
  holder <- Ref.new Nothing
  early <- if failures == 0 then Just <$> launchAff (gather net (capacity - 1)) else pure Nothing
  socket <- Socket.open tracker
    { onOpen: during net $ Ref.read holder >>= traverse_ \socket -> do
        let line = { tracker, socket, isLive }
        Ref.write true isLive
        Ref.modify_ (Map.insert tracker line) net.lines
        tellReach net
        launchAff_ (maybe (gather net (capacity - 1)) joinFiber early >>= speak net line true [])
    , onText: \text -> during net $ Ref.read holder >>= traverse_ \socket ->
        for_ (Tracker.hear net.place text) (follow net socket)
    , onClose: during net do
        worked <- Ref.read isLive
        Ref.write false isLive
        when worked do
          Ref.modify_ (Map.delete tracker) net.lines
          tellReach net
        unless worked $ for_ early \made -> launchAff_ (joinFiber made >>= liftEffect <<< traverse_ (forget net <<< _.id))
        let count = if worked then 1 else failures + 1
        launchAff_ do
          delay (Milliseconds (min 60000.0 (5000.0 * toNumber count)))
          liftEffect (during net (dial net tracker count))
    }
  Ref.write (Just socket) holder

tellReach :: Net -> Effect Unit
tellReach net = Ref.read net.lines >>= net.handlers.onReach <<< not <<< Map.isEmpty

gather :: Net -> Int -> Aff (Array Tracker.Offer)
gather net amount = do
  isFull <- liftEffect (Map.size <$> Ref.read net.links) <#> (_ >= capacity - 1)
  if isFull then pure [] else Array.catMaybes <$> parTraverse (const (prepare net)) (Array.range 1 amount)

speak :: Net -> Line -> Boolean -> Array String -> Array Tracker.Offer -> Aff Unit
speak net line isFirst stale offers = whileLive do
  liftEffect do
    Socket.send (Tracker.announce net.place isFirst offers) line.socket
    traverse_ (forget net) stale
  delay (Milliseconds 30000.0)
  whileLive (gather net 2 >>= speak net line false (map _.id offers))
  where
  whileLive next = do
    isLive <- liftEffect (Ref.read line.isLive)
    isOver <- liftEffect (Ref.read net.isOver)
    when (isLive && not isOver) next

prepare :: Net -> Aff (Maybe Tracker.Offer)
prepare net = do
  id <- liftEffect (Cipher.randomCode 20)
  peer <- liftEffect (Ref.new Nothing)
  try <- liftEffect (begin net id peer)
  made <- attempt (Wire.offer try.wire >>= Cipher.seal net.secret)
  isOver <- liftEffect (Ref.read net.isOver)
  case made of
    Right sealed | not isOver -> do
      liftEffect (Ref.modify_ (Map.insert id try) net.waiting)
      pure (Just { id, sealed })
    _ -> Nothing <$ liftEffect (Wire.close try.wire)

forget :: Net -> String -> Effect Unit
forget net id = do
  found <- Map.lookup id <$> Ref.read net.waiting
  for_ found \{ wire } -> do
    Ref.modify_ (Map.delete id) net.waiting
    Wire.close wire

follow :: Net -> Socket -> Heard -> Effect Unit
follow net socket = case _ of
  Offered { peer, id, sealed } -> do
    isKnown <- Map.member peer <$> Ref.read net.links
    unless isKnown $ launchAff_ $ attempt (Cipher.open net.secret sealed) >>= traverse_ \sdp -> do
      holder <- liftEffect (Ref.new (Just peer))
      try <- liftEffect (begin net id holder)
      attempt (Wire.answer sdp try.wire >>= Cipher.seal net.secret) >>= case _ of
        Right reply -> do
          liftEffect (Socket.send (Tracker.answer net.place { peer, id, sealed: reply }) socket)
          expire net id try
        Left _ -> liftEffect (Wire.close try.wire)
  Answered { peer, id, sealed } -> do
    found <- Map.lookup id <$> Ref.read net.waiting
    for_ found \try -> launchAff_ $ attempt (Cipher.open net.secret sealed) >>= traverse_ \sdp -> do
      liftEffect do
        Ref.modify_ (Map.delete id) net.waiting
        Ref.write (Just peer) try.peer
      attempt (Wire.accept sdp try.wire) >>= case _ of
        Right _ -> expire net id try
        Left _ -> liftEffect (Wire.close try.wire)

expire :: Net -> String -> Attempt -> Aff Unit
expire net id try = do
  delay (Milliseconds 10000.0)
  liftEffect (unlessOpen (during net suspect))
  delay (Milliseconds 12000.0)
  liftEffect (unlessOpen (Wire.close try.wire))
  delay (Milliseconds 45000.0)
  liftEffect (during net forgive)
  where
  unlessOpen effect = Ref.read try.isOpen >>= flip unless effect

  suspect = do
    links <- Ref.read net.links
    Ref.read try.peer >>= traverse_ \peer -> unless (Map.member peer links) do
      Ref.modify_ (Map.insert peer id) net.blocked
      tellBlocked net

  forgive = do
    Ref.modify_ (Map.filter (_ /= id)) net.blocked
    tellBlocked net

tellBlocked :: Net -> Effect Unit
tellBlocked net = Ref.read net.blocked >>= net.handlers.onBlocked <<< not <<< Map.isEmpty

hurry :: Net -> Effect Unit
hurry net = do
  isHurrying <- Ref.read net.isHurrying
  unless isHurrying do
    Ref.write true net.isHurrying
    launchAff_ do
      delay (Milliseconds 800.0)
      liftEffect (Ref.write false net.isHurrying)
      lines <- liftEffect (Ref.read net.lines)
      for_ lines \line -> liftEffect $ launchAff_ do
        offers <- gather net 2
        liftEffect (during net (Socket.send (Tracker.announce net.place false offers) line.socket))
        delay (Milliseconds 30000.0)
        liftEffect (traverse_ (forget net <<< _.id) offers)

begin :: Net -> String -> Ref (Maybe String) -> Effect Attempt
begin net id peer = do
  isOpen <- Ref.new false
  holder <- Ref.new Nothing
  wire <- Wire.create finders net.relays
    { onOpen: do
        Ref.write true isOpen
        during net $ withBoth holder \wire from -> linked net from { id, wire }
    , onText: \text -> during net $ withBoth holder \_ from -> do
        isKnown <- Map.member from <$> Ref.read net.links
        when (isKnown || text == net.handlers.refusal) (net.handlers.onText from text)
    , onMedia: \incoming -> during net $ withBoth holder \_ from -> do
        current <- Map.lookup from <$> Ref.read net.links
        when (map _.id current == Just id) (net.handlers.onMedia from incoming)
    , onClose: during net $ withBoth holder \wire from -> do
        Wire.close wire
        current <- Map.lookup from <$> Ref.read net.links
        when (map _.id current == Just id) do
          Ref.modify_ (Map.delete from) net.links
          net.handlers.onLeave from
          hurry net
    }
  Ref.write (Just wire) holder
  pure { wire, peer, isOpen }
  where
  withBoth holder effect = do
    wire <- Ref.read holder
    from <- Ref.read peer
    for_ ({ wire: _, from: _ } <$> wire <*> from) \found -> effect found.wire found.from

linked :: Net -> String -> Link -> Effect Unit
linked net peer link = do
  links <- Ref.read net.links
  case Map.lookup peer links of
    Just current
      | current.id < link.id -> Wire.close link.wire
      | otherwise -> do
          keep links
          Wire.close current.wire
    Nothing
      | Map.size links >= capacity - 1 -> do
          Wire.send net.handlers.refusal link.wire
          launchAff_ do
            delay (Milliseconds 1000.0)
            liftEffect (Wire.close link.wire)
      | otherwise -> do
          keep links
          net.handlers.onJoin peer
  where
  keep links = do
    Ref.write (Map.insert peer link links) net.links
    Ref.modify_ (Map.delete peer) net.blocked
    tellBlocked net
    Ref.read net.outgoing >>= flip Wire.feed link.wire
