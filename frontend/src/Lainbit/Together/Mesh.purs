module Lainbit.Together.Mesh (Door, Guest, Handlers, Mesh, capacity, join) where

import Prelude hiding (join)

import Control.Parallel (parTraverse)
import Data.Array as Array
import Data.Either (Either(..))
import Data.Foldable (all, any, for_, traverse_)
import Data.FoldableWithIndex (foldMapWithIndex, forWithIndex_)
import Data.Int (toNumber)
import Data.Map (Map)
import Data.Map as Map
import Data.Maybe (Maybe(..), isNothing, maybe)
import Data.Nullable (null)
import Data.Set (Set)
import Data.Set as Set
import Data.String as String
import Effect (Effect)
import Effect.Aff (Aff, Milliseconds(..), attempt, delay, joinFiber, launchAff, launchAff_)
import Effect.Class (liftEffect)
import Effect.Ref (Ref)
import Effect.Ref as Ref
import Lainbit.Together.Cipher as Cipher
import Lainbit.Together.Media (Incoming, Outgoing)
import Lainbit.Together.Pass (Pass, Vow(..))
import Lainbit.Together.Pass as Pass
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
  , admit :: String -> Effect Unit
  , dismiss :: String -> Effect Unit
  , leave :: Effect Unit
  }

type Guest = { id :: String, name :: String, tone :: String }

type Door = { isInside :: Boolean, hasHost :: Boolean, guests :: Array Guest }

type Handlers =
  { refusal :: String
  , onDoor :: Door -> Effect Unit
  , onJoin :: String -> Effect Unit
  , onText :: String -> String -> Effect Unit
  , onMedia :: String -> Incoming -> Effect Unit
  , onLeave :: String -> Effect Unit
  , onReach :: Boolean -> Effect Unit
  , onBlocked :: Boolean -> Effect Unit
  }

type Queue = Ref { isBusy :: Boolean, acts :: Array (Aff Unit) }

type Attempt =
  { id :: String
  , wire :: Wire
  , peer :: Ref (Maybe String)
  , isOpen :: Ref Boolean
  , key :: Ref (Maybe String)
  , isShown :: Ref Boolean
  , media :: Ref (Maybe Incoming)
  , queue :: Queue
  }

type Link = { attempt :: Attempt, key :: String, name :: String, tone :: String, isMember :: Boolean }

type Line = { tracker :: String, socket :: Socket, isLive :: Ref Boolean }

type Net =
  { place :: Place
  , secret :: Cipher.Key
  , handlers :: Handlers
  , isOver :: Ref Boolean
  , waiting :: Ref (Map String Attempt)
  , links :: Ref (Map String Link)
  , joined :: Ref (Set String)
  , dismissed :: Ref (Set String)
  , pass :: Ref Pass
  , card :: { name :: String, tone :: String }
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

join :: { pass :: Pass, self :: String, name :: String, tone :: String } -> Handlers -> Aff Mesh
join { pass: first, self, name, tone } handlers = do
  swarm <- String.take 20 <$> Cipher.fingerprint ("lainbit:room:" <> first.code)
  secret <- Cipher.key ("lainbit:key:" <> first.code)
  relays <- Relay.relays
  liftEffect do
    isOver <- Ref.new false
    waiting <- Ref.new Map.empty
    links <- Ref.new Map.empty
    joined <- Ref.new Set.empty
    dismissed <- Ref.new Set.empty
    pass <- Ref.new first
    lines <- Ref.new Map.empty
    outgoing <- Ref.new { voice: null, screen: null, camera: null }
    blocked <- Ref.new Map.empty
    isHurrying <- Ref.new false
    let net = { place: { swarm, self }, secret, handlers, isOver, waiting, links, joined, dismissed, pass, card: { name, tone }, lines, outgoing, relays, blocked, isHurrying }
    for_ trackers \tracker -> dial net tracker 0
    pure
      { send: \peer text -> Map.lookup peer <$> company net >>= traverse_ (Wire.send text <<< _.attempt.wire)
      , broadcast: \text -> company net >>= traverse_ (Wire.send text <<< _.attempt.wire)
      , feed: \streams -> do
          Ref.write streams outgoing
          company net >>= traverse_ (Wire.feed streams <<< _.attempt.wire)
      , admit: admit net
      , dismiss: \peer -> do
          found <- Map.lookup peer <$> Ref.read links
          for_ found \{ key } -> Ref.modify_ (Set.insert key) dismissed
          tellDoor net
      , leave: do
          Ref.write true isOver
          Ref.read lines >>= traverse_ (Socket.close <<< _.socket)
          Ref.read waiting >>= traverse_ (Wire.close <<< _.wire)
          Ref.read links >>= traverse_ (Wire.close <<< _.attempt.wire)
      }

company :: Net -> Effect (Map String Link)
company net = do
  joined <- Ref.read net.joined
  Map.filterKeys (flip Set.member joined) <$> Ref.read net.links

isFull :: Net -> Effect Boolean
isFull net = Ref.read net.joined <#> \joined -> Set.size joined >= capacity - 1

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
  hasEveryone <- liftEffect (isFull net)
  if hasEveryone then pure [] else Array.catMaybes <$> parTraverse (const (prepare net)) (Array.range 1 amount)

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
  key <- Ref.new Nothing
  isShown <- Ref.new false
  media <- Ref.new Nothing
  queue <- Ref.new { isBusy: false, acts: [] }
  holder <- Ref.new Nothing
  wire <- Wire.create finders net.relays
    { onOpen: do
        Ref.write true isOpen
        during net $ withBoth holder \attempt from -> do
          enqueue queue (introduce net attempt)
          launchAff_ do
            delay (Milliseconds 15000.0)
            proven <- liftEffect (Ref.read key)
            when (isNothing proven) (liftEffect (Wire.close attempt.wire *> lost net attempt from))
    , onText: \text -> during net $ withBoth holder \attempt from ->
        enqueue queue (listen net attempt from text)
    , onMedia: \incoming -> during net $ withBoth holder \attempt from -> do
        Ref.write (Just incoming) media
        current <- Map.lookup from <$> company net
        when (map _.attempt.id current == Just attempt.id) (net.handlers.onMedia from incoming)
    , onClose: during net $ withBoth holder \attempt from -> do
        Wire.close attempt.wire
        lost net attempt from
    }
  let made = { id, wire, peer, isOpen, key, isShown, media, queue }
  Ref.write (Just made) holder
  pure made
  where
  withBoth holder effect = do
    attempt <- Ref.read holder
    from <- Ref.read peer
    for_ ({ attempt: _, from: _ } <$> attempt <*> from) \found -> effect found.attempt found.from

enqueue :: Queue -> Aff Unit -> Effect Unit
enqueue queue act = do
  { isBusy } <- Ref.read queue
  if isBusy then Ref.modify_ (\now -> now { acts = Array.snoc now.acts act }) queue
  else do
    Ref.modify_ _ { isBusy = true } queue
    launchAff_ (drain act)
  where
  drain current = do
    _ <- attempt current
    rest <- liftEffect (Array.uncons <<< _.acts <$> Ref.read queue)
    case rest of
      Just { head, tail } -> do
        liftEffect (Ref.modify_ _ { acts = tail } queue)
        drain head
      Nothing -> liftEffect (Ref.modify_ _ { isBusy = false } queue)

introduce :: Net -> Attempt -> Aff Unit
introduce net one = do
  prints <- liftEffect (Wire.prints one.wire)
  pass <- liftEffect (Ref.read net.pass)
  for_ prints \found -> do
    proof <- Pass.prove found net.card pass
    liftEffect do
      Wire.send (Pass.encode (Shown proof)) one.wire
      Ref.write (Pass.isInside pass) one.isShown

listen :: Net -> Attempt -> String -> String -> Aff Unit
listen net one from text = case Pass.decode text of
  Just (Shown proof) -> do
    before <- liftEffect (Ref.read one.key)
    when (all (_ == proof.key) before) (examine net one from proof)
  Just (Granted chain) -> do
    pass <- liftEffect (Ref.read net.pass)
    unless (Pass.isInside pass) do
      Pass.accepted chain pass >>= traverse_ \next -> do
        liftEffect do
          Ref.write next net.pass
          during net (tellDoor net)
        settle net one from
        links <- liftEffect (Ref.read net.links)
        liftEffect $ forWithIndex_ links \peer { attempt: other } ->
          when (other.id /= one.id) (enqueue other.queue (settle net other peer))
  Nothing -> liftEffect $ during net do
    key <- Ref.read one.key
    current <- Map.lookup from <$> Ref.read net.links
    hasJoined <- Set.member from <$> Ref.read net.joined
    for_ current \link -> when (Just link.key == key && link.isMember && (hasJoined || text == net.handlers.refusal))
      (net.handlers.onText from text)

examine :: Net -> Attempt -> String -> Pass.Proof -> Aff Unit
examine net one from proof = do
  { code } <- liftEffect (Ref.read net.pass)
  prints <- liftEffect (Wire.prints one.wire)
  isReal <- maybe (pure false) (\found -> Pass.proves code found proof) prints
  isMember <- if Pass.isGuarded code then Pass.vouches code proof.key proof.chain else pure true
  if not isReal then liftEffect (Wire.close one.wire)
  else do
    liftEffect $ during net do
      Ref.write (Just proof.key) one.key
      seat net from { attempt: one, key: proof.key, name: String.take 24 (String.trim proof.name), tone: proof.tone, isMember }
    settle net one from

seat :: Net -> String -> Link -> Effect Unit
seat net peer link = do
  links <- Ref.read net.links
  hasEveryone <- isFull net
  case Map.lookup peer links of
    Just current
      | current.key == link.key -> do
          let both = link { isMember = current.isMember || link.isMember }
          if current.attempt.id <= link.attempt.id then do
            keep links both { attempt = current.attempt }
            when (current.attempt.id /= link.attempt.id) (closeSoon link.attempt.wire)
          else do
            keep links both
            hasJoined <- Set.member peer <$> Ref.read net.joined
            when hasJoined (connect net peer link.attempt)
            closeSoon current.attempt.wire
      | link.isMember && not current.isMember -> do
          keep links link
          Wire.close current.attempt.wire
      | otherwise -> Wire.close link.attempt.wire
    Nothing
      | hasEveryone -> refuse net link.attempt
      | not link.isMember && Map.size (Map.filter (not <<< _.isMember) links) >= capacity -> Wire.close link.attempt.wire
      | otherwise -> keep links link
  where
  keep links next = do
    Ref.write (Map.insert peer next links) net.links
    Ref.modify_ (Map.delete peer) net.blocked
    tellBlocked net
    tellDoor net

settle :: Net -> Attempt -> String -> Aff Unit
settle net one peer = do
  isInside <- liftEffect (Pass.isInside <$> Ref.read net.pass)
  isShown <- liftEffect (Ref.read one.isShown)
  when (isInside && not isShown) (introduce net one)
  when isInside (liftEffect (during net (welcome net peer)))

welcome :: Net -> String -> Effect Unit
welcome net peer = do
  found <- Map.lookup peer <$> Ref.read net.links
  hasJoined <- Set.member peer <$> Ref.read net.joined
  hasEveryone <- isFull net
  for_ found \{ attempt: one, isMember } -> do
    isShown <- Ref.read one.isShown
    when (isMember && isShown && not hasJoined)
      if hasEveryone then do
        Ref.modify_ (Map.delete peer) net.links
        refuse net one
        tellDoor net
      else do
        Ref.modify_ (Set.insert peer) net.joined
        tellDoor net
        net.handlers.onJoin peer
        connect net peer one

connect :: Net -> String -> Attempt -> Effect Unit
connect net peer one = do
  Ref.read net.outgoing >>= flip Wire.feed one.wire
  Ref.read one.media >>= traverse_ (net.handlers.onMedia peer)

admit :: Net -> String -> Effect Unit
admit net peer = do
  found <- Map.lookup peer <$> Ref.read net.links
  for_ found \link -> enqueue link.attempt.queue do
    pass <- liftEffect (Ref.read net.pass)
    hasEveryone <- liftEffect (isFull net)
    when (Pass.isInside pass && not hasEveryone) do
      chain <- Pass.admit link.key pass
      liftEffect $ during net do
        Wire.send (Pass.encode (Granted chain)) link.attempt.wire
        Ref.modify_ (Map.update (\now -> Just (if now.key == link.key then now { isMember = true } else now)) peer) net.links
        welcome net peer

refuse :: Net -> Attempt -> Effect Unit
refuse net one = do
  Wire.send net.handlers.refusal one.wire
  closeSoon one.wire

closeSoon :: Wire -> Effect Unit
closeSoon wire = launchAff_ do
  delay (Milliseconds 2000.0)
  liftEffect (Wire.close wire)

lost :: Net -> Attempt -> String -> Effect Unit
lost net one peer = during net do
  current <- Map.lookup peer <$> Ref.read net.links
  when (map _.attempt.id current == Just one.id) do
    hasJoined <- Set.member peer <$> Ref.read net.joined
    Ref.modify_ (Map.delete peer) net.links
    Ref.modify_ (Set.delete peer) net.joined
    when hasJoined (net.handlers.onLeave peer)
    tellDoor net
    hurry net

tellDoor :: Net -> Effect Unit
tellDoor net = do
  isInside <- Pass.isInside <$> Ref.read net.pass
  dismissed <- Ref.read net.dismissed
  links <- Ref.read net.links
  let
    outside = Map.filter (\{ key, isMember } -> not isMember && not (Set.member key dismissed)) links
    guests = foldMapWithIndex (\id { name, tone } -> [ { id, name, tone } ]) outside
  net.handlers.onDoor { isInside, hasHost: any _.isMember links, guests: if isInside then guests else [] }
