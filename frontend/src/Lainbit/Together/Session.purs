module Lainbit.Together.Session
  ( Outcome(..)
  , Session
  , current
  , enter
  , leave
  , listen
  , loadSelf
  , remembered
  , wave
  , quit
  , now
  , pick
  , place
  , restart
  , reveal
  , say
  , setDoing
  , toggle
  ) where

import Prelude

import Data.Array as Array
import Data.DateTime.Instant (fromDateTime, unInstant)
import Data.Foldable (any, for_, sequence_, traverse_)
import Data.Map (Map)
import Data.Map as Map
import Data.Maybe (Maybe(..), fromMaybe, isJust, maybe)
import Data.Newtype (unwrap)
import Effect (Effect)
import Effect.Aff (Aff)
import Effect.Class (liftEffect)
import Effect.Now (nowDateTime)
import Effect.Random (randomInt)
import Effect.Ref (Ref)
import Effect.Ref as Ref
import Effect.Timer (IntervalId, clearInterval, setInterval)
import Effect.Unsafe (unsafePerformEffect)
import Lainbit.Dom.Event (onWindow)
import Lainbit.Dom.Sound (chime)
import Lainbit.Storage (Key)
import Lainbit.Storage as Storage
import Lainbit.Together.Cipher (randomCode)
import Lainbit.Together.Mesh (Mesh)
import Lainbit.Together.Mesh as Mesh
import Lainbit.Together.Room (Kind(..), Message(..), Pace, Person, Phase, Room)
import Lainbit.Together.Room as Room
import Web.HTML (window)
import Web.HTML.Window (sessionStorage)
import Web.Storage.Storage as Web

type Session = { code :: String, room :: Room, inReach :: Boolean }

type Live = { session :: Session, mesh :: Maybe Mesh, pulse :: IntervalId, unhook :: Effect Unit }

data Outcome = Outside | Inside Session | Refused String

live :: Ref (Maybe Live)
live = unsafePerformEffect (Ref.new Nothing)

refused :: Ref (Maybe String)
refused = unsafePerformEffect (Ref.new Nothing)

listeners :: Ref { next :: Int, effects :: Map Int (Effect Unit) }
listeners = unsafePerformEffect (Ref.new { next: 0, effects: Map.empty })

current :: Effect Outcome
current = do
  found <- Ref.read live
  full <- Ref.read refused
  pure case found, full of
    Just { session }, _ -> Inside session
    Nothing, Just code -> Refused code
    Nothing, Nothing -> Outside

listen :: Effect Unit -> Effect (Effect Unit)
listen effect = do
  { next } <- Ref.read listeners
  Ref.modify_ (\all -> { next: next + 1, effects: Map.insert next effect all.effects }) listeners
  pure (Ref.modify_ (\all -> all { effects = Map.delete next all.effects }) listeners)

tell :: Effect Unit
tell = Ref.read listeners >>= _.effects >>> sequence_

enter :: String -> { name :: String, tone :: String } -> Aff Unit
enter code { name, tone } = do
  self <- liftEffect do
    leave
    Storage.write selfKey { name, tone }
    remember (Just code)
    self <- randomCode 20
    since <- now
    pulse <- setInterval 1000 tick
    unhook <- onWindow "pagehide" (const leave)
    Ref.write (Just { session: { code, room: Room.fresh { self, name, tone, since }, inReach: false }, mesh: Nothing, pulse, unhook }) live
    tell
    pure self
  mesh <- Mesh.join { code, self } (handlers self)
  liftEffect do
    found <- Ref.read live
    case found of
      Just now' | now'.session.room.self == self -> Ref.write (Just now' { mesh = Just mesh }) live
      _ -> mesh.leave

handlers :: String -> Mesh.Handlers
handlers self =
  { refusal: Room.encode Full
  , onJoin: \peer -> mine do
      change (Room.meet peer)
      withLive \{ session, mesh } -> do
        moment <- now
        for_ mesh \found -> found.send peer (Room.encode (Room.snapshot moment session.room))
  , onLeave: \peer -> mine $ withLive \{ session } -> do
      for_ (Array.find (\person -> person.id == peer) (Room.present session.room)) (note Departed)
      change (Room.part peer)
  , onReach: \inReach -> mine do
      Ref.modify_ (map \found -> found { session = found.session { inReach = inReach } }) live
      tell
  , onText: \peer text -> mine (traverse_ (receive peer) (Room.decode text))
  }
  where
  mine effect = withLive \{ session } -> when (session.room.self == self) effect

receive :: String -> Message -> Effect Unit
receive peer = case _ of
  Present state -> do
    moment <- now
    withLive \{ session: before } -> do
      let wasHere = Array.any (\person -> person.id == peer) (Room.present before.room)
      change (Room.adopt moment peer state)
      withLive \{ session } -> do
        unless (wasHere || moment - before.room.since < 8000.0)
          (for_ (Array.find (\person -> person.id == peer) (Room.present session.room)) (note Arrived))
        for_ (Room.recolour session.room) (share <<< const)
  Said text -> withLive \{ session } ->
    for_ (Array.find (\person -> person.id == peer) (Room.present session.room)) \person ->
      when (text /= "") do
        at <- now
        change (Room.say { from: peer, name: person.card.name, tone: person.card.tone, text, kind: Spoken, at })
  Waved -> change (Room.wave peer)
  Full -> withLive \{ session } -> when (Array.null (Room.present session.room)) do
    quit
    Ref.write (Just session.code) refused
    tell

leave :: Effect Unit
leave = do
  Ref.write Nothing refused
  found <- Ref.read live
  for_ found \{ mesh, pulse, unhook } -> do
    Ref.write Nothing live
    clearInterval pulse
    unhook
    traverse_ _.leave mesh
    tell

quit :: Effect Unit
quit = remember Nothing *> leave

note :: Kind -> Person -> Effect Unit
note kind { id, card } = do
  at <- now
  change (Room.say { from: id, name: card.name, tone: card.tone, text: "", kind, at })

wave :: Effect Unit
wave = withLive \{ session, mesh } -> do
  change (Room.wave session.room.self)
  for_ mesh \found -> found.broadcast (Room.encode Waved)

withLive :: (Live -> Effect Unit) -> Effect Unit
withLive effect = Ref.read live >>= traverse_ effect

change :: (Room -> Room) -> Effect Unit
change edit = do
  Ref.modify_ (map \found -> found { session = found.session { room = Room.settle (edit found.session.room) } }) live
  tell

share :: (Room -> Room) -> Effect Unit
share edit = do
  change edit
  withLive \{ session, mesh } -> do
    moment <- now
    for_ mesh \found -> found.broadcast (Room.encode (Room.snapshot moment session.room))

tick :: Effect Unit
tick = withLive \{ session } -> do
  moment <- now
  let isFresh = any (\line -> moment - line.at < 15000.0) (Array.last session.room.talk)
  case Room.advance moment session.room.clock of
    Just clock -> change _ { clock = clock } *> chime
    Nothing -> when (isFresh || isJust session.room.clock.until) tell

setDoing :: String -> Effect Unit
setDoing doing = share \room -> room { me = room.me { doing = Room.tidy 80 doing } }

toggle :: Effect Unit
toggle = now >>= share <<< Room.toggle

restart :: Phase -> Pace -> Effect Unit
restart phase pace = share (Room.restart phase pace)

say :: String -> Effect Unit
say text = withLive \{ session, mesh } -> do
  let said = Room.tidy 500 text
  when (said /= "") do
    at <- now
    change (Room.say { from: session.room.self, name: session.room.me.name, tone: session.room.me.tone, text: said, kind: Spoken, at })
    for_ mesh \found -> found.broadcast (Room.encode (Said said))

place :: { file :: String, question :: String } -> Effect Unit
place { file, question } = share \room -> room
  { sheet = Just { stamp: Room.next room.self (maybeStamp room), file, question, shown: false }
  , me = room.me { pick = Nothing }
  }
  where
  maybeStamp room = fromMaybe { count: 0, by: "" } (_.stamp <$> room.sheet)

pick :: String -> Effect Unit
pick letter = share \room -> case room.sheet of
  Just sheet -> room { me = room.me { pick = Just { question: sheet.question, letter } } }
  Nothing -> room

reveal :: Effect Unit
reveal = share \room -> room { sheet = room.sheet <#> \sheet -> sheet { stamp = Room.next room.self sheet.stamp, shown = true } }

loadSelf :: Effect { name :: String, tone :: String }
loadSelf = Storage.read selfKey >>= case _ of
  Just self | Array.elem self.tone Room.tones -> pure self
  _ -> do
    at <- randomInt 0 (Array.length Room.tones - 1)
    pure { name: "", tone: fromMaybe "green" (Array.index Room.tones at) }

selfKey :: Key { name :: String, tone :: String }
selfKey = Storage.key "lainbit.together"

remembered :: Effect (Maybe String)
remembered = window >>= sessionStorage >>= Web.getItem roomKey

remember :: Maybe String -> Effect Unit
remember code = do
  storage <- window >>= sessionStorage
  maybe (Web.removeItem roomKey storage) (\found -> Web.setItem roomKey found storage) code

roomKey :: String
roomKey = "lainbit.together.room"

now :: Effect Number
now = nowDateTime <#> \at -> unwrap (unInstant (fromDateTime at))
