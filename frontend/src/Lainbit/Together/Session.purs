module Lainbit.Together.Session
  ( admit
  , begin
  , dismiss
  , enter
  , entitle
  , finish
  , handIn
  , leave
  , loadSelf
  , mark
  , open
  , pick
  , place
  , quit
  , remembered
  , restart
  , reveal
  , say
  , setDoing
  , toggle
  , wave
  ) where

import Prelude

import Data.Array as Array
import Data.Foldable (any, for_, traverse_)
import Data.Map as Map
import Data.Maybe (Maybe(..), fromMaybe, isJust, isNothing, maybe)
import Data.Set as Set
import Effect (Effect)
import Effect.Aff (Aff)
import Effect.Class (liftEffect)
import Effect.Random (randomInt)
import Effect.Ref as Ref
import Effect.Timer (clearInterval, setInterval)
import Lainbit.Dom.Event (onWindow)
import Lainbit.Dom.Sound (chime)
import Lainbit.Storage (Key)
import Lainbit.Storage as Storage
import Lainbit.Together.Cipher (randomCode)
import Lainbit.Together.Mesh as Mesh
import Lainbit.Together.Pass (Pass)
import Lainbit.Together.Pass as Pass
import Lainbit.Together.Room (Kind(..), Message(..), Pace, Person, Phase, Table(..))
import Lainbit.Together.Room as Room
import Lainbit.Together.Rooms as Rooms
import Lainbit.Together.Stage as Stage
import Lainbit.Together.Store (change, live, now, refused, revise, share, tell, withLive)
import Web.HTML (window)
import Web.HTML.Window (sessionStorage)
import Web.Storage.Storage as Web

enter :: String -> { name :: String, tone :: String } -> Aff Unit
enter code who = Pass.recall code >>= flip open who

open :: Pass -> { name :: String, tone :: String } -> Aff Unit
open pass@{ code } { name, tone } = do
  self <- liftEffect do
    leave
    Storage.write selfKey { name, tone }
    remember (Just code)
    self <- randomCode 20
    since <- now
    saved <- Rooms.revisit code
    pulse <- setInterval 1000 tick
    unhook <- onWindow "pagehide" (const leave)
    Ref.write (Just { session: { code, room: (Room.fresh { self, name, tone, since }) { title = saved >>= _.title }, door: { isInside: Pass.isInside pass, hasHost: false, guests: [] }, inReach: false, isBlocked: false, pictures: Map.empty, faces: Map.empty, speaking: Set.empty, isVoiceDenied: false, isCameraDenied: false }, mesh: Nothing, pulse, unhook, voice: Nothing, hushVoice: pure unit, screen: Nothing, camera: Nothing, heard: Map.empty, tape: Nothing, asking: Set.empty }) live
    tell
    pure self
  mesh <- Mesh.join { pass, self, name, tone } (handlers self)
  liftEffect do
    found <- Ref.read live
    case found of
      Just now' | now'.session.room.self == self -> do
        Ref.write (Just now' { mesh = Just mesh }) live
        Stage.spread
      _ -> mesh.leave

handlers :: String -> Mesh.Handlers
handlers self =
  { refusal: Room.encode Full
  , onDoor: \told -> mine $ withLive \{ session: before } -> do
      let door = told { guests = map known told.guests }
      when (before.door /= door) do
        moment <- now
        revise \session -> session { door = door, room = if door.isInside && not before.door.isInside then session.room { since = moment } else session.room }
        unless (Array.null (Array.difference door.guests before.door.guests)) chime
  , onJoin: \peer -> mine do
      change (Room.meet peer)
      withLive \{ session, mesh } -> do
        moment <- now
        for_ mesh \found -> found.send peer (Room.encode (Room.snapshot moment session.room))
  , onLeave: \peer -> mine $ withLive \{ session } -> do
      for_ (Array.find (\person -> person.id == peer) (Room.present session.room)) (note Departed)
      Stage.deafen peer
      change (Room.part peer)
  , onMedia: \peer incoming -> mine (Stage.hear peer incoming)
  , onReach: \inReach -> mine (revise _ { inReach = inReach })
  , onBlocked: \isBlocked -> mine (withLive \{ session } -> when (session.isBlocked /= isBlocked) (revise _ { isBlocked = isBlocked }))
  , onText: \peer text -> mine (traverse_ (receive peer) (Room.decode text))
  }
  where
  known guest = guest { tone = if Array.elem guest.tone Room.tones then guest.tone else "blue" }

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
        regainMarks
        keepRoom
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
  for_ found \was@{ mesh, pulse, unhook } -> do
    Ref.write Nothing live
    Stage.close was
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

admit :: String -> Effect Unit
admit guest = withLive \{ mesh } -> for_ mesh \found -> found.admit guest

dismiss :: String -> Effect Unit
dismiss guest = withLive \{ mesh } -> for_ mesh \found -> found.dismiss guest

wave :: Effect Unit
wave = withLive \{ session, mesh } -> do
  change (Room.wave session.room.self)
  for_ mesh \found -> found.broadcast (Room.encode Waved)

tick :: Effect Unit
tick = withLive \{ session } -> do
  moment <- now
  let isFresh = any (\line -> moment - line.at < 15000.0) (Array.last session.room.talk)
  case Room.advance moment session.room.clock of
    Just clock -> change _ { clock = clock } *> chime
    Nothing -> when (isFresh || isJust session.room.clock.until) tell
  for_ (Room.expire moment session.room) \_ -> do
    change \room -> fromMaybe room (Room.expire moment room)
    chime

setDoing :: String -> Effect Unit
setDoing doing = share \room -> room { me = room.me { doing = Room.tidy 80 doing } }

entitle :: String -> Effect Unit
entitle text = share (Room.entitle text) *> keepRoom

keepRoom :: Effect Unit
keepRoom = withLive \{ session: { code, room } } -> Rooms.keep code room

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
  { sheet = Just { stamp: Room.nextTable room, file, question, shown: false }
  , me = room.me { pick = Nothing }
  }

begin :: { topic :: String, items :: Array Room.Item, minutes :: Int } -> Effect Unit
begin plan = now >>= \moment -> share (Room.begin moment plan)

mark :: Int -> String -> Effect Unit
mark index letter = share (Room.mark index letter) *> keepMarks

handIn :: Effect Unit
handIn = share Room.handIn *> keepMarks

finish :: Effect Unit
finish = share \room -> Room.finish room.self room

keepMarks :: Effect Unit
keepMarks = withLive \{ session: { room } } -> for_ room.me.marks (Storage.write marksKey)

regainMarks :: Effect Unit
regainMarks = withLive \{ session: { room } } -> case Room.table room of
  Many round | isNothing (Room.marksIn round room.me) -> do
    saved <- Storage.read marksKey
    for_ saved \marks -> when (marks.round == round.id) (share \found -> found { me = found.me { marks = Just marks } })
  _ -> pure unit

marksKey :: Key Room.Marks
marksKey = Storage.key "lainbit.together.marks"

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
