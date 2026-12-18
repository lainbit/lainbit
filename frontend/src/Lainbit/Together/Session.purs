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
  , toggleRecording
  , toggleScreen
  , toggleVoice
  ) where

import Prelude

import Data.Array as Array
import Data.DateTime.Instant (fromDateTime, unInstant)
import Data.Either (Either(..))
import Data.Foldable (any, for_, sequence_, traverse_)
import Data.JSDate as JSDate
import Data.Map (Map)
import Data.Map as Map
import Data.Maybe (Maybe(..), fromMaybe, isJust, maybe)
import Data.Newtype (unwrap)
import Data.Nullable (toNullable)
import Data.String as String
import Effect (Effect)
import Effect.Aff (Aff, attempt, launchAff_)
import Effect.Class (liftEffect)
import Effect.Now (nowDateTime)
import Effect.Random (randomInt)
import Effect.Ref (Ref)
import Effect.Ref as Ref
import Effect.Timer (IntervalId, clearInterval, setInterval)
import Effect.Unsafe (unsafePerformEffect)
import Lainbit.Dom.Event (onWindow)
import Lainbit.Dom.Files (download)
import Lainbit.Dom.Sound (chime)
import Lainbit.Storage (Key)
import Lainbit.Storage as Storage
import Lainbit.Together.Cipher (randomCode)
import Lainbit.Together.Media (Incoming, Recorder, Stream)
import Lainbit.Together.Media as Media
import Lainbit.Together.Mesh (Mesh)
import Lainbit.Together.Mesh as Mesh
import Lainbit.Together.Room (Kind(..), Message(..), Pace, Person, Phase, Room)
import Lainbit.Together.Room as Room
import Web.File.Blob as Blob
import Web.HTML (window)
import Web.HTML.Window (sessionStorage)
import Web.Storage.Storage as Web

type Session = { code :: String, room :: Room, inReach :: Boolean, pictures :: Map String Stream, isVoiceDenied :: Boolean }

type Heard = { incoming :: Incoming, hush :: Effect Unit }

type Tape = { recorder :: Recorder, own :: Maybe Stream }

type Live =
  { session :: Session
  , mesh :: Maybe Mesh
  , pulse :: IntervalId
  , unhook :: Effect Unit
  , voice :: Maybe Stream
  , screen :: Maybe Stream
  , heard :: Map String Heard
  , tape :: Maybe Tape
  , isAsking :: Boolean
  }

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
    Ref.write (Just { session: { code, room: Room.fresh { self, name, tone, since }, inReach: false, pictures: Map.empty, isVoiceDenied: false }, mesh: Nothing, pulse, unhook, voice: Nothing, screen: Nothing, heard: Map.empty, tape: Nothing, isAsking: false }) live
    tell
    pure self
  mesh <- Mesh.join { code, self } (handlers self)
  liftEffect do
    found <- Ref.read live
    case found of
      Just now' | now'.session.room.self == self -> do
        Ref.write (Just now' { mesh = Just mesh }) live
        spread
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
      withLive \{ heard } -> for_ (Map.lookup peer heard) _.hush
      edit \found -> found { heard = Map.delete peer found.heard, session = found.session { pictures = Map.delete peer found.session.pictures } }
      change (Room.part peer)
  , onMedia: \peer incoming -> mine do
      withLive \{ heard } -> for_ (Map.lookup peer heard) _.hush
      hushVoice <- Media.play incoming.voice
      hushSound <- Media.play incoming.sound
      edit \found -> found
        { heard = Map.insert peer { incoming, hush: hushVoice *> hushSound } found.heard
        , session = found.session { pictures = Map.insert peer incoming.picture found.session.pictures }
        }
      remix
      tell
  , onReach: \inReach -> mine do
      edit \found -> found { session = found.session { inReach = inReach } }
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
  for_ found \{ mesh, pulse, unhook, voice, screen, heard, tape } -> do
    Ref.write Nothing live
    traverse_ save tape
    traverse_ Media.stop voice
    traverse_ Media.stop screen
    traverse_ _.hush heard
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

edit :: (Live -> Live) -> Effect Unit
edit = flip Ref.modify_ live <<< map

spread :: Effect Unit
spread = do
  withLive \{ mesh, voice, screen } -> for_ mesh \found -> found.feed { voice: toNullable voice, screen: toNullable screen }
  remix

remix :: Effect Unit
remix = withLive \found -> for_ found.tape \{ recorder } -> Media.mix (sounds found) recorder

sounds :: Live -> Array Stream
sounds { voice, screen, heard } = Array.catMaybes [ voice, screen ] <> Array.concatMap (\{ incoming } -> [ incoming.voice, incoming.sound ]) (Array.fromFoldable heard)

setLive :: (Room.Live -> Room.Live) -> Effect Unit
setLive next = share \room -> room { me = room.me { live = next room.me.live } }

ask :: Aff Stream -> Effect Unit -> (Stream -> Effect Unit) -> Effect Unit
ask request onRefused onGranted = withLive \{ session, isAsking } -> unless isAsking do
  edit _ { isAsking = true }
  launchAff_ do
    answer <- attempt request
    liftEffect do
      isHere <- maybe false (\found -> found.session.room.self == session.room.self) <$> Ref.read live
      when isHere (edit _ { isAsking = false })
      case answer of
        Right stream | isHere -> onGranted stream
        Right stream -> Media.stop stream
        Left _ -> when isHere onRefused

toggleVoice :: Effect Unit
toggleVoice = withLive \{ voice } -> case voice of
  Just stream -> do
    Media.stop stream
    edit _ { voice = Nothing }
    spread
    setLive _ { voice = false }
  Nothing -> ask Media.askVoice (deny true) \stream -> do
    edit _ { voice = Just stream }
    deny false
    spread
    setLive _ { voice = true }
  where
  deny isVoiceDenied = edit (\found -> found { session = found.session { isVoiceDenied = isVoiceDenied } }) *> tell

toggleScreen :: Effect Unit
toggleScreen = withLive \{ screen } -> case screen of
  Just _ -> hideScreen
  Nothing -> ask Media.askScreen (pure unit) \stream -> do
    edit _ { screen = Just stream }
    Media.onEnded stream hideScreen
    spread
    setLive _ { screen = true }

hideScreen :: Effect Unit
hideScreen = withLive \{ screen } -> for_ screen \stream -> do
  Media.stop stream
  edit _ { screen = Nothing }
  spread
  setLive _ { screen = false }

toggleRecording :: Effect Unit
toggleRecording = withLive \found -> case found.tape, pictureIn found of
  Just _, _ -> endRecording
  Nothing, Just picture -> begin [ picture ] Nothing
  Nothing, Nothing
    | Media.canCapture -> ask Media.askScreen (pure unit) \stream -> do
        Media.onEnded stream endRecording
        begin [ stream ] (Just stream)
    | otherwise -> begin [] Nothing
  where
  pictureIn { session, screen } = Room.presenter session.room >>= \{ id } ->
    if id == session.room.self then Media.pictureOf <$> screen else Map.lookup id session.pictures

  begin pictures own = do
    setLive _ { recording = true }
    withLive \found -> do
      recorder <- Media.record pictures (sounds found <> Array.fromFoldable own)
      edit _ { tape = Just { recorder, own } }

endRecording :: Effect Unit
endRecording = withLive \{ tape } -> for_ tape \found -> do
  edit _ { tape = Nothing }
  save found
  setLive _ { recording = false }

save :: Tape -> Effect Unit
save { recorder, own } = launchAff_ do
  blob <- Media.finish recorder
  liftEffect do
    traverse_ Media.stop own
    day <- String.take 10 <$> (JSDate.now >>= JSDate.toISOString)
    download ("lainbit-" <> day <> extension (Blob.type_ blob)) blob
  where
  extension kind = case unwrap <$> kind of
    Just "video/mp4" -> ".mp4"
    Just "audio/mp4" -> ".m4a"
    _ -> ".webm"

withLive :: (Live -> Effect Unit) -> Effect Unit
withLive effect = Ref.read live >>= traverse_ effect

change :: (Room -> Room) -> Effect Unit
change next = do
  edit \found -> found { session = found.session { room = Room.settle (next found.session.room) } }
  tell

share :: (Room -> Room) -> Effect Unit
share next = do
  change next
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
