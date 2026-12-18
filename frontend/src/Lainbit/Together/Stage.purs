module Lainbit.Together.Stage (close, deafen, hear, spread, toggleCamera, toggleRecording, toggleScreen, toggleVoice) where

import Prelude

import Data.Array as Array
import Data.Either (Either(..))
import Data.Foldable (for_, traverse_)
import Data.JSDate as JSDate
import Data.Map as Map
import Data.Maybe (Maybe(..), maybe)
import Data.Newtype (unwrap)
import Data.Nullable (toNullable)
import Data.Set as Set
import Data.String as String
import Effect (Effect)
import Effect.Aff (Aff, attempt, launchAff_)
import Effect.Class (liftEffect)
import Effect.Exception (try)
import Effect.Ref as Ref
import Lainbit.Dom.Files (download)
import Lainbit.Together.Media (Incoming, Stream)
import Lainbit.Together.Media as Media
import Lainbit.Together.Room as Room
import Lainbit.Together.Store (Device(..), Live, Tape, edit, live, revise, share, withLive)
import Web.File.Blob as Blob

spread :: Effect Unit
spread = do
  withLive \{ mesh, voice, screen, camera } -> for_ mesh \found -> found.feed { voice: toNullable voice, screen: toNullable screen, camera: toNullable camera }
  remix

remix :: Effect Unit
remix = withLive \found -> for_ found.tape \{ recorder } -> Media.mix (sounds found) recorder

sounds :: Live -> Array Stream
sounds { voice, screen, heard } = Array.catMaybes [ voice, screen ] <> Array.concatMap (\{ incoming } -> [ incoming.voice, incoming.sound ]) (Array.fromFoldable heard)

setLive :: (Room.Live -> Room.Live) -> Effect Unit
setLive next = share \room -> room { me = room.me { live = next room.me.live } }

ask :: Device -> Aff Stream -> Effect Unit -> (Stream -> Effect Unit) -> Effect Unit
ask device request onRefused onGranted = withLive \{ session, asking } -> unless (Set.member device asking) do
  edit (\found -> found { asking = Set.insert device found.asking })
  launchAff_ do
    answer <- attempt request
    liftEffect do
      isHere <- maybe false (\found -> found.session.room.self == session.room.self) <$> Ref.read live
      when isHere (edit (\found -> found { asking = Set.delete device found.asking }))
      case answer of
        Right stream | isHere -> onGranted stream
        Right stream -> Media.stop stream
        Left _ -> when isHere onRefused

toggleVoice :: Effect Unit
toggleVoice = withLive \{ voice } -> case voice of
  Just _ -> closeVoice
  Nothing -> ask Microphone Media.askVoice (deny true) \stream -> do
    hushVoice <- withSelf stream
    edit _ { voice = Just stream, hushVoice = hushVoice }
    deny false
    Media.onEnded stream closeVoice
    spread
    setLive _ { voice = true }
  where
  deny isVoiceDenied = revise _ { isVoiceDenied = isVoiceDenied }

  withSelf stream = Ref.read live >>= case _ of
    Just { session } -> Media.watch stream (mark session.room.self)
    Nothing -> pure (pure unit)

closeVoice :: Effect Unit
closeVoice = withLive \{ session, voice, hushVoice } -> for_ voice \stream -> do
  hushVoice
  Media.stop stream
  edit _ { voice = Nothing, hushVoice = pure unit }
  mark session.room.self false
  spread
  setLive _ { voice = false }

mark :: String -> Boolean -> Effect Unit
mark id isSpeaking = withLive \{ session } ->
  when (Set.member id session.speaking /= isSpeaking)
    (revise _ { speaking = (if isSpeaking then Set.insert else Set.delete) id session.speaking })

hear :: String -> Incoming -> Effect Unit
hear peer incoming = do
  deafen peer
  hushVoice <- Media.play incoming.voice
  hushSound <- Media.play incoming.sound
  unwatch <- Media.watch incoming.voice (mark peer)
  edit \found -> found { heard = Map.insert peer { incoming, hush: hushVoice *> hushSound *> unwatch } found.heard }
  remix
  revise \session -> session { pictures = Map.insert peer incoming.picture session.pictures, faces = Map.insert peer incoming.camera session.faces }

deafen :: String -> Effect Unit
deafen peer = do
  withLive \{ heard } -> for_ (Map.lookup peer heard) _.hush
  edit \found -> found { heard = Map.delete peer found.heard }
  revise \session -> session { pictures = Map.delete peer session.pictures, faces = Map.delete peer session.faces, speaking = Set.delete peer session.speaking }

close :: Live -> Effect Unit
close { voice, hushVoice, screen, camera, heard, tape } = do
  traverse_ save tape
  hushVoice
  traverse_ Media.stop voice
  traverse_ Media.stop screen
  traverse_ Media.stop camera
  traverse_ _.hush heard

toggleCamera :: Effect Unit
toggleCamera = withLive \{ camera } -> case camera of
  Just _ -> closeCamera
  Nothing -> ask Camera Media.askCamera (deny true) \stream -> do
    edit _ { camera = Just stream }
    withLive \{ session: { room } } -> revise \session -> session { faces = Map.insert room.self stream session.faces, isCameraDenied = false }
    Media.onEnded stream closeCamera
    spread
    setLive _ { camera = Just true }
  where
  deny isCameraDenied = revise _ { isCameraDenied = isCameraDenied }

closeCamera :: Effect Unit
closeCamera = withLive \{ session: { room }, camera } -> for_ camera \stream -> do
  Media.stop stream
  edit _ { camera = Nothing }
  spread
  setLive _ { camera = Just false }
  revise \session -> session { faces = Map.delete room.self session.faces }

toggleScreen :: Effect Unit
toggleScreen = withLive \{ screen } -> case screen of
  Just _ -> hideScreen
  Nothing -> ask Display Media.askScreen (pure unit) \stream -> do
    edit _ { screen = Just stream }
    withLive \{ session: { room } } -> revise \session -> session { pictures = Map.insert room.self (Media.pictureOf stream) session.pictures }
    Media.onEnded stream hideScreen
    spread
    setLive _ { screen = true }

hideScreen :: Effect Unit
hideScreen = withLive \{ session: { room }, screen } -> for_ screen \stream -> do
  Media.stop stream
  edit _ { screen = Nothing }
  revise \session -> session { pictures = Map.delete room.self session.pictures }
  spread
  setLive _ { screen = false }

toggleRecording :: Effect Unit
toggleRecording = withLive \found -> case found.tape, pictureIn found of
  Just _, _ -> endRecording
  Nothing, Just picture -> begin [ picture ] Nothing
  Nothing, Nothing
    | Media.canCapture -> ask Display Media.askScreen (pure unit) \stream -> do
        Media.onEnded stream endRecording
        begin [ stream ] (Just stream)
    | otherwise -> begin [] Nothing
  where
  pictureIn { session } = Room.presenter session.room >>= \{ id } -> Map.lookup id session.pictures

  begin pictures own = do
    setLive _ { recording = true }
    withLive \found -> try (Media.record pictures (sounds found <> Array.fromFoldable own)) >>= case _ of
      Right recorder -> edit _ { tape = Just { recorder, own } }
      Left _ -> do
        traverse_ Media.stop own
        setLive _ { recording = false }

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
