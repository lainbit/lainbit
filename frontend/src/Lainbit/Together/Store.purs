module Lainbit.Together.Store
  ( Device(..)
  , Heard
  , Live
  , Outcome(..)
  , Session
  , Tape
  , change
  , current
  , edit
  , listen
  , live
  , now
  , refused
  , revise
  , share
  , tell
  , withLive
  ) where

import Prelude

import Data.DateTime.Instant (fromDateTime, unInstant)
import Data.Foldable (for_, sequence_, traverse_)
import Data.Map (Map)
import Data.Map as Map
import Data.Maybe (Maybe(..))
import Data.Newtype (unwrap)
import Data.Set (Set)
import Effect (Effect)
import Effect.Now (nowDateTime)
import Effect.Ref (Ref)
import Effect.Ref as Ref
import Effect.Timer (IntervalId)
import Effect.Unsafe (unsafePerformEffect)
import Lainbit.Together.Media (Incoming, Recorder, Stream)
import Lainbit.Together.Mesh (Door, Mesh)
import Lainbit.Together.Room (Room)
import Lainbit.Together.Room as Room

type Session =
  { code :: String
  , room :: Room
  , door :: Door
  , inReach :: Boolean
  , isBlocked :: Boolean
  , pictures :: Map String Stream
  , faces :: Map String Stream
  , speaking :: Set String
  , isVoiceDenied :: Boolean
  , isCameraDenied :: Boolean
  }

data Device = Microphone | Camera | Display

derive instance Eq Device

derive instance Ord Device

type Heard = { incoming :: Incoming, hush :: Effect Unit }

type Tape = { recorder :: Recorder, own :: Maybe Stream }

type Live =
  { session :: Session
  , mesh :: Maybe Mesh
  , pulse :: IntervalId
  , unhook :: Effect Unit
  , voice :: Maybe Stream
  , hushVoice :: Effect Unit
  , screen :: Maybe Stream
  , camera :: Maybe Stream
  , heard :: Map String Heard
  , tape :: Maybe Tape
  , asking :: Set Device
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

withLive :: (Live -> Effect Unit) -> Effect Unit
withLive effect = Ref.read live >>= traverse_ effect

revise :: (Session -> Session) -> Effect Unit
revise next = edit (\found -> found { session = next found.session }) *> tell

edit :: (Live -> Live) -> Effect Unit
edit = flip Ref.modify_ live <<< map

change :: (Room -> Room) -> Effect Unit
change next = revise \session -> session { room = Room.settle (next session.room) }

share :: (Room -> Room) -> Effect Unit
share next = do
  change next
  withLive \{ session, mesh } -> do
    moment <- now
    for_ mesh \found -> found.broadcast (Room.encode (Room.snapshot moment session.room))

now :: Effect Number
now = nowDateTime <#> \at -> unwrap (unInstant (fromDateTime at))
