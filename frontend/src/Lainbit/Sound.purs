module Lainbit.Sound
  ( Sound
  , State(..)
  , fromText
  , toText
  , freshSource
  , record
  , stop
  , look
  , hearKept
  ) where

import Prelude

import Control.Alternative (guard)
import Data.Either (Either(..))
import Data.Foldable (for_)
import Data.Map (Map)
import Data.Map as Map
import Data.Maybe (Maybe(..), fromMaybe, isJust)
import Data.String (Pattern(..), stripPrefix)
import Effect (Effect)
import Effect.Aff (Aff, attempt)
import Effect.Class (liftEffect)
import Effect.Ref (Ref)
import Effect.Ref as Ref
import Effect.Unsafe (unsafePerformEffect)
import Lainbit.Dom.Cache as Cache
import Lainbit.Dom.Microphone (Recording)
import Lainbit.Dom.Microphone as Microphone
import Lainbit.Global (now, stamp)
import Lainbit.Picture as Picture
import Web.File.Blob as Blob
import Web.File.Url (createObjectURL)

type Sound = { source :: String, caption :: String }

data State
  = Asking
  | Recording Number
  | Saving
  | Ready { url :: String, isKept :: Boolean }
  | Refused
  | Gone

derive instance Eq State

type Active = { source :: String, recording :: Recording }

type Listeners = { next :: Int, effects :: Map Int { source :: String, effect :: State -> Effect Unit } }

fromText :: String -> Maybe Sound
fromText text = do
  found <- Picture.fromText text
  guard (isJust (stripPrefix (Pattern prefix) found.source))
  pure found

toText :: Sound -> String
toText = Picture.toText

prefix :: String
prefix = "sound:"

freshSource :: Effect String
freshSource = (prefix <> _) <$> stamp 4

shelf :: String
shelf = "lainbit-sounds"

addressOf :: String -> String
addressOf source = "/sounds/" <> fromMaybe source (stripPrefix (Pattern prefix) source)

states :: Ref (Map String State)
states = unsafePerformEffect (Ref.new Map.empty)

active :: Ref (Maybe Active)
active = unsafePerformEffect (Ref.new Nothing)

listeners :: Ref Listeners
listeners = unsafePerformEffect (Ref.new { next: 0, effects: Map.empty })

become :: String -> State -> Effect Unit
become source state = do
  Ref.modify_ (Map.insert source state) states
  { effects } <- Ref.read listeners
  for_ effects \listener -> when (listener.source == source) (listener.effect state)

record :: String -> Aff Boolean
record source = do
  liftEffect do
    Ref.read active >>= \current -> for_ current (stop <<< _.source)
    become source Asking
  opened <- attempt Microphone.open
  case opened of
    Left _ -> refused
    Right recording -> do
      isWanted <- liftEffect ((_ == Just Asking) <<< Map.lookup source <$> Ref.read states)
      if isWanted then listen recording
      else liftEffect (Microphone.stop recording) *> refused
  where
  refused = liftEffect (become source Refused) $> false

  listen recording = do
    liftEffect do
      Ref.write (Just { source, recording }) active
      now >>= become source <<< Recording
    blob <- Microphone.finished recording
    liftEffect do
      Ref.modify_ (\current -> if map _.source current == Just source then Nothing else current) active
      become source Saving
    if Blob.size blob == 0.0 then refused
    else do
      isKept <- Cache.keep shelf (addressOf source) blob
      liftEffect do
        url <- createObjectURL blob
        become source (Ready { url, isKept })
      pure true

stop :: String -> Effect Unit
stop source = do
  state <- Map.lookup source <$> Ref.read states
  when (state == Just Asking) (become source Refused)
  current <- Ref.read active
  for_ current \{ source: recorded, recording } -> when (recorded == source) (Microphone.stop recording)

look :: String -> Aff State
look source = do
  known <- liftEffect (Map.lookup source <$> Ref.read states)
  case known of
    Just state -> pure state
    Nothing -> do
      found <- attempt (Cache.match shelf (addressOf source))
      case found of
        Right (Just blob) -> liftEffect do
          url <- createObjectURL blob
          let state = Ready { url, isKept: true }
          Ref.modify_ (Map.insert source state) states
          pure state
        _ -> pure Gone

hearKept :: String -> (State -> Effect Unit) -> Effect (Effect Unit)
hearKept source effect = do
  { next } <- Ref.modify (\current -> current { next = current.next + 1, effects = Map.insert current.next { source, effect } current.effects }) listeners
  pure (Ref.modify_ (\current -> current { effects = Map.delete (next - 1) current.effects }) listeners)
