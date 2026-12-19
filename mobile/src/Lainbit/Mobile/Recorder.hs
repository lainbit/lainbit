module Lainbit.Mobile.Recorder
  ( operate
  , rolling
  , ceased
  , hushed
  , listened
  ) where

import Control.Monad (when)
import Data.Map.Strict qualified as Map
import Data.Maybe (isNothing)
import Data.Text (Text)
import Data.Time.Clock (UTCTime, getCurrentTime)
import Lainbit.Mobile.Album (homeOf)
import Lainbit.Mobile.Footsteps (keepSounds)
import Lainbit.Mobile.Model (Model (..))
import Lainbit.Mobile.Tape
import Lainbit.Store (Media (Sounds), isSaved)
import Native.Runtime (Device (cease, dictate, hear, tune), Tune (..))

operate :: Device -> Step -> Model -> IO Model
operate device step model = case step of
  Cease -> ceased device model
  Retake source -> case model.store of
    Nothing -> pure model
    Just store -> ceased device model >>= rolling device source (homeOf Sounds store source)
  Discard _ _ source
    | ((.source) <$> tape.recording) == Just source -> ceased device model
    | otherwise -> hushed device model
  PlayOrRest source -> do
    listening <- loaded source
    let isMoving = not (any (.isMoving) listening)
    device.tune (if isMoving then Roll tape.speed else Stay)
    pure (listeningTo ((\now -> now {isMoving}) <$> listening) model)
  Quicken -> do
    let speed = quickened tape.speed
    when (any (.isMoving) tape.listening) (device.tune (Roll speed))
    pure model {tape = tape {speed}}
  Seek source at -> do
    listening <- loaded source
    device.tune (Jump at)
    pure (listeningTo ((\now -> now {at}) <$> listening) model)
  Allowed isAllowed -> case tape.recording of
    Just taken
      | isNothing taken.since ->
          if isAllowed
            then rolling device taken.source taken.path model
            else pure model {tape = tape {recording = Nothing, refused = Just taken.source}}
    _ -> pure model
  Hush -> ceased device model >>= hushed device
  where
    tape = model.tape
    loaded source
      | ((.source) <$> tape.listening) == Just source = pure tape.listening
      | otherwise = case Map.lookup source tape.sounds of
          Nothing -> pure Nothing
          Just sound -> do
            device.tune (Load sound.path)
            pure (Just Listening {source, at = 0, isMoving = False})

rolling :: Device -> Text -> FilePath -> Model -> IO Model
rolling device source path model = do
  calm <- hushed device model
  hasBegun <- device.dictate path
  now <- getCurrentTime
  let waiting = Take {source, path, since = Nothing, passed = 0}
      taken = if hasBegun then begun now waiting else waiting
  pure calm {tape = calm.tape {recording = Just taken, refused = Nothing}}

ceased :: Device -> Model -> IO Model
ceased device model = case model.tape.recording of
  Nothing -> pure model
  Just taken -> do
    device.cease
    now <- getCurrentTime
    isKept <- isSaved taken.path
    let tape = model.tape {recording = Nothing}
        sound = Sound {path = taken.path, seconds = (timed now taken).passed}
    if isKept
      then keepSounds model {tape = tape {sounds = Map.insert taken.source sound tape.sounds}}
      else pure model {tape = tape {refused = Just taken.source}}

hushed :: Device -> Model -> IO Model
hushed device model = do
  when (any (.isMoving) model.tape.listening) (device.tune Stay)
  pure (listeningTo Nothing model)

listeningTo :: Maybe Listening -> Model -> Model
listeningTo listening model = model {tape = model.tape {listening}}

listened :: Device -> UTCTime -> Tape -> IO Tape
listened device now tape = do
  listening <- case tape.listening of
    Just playing | playing.isMoving -> Just . (`heardAt` playing) <$> device.hear
    still -> pure still
  pure tape {recording = timed now <$> tape.recording, listening}
