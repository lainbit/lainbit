module Lainbit.Mobile.Tape
  ( Tape (..)
  , Sound (..)
  , Take (..)
  , Listening (..)
  , Step (..)
  , State (..)
  , silent
  , stateOf
  , isRecording
  , isRolling
  , begun
  , timed
  , heardAt
  , quickened
  ) where

import Control.Applicative ((<|>))
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe, isJust)
import Data.Text (Text)
import Data.Time.Clock (UTCTime, diffUTCTime)
import Lainbit.Notes (PageName)

data Tape = Tape
  { sounds :: Map Text Sound
  , recording :: Maybe Take
  , refused :: Maybe Text
  , listening :: Maybe Listening
  , speed :: Double
  }
  deriving stock (Show, Eq)

data Sound = Sound
  { path :: FilePath
  , seconds :: Double
  }
  deriving stock (Show, Eq)

data Take = Take
  { source :: Text
  , path :: FilePath
  , since :: Maybe UTCTime
  , passed :: Double
  }
  deriving stock (Show, Eq)

data Listening = Listening
  { source :: Text
  , at :: Double
  , isMoving :: Bool
  }
  deriving stock (Show, Eq)

data Step
  = Cease
  | Retake Text
  | Discard PageName Int Text
  | PlayOrRest Text
  | Quicken
  | Seek Text Double
  | Allowed Bool
  | Hush
  deriving stock (Show, Eq)

data State
  = Asking
  | Recording Double
  | Ready Listening Double
  | Refused
  | Gone
  deriving stock (Show, Eq)

silent :: Map Text Sound -> Tape
silent sounds =
  Tape
    { sounds
    , recording = Nothing
    , refused = Nothing
    , listening = Nothing
    , speed = 1
    }

stateOf :: Text -> Tape -> State
stateOf source tape = fromMaybe Gone (taking <|> refusing <|> ready)
  where
    taking = case tape.recording of
      Just now | now.source == source -> Just (maybe Asking (const (Recording now.passed)) now.since)
      _ -> Nothing
    refusing = if tape.refused == Just source then Just Refused else Nothing
    ready = do
      sound <- Map.lookup source tape.sounds
      pure (Ready playing sound.seconds)
    playing = case tape.listening of
      Just now | now.source == source -> now
      _ -> Listening {source, at = 0, isMoving = False}

isRecording, isRolling :: Tape -> Bool
isRecording tape = isJust (tape.recording >>= (.since))
isRolling tape = isRecording tape || maybe False (.isMoving) tape.listening

begun :: UTCTime -> Take -> Take
begun now taken = taken {since = Just now, passed = 0}

timed :: UTCTime -> Take -> Take
timed now taken = case taken.since of
  Nothing -> taken
  Just since -> taken {passed = realToFrac (diffUTCTime now since)}

heardAt :: (Bool, Double) -> Listening -> Listening
heardAt (isMoving, at) listening = listening {at, isMoving}

quickened :: Double -> Double
quickened speed = if speed >= 2 then 1 else speed + 0.5
