module Lainbit.Mobile.Reckoning
  ( Reckoning (..)
  , Stage (..)
  , Step (..)
  , unpracticed
  , stepped
  , ticked
  , stopped
  , poolOf
  , leftOn
  ) where

import Data.Map.Strict qualified as Map
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Time.Calendar (Day)
import Data.Time.Clock (UTCTime, diffUTCTime)
import Data.Time.Clock.POSIX (utcTimeToPOSIXSeconds)
import Lainbit.Facts (Fact)
import Lainbit.Facts hiding (Fact (..))
import Lainbit.Round

data Reckoning = Reckoning
  { progress :: Progress
  , operation :: Operation
  , rows :: Rows
  , days :: Set Day
  , stage :: Stage
  , elapsed :: Int
  }

data Stage = Choosing | Answering Round | Finished [Result] Bool
  deriving stock (Show, Eq)

data Step
  = Training Operation
  | Toggling Int
  | EveryRow
  | Begin
  | BeginToday
  | Enter Text
  | Leave
  deriving stock (Show, Eq)

unpracticed :: Reckoning
unpracticed =
  Reckoning
    { progress = Map.empty
    , operation = Multiply
    , rows = Map.empty
    , days = Set.empty
    , stage = Choosing
    , elapsed = 0
    }

poolOf :: Reckoning -> [Fact]
poolOf now = factsOf now.operation (chosenRows now.operation now.rows)

leftOn :: Day -> Reckoning -> Int
leftOn today now = length (dueFacts today now.progress) + length (freshFacts today now.progress (poolOf now))

stopped :: Reckoning -> Reckoning
stopped now = now {stage = Choosing}

ticked :: UTCTime -> Reckoning -> Reckoning
ticked now model = case model.stage of
  Answering round' -> model {elapsed = max 0 (round (1000 * diffUTCTime now round'.started))}
  _ -> model

stepped :: UTCTime -> Day -> Step -> Reckoning -> Reckoning
stepped now today step model = case step of
  Training operation -> model {operation}
  Toggling row -> model {rows = toggledRow model.operation row model.rows}
  EveryRow -> model {rows = Map.insert model.operation (rowsOf model.operation) model.rows}
  Begin -> maybe model playing (free desk model.progress)
  BeginToday -> maybe model playing (daily desk model.progress)
  Leave -> stopped model
  Enter content -> case model.stage of
    Answering round' -> case entered desk content round' model.progress of
      (Going next, progress) -> (playing next) {progress}
      (Over done, progress) ->
        model
          { progress
          , stage = Finished done.results (isDaily done)
          , days = if isDaily done then Set.insert today model.days else model.days
          }
    _ -> model
  where
    playing round' = ticked now model {stage = Answering round'}
    desk = Desk {now, today, seed, pool = poolOf model}
    seed = floor (1000 * utcTimeToPOSIXSeconds now) `mod` 2147483647
