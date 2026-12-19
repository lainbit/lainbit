module Lainbit.Mobile.Theater
  ( Theater (..)
  , Step (..)
  , seated
  , following
  , placed
  , isRolling
  , hasFailed
  ) where

import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Native.View (Playback (..))

data Theater = Theater
  { seconds :: Int
  , start :: Int
  , attempt :: Int
  , phase :: Playback
  }
  deriving stock (Show, Eq)

data Step
  = Reach Int Playback
  | PlayPause
  | Rewind
  | Retry
  deriving stock (Show, Eq)

seated :: Int -> Theater
seated start = Theater {seconds = start, start, attempt = 0, phase = Waiting}

following :: Int -> Playback -> Theater -> Theater
following seconds phase theater
  | phase `elem` [Playing, Paused, Ended] = theater {seconds, phase}
  | otherwise = theater {phase}

placed :: Text -> Theater -> Map Text Int -> Map Text Int
placed address theater
  | theater.phase == Ended || theater.seconds == 0 = Map.delete address
  | otherwise = Map.insert address theater.seconds

isRolling, hasFailed :: Theater -> Bool
isRolling theater = theater.phase `elem` [Playing, Buffering]
hasFailed theater = theater.phase `elem` [Stuck, Blocked]
