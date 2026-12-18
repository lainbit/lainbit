module Lainbit.Mobile.Clock
  ( Clock (..)
  , set
  , toggled
  , ticked
  , isRunning
  , isOver
  , remaining
  ) where

import Data.Maybe (isJust)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Time.Clock (UTCTime, addUTCTime, diffUTCTime)

data Clock place = Clock
  { name :: Text
  , place :: place
  , left :: Int
  , ends :: Maybe UTCTime
  }
  deriving stock (Show, Read, Eq)

set :: Text -> place -> Int -> UTCTime -> Clock place
set name place minutes now = toggled now Clock {name, place, left = minutes * 60, ends = Nothing}

toggled :: UTCTime -> Clock place -> Clock place
toggled now clock
  | isRunning clock = (ticked now clock) {ends = Nothing}
  | otherwise = clock {ends = Just (addUTCTime (fromIntegral clock.left) now)}

ticked :: UTCTime -> Clock place -> Clock place
ticked now clock = case clock.ends of
  Nothing -> clock
  Just end
    | left == 0 -> clock {left, ends = Nothing}
    | otherwise -> clock {left}
    where
      left = max 0 (ceiling (diffUTCTime end now))

isRunning, isOver :: Clock place -> Bool
isRunning = isJust . (.ends)
isOver clock = clock.left == 0

remaining :: Clock place -> Text
remaining clock = shown minutes <> ":" <> T.justifyRight 2 '0' (shown seconds)
  where
    (minutes, seconds) = clock.left `divMod` 60
    shown = T.pack . show
