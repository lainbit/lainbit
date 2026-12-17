module Lainbit.Srs
  ( Grade (..)
  , CardState (..)
  , newCard
  , review
  , isDue
  ) where

import Data.Aeson (FromJSON, ToJSON)
import Data.Time.Calendar (Day, addDays)
import GHC.Generics (Generic)

data Grade = Again | Hard | Good | Easy
  deriving stock (Show, Eq, Ord, Enum, Bounded, Generic)
  deriving anyclass (ToJSON, FromJSON)

data CardState = CardState
  { ease :: Double
  , interval :: Int
  , streak :: Int
  , due :: Day
  }
  deriving stock (Show, Eq, Generic)
  deriving anyclass (ToJSON, FromJSON)

newCard :: Day -> CardState
newCard today = CardState {ease = 2.5, interval = 0, streak = 0, due = today}

isDue :: Day -> CardState -> Bool
isDue today card = card.due <= today

review :: Day -> Grade -> CardState -> CardState
review today grade card = case grade of
  Again -> CardState {ease = easeBy (-0.2), interval = 0, streak = 0, due = today}
  Hard -> success (-0.15) 1 3 1.2
  Good -> success 0 1 6 card.ease
  Easy -> success 0.15 3 8 (card.ease * 1.3)
  where
    easeBy delta = max 1.3 (card.ease + delta)

    success :: Double -> Int -> Int -> Double -> CardState
    success delta firstStep secondStep factor =
      let target = case card.streak of
            0 -> firstStep
            1 -> secondStep
            _ -> round (fromIntegral card.interval * factor)
          days = min maxInterval (max (card.interval + 1) target)
       in CardState
            { ease = easeBy delta
            , interval = days
            , streak = card.streak + 1
            , due = addDays (fromIntegral days) today
            }

    maxInterval = 3650
