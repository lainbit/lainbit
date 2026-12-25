module Lainbit.Srs
  ( Grade (..)
  , CardState (..)
  , review
  , isDue
  , overdue
  , chanceOn
  ) where

import Control.Applicative ((<|>))
import Data.Aeson (FromJSON (..), Object, ToJSON (..), object, withObject, (.!=), (.:), (.:?), (.=))
import Data.Aeson.Types (Parser)
import Data.Ord (clamp)
import Data.Time.Calendar (Day, addDays, diffDays)
import GHC.Generics (Generic)

data Grade = Again | Hard | Good | Easy
  deriving stock (Show, Eq, Ord, Enum, Bounded, Generic)
  deriving anyclass (ToJSON, FromJSON)

data CardState = CardState
  { stability :: Double
  , difficulty :: Double
  , lapses :: Int
  , seen :: Maybe Day
  , due :: Day
  , born :: Maybe Day
  }
  deriving stock (Show, Read, Eq)

instance ToJSON CardState where
  toJSON card =
    object
      [ "stability" .= card.stability
      , "difficulty" .= card.difficulty
      , "lapses" .= card.lapses
      , "last" .= card.seen
      , "due" .= card.due
      , "born" .= card.born
      ]

instance FromJSON CardState where
  parseJSON = withObject "CardState" $ \saved -> current saved <|> fromEase saved

current :: Object -> Parser CardState
current saved =
  CardState
    <$> saved .: "stability"
    <*> saved .: "difficulty"
    <*> saved .:? "lapses" .!= 0
    <*> saved .:? "last"
    <*> saved .: "due"
    <*> saved .:? "born"

fromEase :: Object -> Parser CardState
fromEase saved = do
  ease <- saved .: "ease"
  interval <- saved .: "interval"
  due <- saved .: "due"
  let seen = Just (addDays (negate (fromIntegral (interval :: Int))) due)
  pure
    CardState
      { stability = max 0.5 (fromIntegral interval)
      , difficulty = clamp (1, 10) (5 + (2.5 - ease) / 1.2 * 4)
      , lapses = 0
      , seen
      , due
      , born = seen
      }

isDue :: Day -> CardState -> Bool
isDue today card = card.due <= today

overdue :: Day -> CardState -> Double
overdue today card = fromIntegral (elapsedBy today card) / card.stability

chanceOn :: Day -> CardState -> Maybe Double
chanceOn today card = recall (max 0 (elapsedBy today card)) card.stability <$ card.seen

elapsedBy :: Day -> CardState -> Int
elapsedBy today card = maybe 0 (fromIntegral . diffDays today) card.seen

review :: Day -> Grade -> Maybe CardState -> CardState
review today grade before =
  (after grade)
    { seen = Just today
    , due = addDays (fromIntegral days) today
    , born = (before >>= (.born)) <|> Just today
    }
  where
    after chosen = maybe (firstState today chosen) (nextState today chosen) before
    waitFor chosen = clamp (1, longestWait) (nearest (after chosen).stability)
    hard = waitFor Hard
    good = max hard (waitFor Good)
    days = case grade of
      Again -> 0
      Hard -> hard
      Good -> good
      Easy -> max (min longestWait (good + 1)) (waitFor Easy)

longestWait :: Int
longestWait = 3650

nearest :: Double -> Int
nearest amount = floor (amount + 0.5)

firstState :: Day -> Grade -> CardState
firstState today grade =
  CardState
    { stability = case grade of
        Again -> 0.40255
        Hard -> 1.18385
        Good -> 3.173
        Easy -> 15.69105
    , difficulty = firstDifficulty grade
    , lapses = 0
    , seen = Nothing
    , due = today
    , born = Nothing
    }

nextState :: Day -> Grade -> CardState -> CardState
nextState today grade card =
  card
    { stability = max 0.1 strengthened
    , difficulty = nextDifficulty grade card.difficulty
    , lapses = if grade == Again && elapsed > 0 then card.lapses + 1 else card.lapses
    }
  where
    elapsed = max 0 (elapsedBy today card)
    chance = recall elapsed card.stability
    strengthened
      | elapsed == 0 = card.stability * exp (0.51655 * (score grade - 3 + 0.6621))
      | grade == Again = forgotten chance card
      | otherwise = remembered grade chance card

recall :: Int -> Double -> Double
recall elapsed stability = (1 + 19 / 81 * fromIntegral elapsed / stability) ** (-0.5)

remembered :: Grade -> Double -> CardState -> Double
remembered grade chance card = card.stability * (1 + growth * bonus)
  where
    growth =
      exp 1.54575
        * (11 - card.difficulty)
        * card.stability ** (-0.1192)
        * (exp (1.01925 * (1 - chance)) - 1)
    bonus = case grade of
      Hard -> 0.2315
      Easy -> 2.9898
      _ -> 1

forgotten :: Double -> CardState -> Double
forgotten chance card =
  min
    card.stability
    ( 1.9395
        * card.difficulty ** (-0.11)
        * ((card.stability + 1) ** 0.29605 - 1)
        * exp (2.2698 * (1 - chance))
    )

firstDifficulty :: Grade -> Double
firstDifficulty grade = clamp (1, 10) (7.1949 - exp (0.5345 * (score grade - 1)) + 1)

nextDifficulty :: Grade -> Double -> Double
nextDifficulty grade difficulty = clamp (1, 10) (0.0046 * firstDifficulty Easy + 0.9954 * moved)
  where
    moved = difficulty - 1.4604 * (score grade - 3) * (10 - difficulty) / 9

score :: Grade -> Double
score = fromIntegral . (+ 1) . fromEnum
