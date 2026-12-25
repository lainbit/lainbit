module Lainbit.Memory
  ( Deck (..)
  , deckOf
  ) where

import Data.List (partition)
import Data.Map.Strict qualified as Map
import Data.Maybe (mapMaybe)
import Data.Time.Calendar (Day, diffDays)
import Lainbit.Notes (Card (..), Page, allCards)
import Lainbit.Progress (Progress (..))
import Lainbit.Srs (CardState (..), chanceOn)

data Deck = Deck
  { total :: Int
  , unseen :: Int
  , young :: Int
  , mature :: Int
  , retention :: Maybe Int
  , lapses :: Int
  , forecast :: [Int]
  }
  deriving stock (Show, Eq)

deckOf :: Day -> Progress -> [Page] -> Deck
deckOf today progress pages =
  Deck
    { total = length alive
    , unseen = length alive - length known
    , young = length settling
    , mature = length firm
    , retention =
        if null chances then Nothing else Just (round (100 * sum chances / fromIntegral (length chances)))
    , lapses = sum (map (.lapses) known)
    , forecast = [length (filter (== offset) waits) | offset <- [0 .. forecastDays - 1]]
    }
  where
    alive = allCards pages
    known = mapMaybe (\card -> Map.lookup card.cardId progress.cards) alive
    (firm, settling) = partition ((>= matureDays) . (.stability)) known
    chances = mapMaybe (chanceOn today) known
    waits = [max 0 (fromInteger (diffDays card.due today)) | card <- known]

matureDays :: Double
matureDays = 21

forecastDays :: Int
forecastDays = 14
