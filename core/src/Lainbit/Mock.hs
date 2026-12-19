module Lainbit.Mock
  ( Mock (..)
  , Part (..)
  , Taken (..)
  , Sitting (..)
  , noted
  , blankParts
  , isCountable
  , hitsOf
  , totalOf
  , percentOf
  , averageOf
  , meanOf
  , latest
  , weakArea
  , picking
  , flagging
  ) where

import Data.Aeson (FromJSON, ToJSON)
import Data.List (sortOn)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (listToMaybe, maybeToList)
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Time.Calendar (Day)
import GHC.Generics (Generic)
import Lainbit.Board
import Lainbit.Paper

data Part = Part
  { area :: Maybe Area
  , right :: Int
  , total :: Int
  }
  deriving stock (Show, Eq, Generic)
  deriving anyclass (ToJSON, FromJSON)

data Taken = Taken
  { year :: Int
  , areas :: [Area]
  , language :: Maybe Language
  , chosen :: Map Text Int
  }
  deriving stock (Show, Eq, Generic)
  deriving anyclass (ToJSON, FromJSON)

data Mock = Mock
  { number :: Int
  , day :: Day
  , board :: Board
  , name :: Text
  , parts :: [Part]
  , essay :: Maybe Int
  , scores :: Map Area Int
  , taken :: Maybe Taken
  }
  deriving stock (Show, Eq, Generic)
  deriving anyclass (ToJSON, FromJSON)

data Sitting = Sitting
  { board :: Board
  , paper :: Taken
  , flagged :: Set Text
  , at :: Int
  }
  deriving stock (Show, Eq, Generic)
  deriving anyclass (ToJSON, FromJSON)

noted :: Day -> Board -> Text -> [Part] -> [Mock] -> Mock
noted day board name parts mocks =
  Mock
    { number = 1 + maximum (0 : map (.number) mocks)
    , day
    , board
    , name
    , parts
    , essay = Nothing
    , scores = Map.empty
    , taken = Nothing
    }

blankParts :: Board -> [Mock] -> [Part]
blankParts board mocks
  | board == Inep = [Part {area = Just area, right = 0, total = 45} | area <- [minBound .. maxBound]]
  | otherwise = [Part {area = Nothing, right = 0, total = maybe 0 totalOf before}]
  where
    before = latest (filter ((== board) . (.board)) mocks)

latest :: [Mock] -> Maybe Mock
latest mocks = case sortOn (.day) mocks of
  [] -> Nothing
  sorted -> Just (last sorted)

isCountable :: [Part] -> Bool
isCountable parts = any ((> 0) . (.right)) parts && all fits parts
  where
    fits part = part.total > 0 && part.right <= part.total

hitsOf, totalOf :: Mock -> Int
hitsOf mock = sum (map (.right) mock.parts)
totalOf mock = sum (map (.total) mock.parts)

percentOf :: Mock -> Int
percentOf mock
  | totalOf mock == 0 = 0
  | otherwise = round (100 * fromIntegral (hitsOf mock) / fromIntegral (totalOf mock) :: Double)

averageOf :: Mock -> Maybe Int
averageOf mock
  | Map.size mock.scores < length [minBound .. maxBound :: Area] = Nothing
  | otherwise = meanOf mock

meanOf :: Mock -> Maybe Int
meanOf mock
  | Map.null mock.scores = Nothing
  | otherwise = Just (sum values `div` length values)
  where
    values = Map.elems mock.scores <> maybeToList mock.essay

weakArea :: [Mock] -> Maybe Area
weakArea mocks = do
  mock <- latest [one | one <- mocks, one.board == Inep, hitsOf one > 0]
  low <- listToMaybe (sortOn (.right) mock.parts)
  if low.right * length mock.parts * 10 < hitsOf mock * 9 then low.area else Nothing

picking :: Text -> Int -> Sitting -> Sitting
picking code option sitting = sitting {paper = changed sitting.paper}
  where
    changed paper = paper {chosen = Map.alter toggled code paper.chosen}
    toggled now = if now == Just option then Nothing else Just option

flagging :: Text -> Sitting -> Sitting
flagging code sitting
  | code `Set.member` sitting.flagged = sitting {flagged = Set.delete code sitting.flagged}
  | otherwise = sitting {flagged = Set.insert code sitting.flagged}
