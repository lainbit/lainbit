module Lainbit.Sisu
  ( Table (..)
  , College (..)
  , Offer (..)
  , Opening (..)
  , Idea (..)
  , Catalogue (..)
  , Choices (..)
  , Verdict (..)
  , unchosen
  , latestScores
  , catalogued
  , wordsOf
  , matching
  , weighted
  , misses
  , gapOf
  , isWithin
  , verdictOf
  , decimal
  ) where

import Control.Applicative ((<|>))
import Data.Aeson (FromJSON, ToJSON)
import Data.List (sortOn)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe)
import Data.Ord (Down (..))
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import GHC.Generics (Generic)
import Lainbit.Board (Board (Inep))
import Lainbit.Essay (Essay (..), gradeOf)
import Lainbit.Mock (Mock (..))
import Lainbit.Paper (Area)
import Lainbit.Search (simplify)

data Table = Table
  { edition :: Text
  , source :: Text
  , cutoffKind :: Text
  , colleges :: [College]
  , offers :: [Offer]
  }
  deriving stock (Show, Eq, Generic)
  deriving anyclass (FromJSON)

data College = College
  { short :: Text
  , name :: Text
  , state :: Text
  }
  deriving stock (Show, Eq, Generic)
  deriving anyclass (FromJSON)

data Offer = Offer
  { college :: Int
  , campus :: Text
  , city :: Text
  , course :: Text
  , degree :: Text
  , shift :: Text
  , seats :: Int
  , weights :: [Double]
  , minimums :: [Double]
  , cutoff :: Double
  }
  deriving stock (Show, Eq, Generic)
  deriving anyclass (FromJSON)

data Opening = Opening
  { key :: Text
  , offer :: Offer
  , place :: College
  , haystack :: Text
  }
  deriving stock (Show, Eq)

data Idea = Idea
  { course :: Text
  , cutoffs :: Maybe (Double, Double)
  }
  deriving stock (Show, Eq)

data Catalogue = Catalogue
  { table :: Table
  , openings :: [Opening]
  , states :: Set Text
  , ideas :: [Idea]
  }
  deriving stock (Show, Eq)

data Choices = Choices
  { targets :: [Text]
  , mine :: Maybe [Int]
  }
  deriving stock (Show, Eq, Generic)
  deriving anyclass (ToJSON, FromJSON)

data Verdict = BelowMinimum [Int] | Above Double | Below Double
  deriving stock (Show, Eq)

unchosen :: Choices
unchosen = Choices {targets = [], mine = Nothing}

latestScores :: [Mock] -> [Essay] -> [Int]
latestScores mocks essays = map latestIn [minBound .. maxBound] <> [fromMaybe 0 (fromMocks <|> marked)]
  where
    enem = sortOn (.day) (filter ((== Inep) . (.board)) mocks)
    latestIn :: Area -> Int
    latestIn area = fromMaybe 0 (lastly (Map.lookup area . (.scores)) enem)
    fromMocks = lastly (.essay) enem
    marked = lastly gradeOf (sortOn (.finished) essays)

lastly :: (a -> Maybe b) -> [a] -> Maybe b
lastly look = foldl' (\found one -> look one <|> found) Nothing

catalogued :: Table -> Catalogue
catalogued table =
  Catalogue
    { table
    , openings
    , states = Set.fromList (map (simplify . (.state)) table.colleges)
    , ideas = map ideaOf popular
    }
  where
    openings = map (openingIn (Map.fromList (zip [0 ..] table.colleges))) table.offers
    ideaOf course =
      Idea {course, cutoffs = (,) <$> minimumOf cuts <*> maximumOf cuts}
      where
        cuts = [offer.cutoff | offer <- table.offers, offer.course == course, offer.cutoff > 0]
    minimumOf cuts = if null cuts then Nothing else Just (minimum cuts)
    maximumOf cuts = if null cuts then Nothing else Just (maximum cuts)

popular :: [Text]
popular =
  ["Medicina", "Direito", "Psicologia", "Ciência da Computação", "Engenharia Civil", "Pedagogia"]

openingIn :: Map Int College -> Offer -> Opening
openingIn colleges offer =
  Opening
    { key = T.intercalate "|" [place.short, offer.campus, offer.course, offer.degree, offer.shift]
    , offer
    , place
    , haystack = " " <> T.unwords (concatMap wordsOf searchable) <> " "
    }
  where
    place = Map.findWithDefault (College {short = "", name = "", state = ""}) offer.college colleges
    searchable =
      [ offer.course
      , offer.degree
      , offer.shift
      , place.short
      , place.name
      , place.state
      , offer.city
      , offer.campus
      ]

wordsOf :: Text -> [Text]
wordsOf = T.words . T.map spaced . simplify
  where
    spaced mark = if mark `elem` ("/-(),." :: String) then ' ' else mark

matching :: Text -> Catalogue -> [Opening]
matching query catalogue = case map sought (wordsOf query) of
  [] -> []
  wanted -> sortOn (Down . (.offer.cutoff)) (filter (fits wanted) catalogue.openings)
  where
    sought word = " " <> word <> (if word `Set.member` catalogue.states then " " else "")
    fits wanted opening = all (`T.isInfixOf` opening.haystack) wanted

weighted :: [Double] -> [Int] -> Double
weighted weights scores
  | total == 0 = 0
  | otherwise = sum (zipWith (*) weights (map fromIntegral scores)) / total
  where
    total = sum (take (length scores) weights)

misses :: [Int] -> Offer -> [Int]
misses scores offer =
  [ index
  | (index, least, score) <- zip3 [0 ..] offer.minimums scores
  , least > 0
  , fromIntegral score < least
  ]

gapOf :: [Int] -> Offer -> Double
gapOf scores offer = weighted offer.weights scores - offer.cutoff

isWithin :: [Int] -> Offer -> Bool
isWithin scores offer = null (misses scores offer) && gapOf scores offer >= 0

verdictOf :: [Int] -> Offer -> Verdict
verdictOf scores offer = case misses scores offer of
  [] | gap >= 0 -> Above gap
  [] -> Below (negate gap)
  missed -> BelowMinimum missed
  where
    gap = gapOf scores offer

decimal :: Int -> Double -> Text
decimal places value = T.pack (show whole) <> "," <> T.justifyRight places '0' (T.pack (show rest))
  where
    (whole, rest) = (floor (toRational value * fromInteger scale + 1 / 2) :: Integer) `divMod` scale
    scale = 10 ^ places
