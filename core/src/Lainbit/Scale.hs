module Lainbit.Scale
  ( Items
  , Response (..)
  , estimate
  , fromCount
  , lowest
  , highest
  ) where

import Data.Aeson (FromJSON)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe)
import Data.Ord (clamp)
import Data.Text (Text)
import Data.Text qualified as T
import GHC.Generics (Generic)
import Lainbit.Paper

data Items = Items
  { scale :: Map Text Line
  , areas :: Map Text Bank
  }
  deriving stock (Generic)
  deriving anyclass (FromJSON)

data Line = Line
  { slope :: Double
  , shift :: Double
  }
  deriving stock (Generic)
  deriving anyclass (FromJSON)

data Bank = Bank
  { bank :: Map Text Params
  , others :: [Params]
  }
  deriving stock (Generic)
  deriving anyclass (FromJSON)

type Params = (Double, Double, Double)

data Response = Response
  { code :: Text
  , right :: Bool
  }
  deriving stock (Show, Eq)

estimate :: Items -> Area -> [Response] -> Maybe Int
estimate items area responses = do
  found <- Map.lookup (areaCode area) items.areas
  let known = [(params, one.right) | one <- responses, Just params <- [Map.lookup one.code found.bank]]
      plausible theta = sum [log (surely right (chance theta params)) | (params, right) <- known] - theta * theta / 2
      peak = maximum (map plausible abilities)
      weights = map (\theta -> exp (plausible theta - peak)) abilities
  if null known
    then Nothing
    else Just (placed items area (sum (zipWith (*) abilities weights) / sum weights))
  where
    surely right share = let safe = clamp (0.000001, 0.999999) share in if right then safe else 1 - safe

fromCount :: Items -> Area -> Int -> Int -> Maybe Int
fromCount items area right total = do
  found <- Map.lookup (areaCode area) items.areas
  let inEnglish = Map.filterWithKey (\code _ -> not ("-es" `T.isSuffixOf` code)) found.bank
      pool = take 45 (Map.elems inEnglish <> found.others)
      wanted = fromIntegral right * fromIntegral (length pool) / fromIntegral (max 1 total)
      expected theta = sum (map (chance theta) pool)
      halved (low, high)
        | expected middle < wanted = (middle, high)
        | otherwise = (low, middle)
        where
          middle = (low + high) / 2
      (from, to) = iterate halved (-4, 5) !! 40
  if null pool then Nothing else Just (placed items area ((from + to) / 2))

lowest, highest :: Items -> Area -> Int
lowest items area = fromMaybe 0 (fromCount items area 0 45)
highest items area = fromMaybe 1000 (fromCount items area 45 45)

chance :: Double -> Params -> Double
chance theta (slant, hardness, luck) = luck + (1 - luck) / (1 + exp (-(slant * (theta - hardness))))

abilities :: [Double]
abilities = [8 * fromIntegral step / 39 - 4 | step <- [0 .. 39 :: Int]]

placed :: Items -> Area -> Double -> Int
placed items area theta = floor (line.shift + line.slope * theta + 0.5)
  where
    line = fromMaybe Line {slope = 100, shift = 500} (Map.lookup (areaCode area) items.scale)
