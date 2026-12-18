module Lainbit.Exam.Scale
  ( Items
  , Line
  , Area
  , Response
  , loadItems
  , estimate
  , fromCount
  , lowest
  , highest
  ) where

import Prelude

import Data.Array as Array
import Data.Foldable (foldl, sum)
import Data.Int (round, toNumber)
import Data.Maybe (Maybe(..), fromMaybe, isJust)
import Data.Number (exp, log)
import Effect.Aff (Aff)
import Data.String (Pattern(..))
import Data.String as String
import Data.Tuple (fst, snd)
import Foreign.Object (Object)
import Foreign.Object as Object
import Lainbit.Exam.Questions (fetchJson)

type Line = { slope :: Number, shift :: Number }

type Area = { bank :: Object (Array Number), others :: Array (Array Number) }

type Items = { scale :: Object Line, areas :: Object Area }

type Response = { id :: String, right :: Boolean }

loadItems :: Int -> Aff Items
loadItems year = fetchJson ("questions/vestibular/enem/" <> show year <> "/items.json")

steepness :: Number
steepness = 1.0

chance :: Number -> Array Number -> Number
chance theta = case _ of
  [ a, b, c ] -> c + (1.0 - c) / (1.0 + exp (-steepness * a * (theta - b)))
  _ -> 0.5

grid :: Array Number
grid = map (\index -> -4.0 + toNumber index * 8.0 / 39.0) (Array.range 0 39)

lineOf :: Items -> String -> Line
lineOf items area = fromMaybe { slope: 100.0, shift: 500.0 } (Object.lookup area items.scale)

placed :: Items -> String -> Number -> Int
placed items area theta = round (line.shift + line.slope * theta)
  where
  line = lineOf items area

estimate :: Items -> String -> Array Response -> Maybe Int
estimate items area responses = do
  found <- Object.lookup area items.areas
  let
    known = Array.mapMaybe (\response -> { right: response.right, params: _ } <$> Object.lookup response.id found.bank) responses
    weightAt theta = exp (logLikelihood theta - theta * theta / 2.0 - peak)
    logLikelihood theta = sum (map (\one -> let p = clampChance (chance theta one.params) in log (if one.right then p else 1.0 - p)) known)
    peak = foldMax (map (\theta -> logLikelihood theta - theta * theta / 2.0) grid)
    weights = map weightAt grid
    total = sum weights
    mean = sum (Array.zipWith (*) grid weights) / total
  if Array.null known || total <= 0.0 then Nothing else Just (placed items area mean)

fromCount :: Items -> String -> Int -> Int -> Maybe Int
fromCount items area right total = do
  found <- Object.lookup area items.areas
  let
    pool = Array.take 45 (map snd (Array.filter (not <<< isSpanish <<< fst) (Object.toUnfoldable found.bank)) <> found.others)
    size = Array.length pool
    wanted = if total <= 0 then 0.0 else toNumber right * toNumber size / toNumber total
    expected theta = sum (map (chance theta) pool)
    search low high step
      | step == 0 = (low + high) / 2.0
      | expected ((low + high) / 2.0) < wanted = search ((low + high) / 2.0) high (step - 1)
      | otherwise = search low ((low + high) / 2.0) (step - 1)
  if size == 0 then Nothing else Just (placed items area (search (-4.0) 5.0 40))
  where
  isSpanish id = isJust (String.stripSuffix (Pattern "-es") id)

lowest :: Items -> String -> Int
lowest items area = fromMaybe 0 (fromCount items area 0 45)

highest :: Items -> String -> Int
highest items area = fromMaybe 1000 (fromCount items area 45 45)

clampChance :: Number -> Number
clampChance = clamp 0.000001 0.999999

foldMax :: Array Number -> Number
foldMax = foldl max (-1.0e9)
