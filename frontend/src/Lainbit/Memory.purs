module Lainbit.Memory
  ( Outcome
  , review
  , intervals
  , wait
  ) where

import Prelude

import Data.Int (round, toNumber)
import Data.Maybe (Maybe(..))
import Data.Number (exp, pow)
import Lainbit.Types (Grade(..), Memory)

type Outcome = { memory :: Memory, days :: Int }

review :: Grade -> Int -> Maybe Memory -> Outcome
review grade elapsed memory = { memory: after grade elapsed memory, days: daysFor grade (intervals elapsed memory) }
  where
  daysFor = case _ of
    Again -> const 0
    Hard -> _.hard
    Good -> _.good
    Easy -> _.easy

intervals :: Int -> Maybe Memory -> { hard :: Int, good :: Int, easy :: Int }
intervals elapsed memory = { hard, good, easy }
  where
  days grade = clamp 1 longest (round (after grade elapsed memory).stability)
  hard = days Hard
  good = max hard (days Good)
  easy = max (min longest (good + 1)) (days Easy)
  longest = 3650

wait :: Int -> String
wait days
  | days <= 0 = "hoje"
  | days == 1 = "amanhã"
  | days < 31 = show days <> " dias"
  | days < 365 = counted (round (toNumber days / 30.4)) "mês" "meses"
  | otherwise = counted (round (toNumber days / 365.0)) "ano" "anos"

counted :: Int -> String -> String -> String
counted count one many = if count == 1 then "1 " <> one else show count <> " " <> many

after :: Grade -> Int -> Maybe Memory -> Memory
after grade elapsed = case _ of
  Nothing -> { stability: firstStability grade, difficulty: firstDifficulty grade, lapses: 0 }
  Just memory ->
    { stability: max 0.1 (strengthen memory)
    , difficulty: nextDifficulty grade memory.difficulty
    , lapses: if grade == Again && elapsed > 0 then memory.lapses + 1 else memory.lapses
    }
  where
  strengthen memory
    | elapsed <= 0 = memory.stability * exp (0.51655 * (score grade - 3.0 + 0.6621))
    | grade == Again = forgotten (recall elapsed memory.stability) memory
    | otherwise = remembered grade (recall elapsed memory.stability) memory

recall :: Int -> Number -> Number
recall elapsed stability = pow (1.0 + 19.0 / 81.0 * toNumber elapsed / stability) (-0.5)

remembered :: Grade -> Number -> Memory -> Number
remembered grade chance { stability, difficulty } = stability * (1.0 + growth * bonus)
  where
  growth = exp 1.54575 * (11.0 - difficulty) * pow stability (-0.1192) * (exp (1.01925 * (1.0 - chance)) - 1.0)
  bonus = case grade of
    Hard -> 0.2315
    Easy -> 2.9898
    _ -> 1.0

forgotten :: Number -> Memory -> Number
forgotten chance { stability, difficulty } =
  min stability (1.9395 * pow difficulty (-0.11) * (pow (stability + 1.0) 0.29605 - 1.0) * exp (2.2698 * (1.0 - chance)))

firstStability :: Grade -> Number
firstStability = case _ of
  Again -> 0.40255
  Hard -> 1.18385
  Good -> 3.173
  Easy -> 15.69105

firstDifficulty :: Grade -> Number
firstDifficulty grade = clamp 1.0 10.0 (7.1949 - exp (0.5345 * (score grade - 1.0)) + 1.0)

nextDifficulty :: Grade -> Number -> Number
nextDifficulty grade difficulty = clamp 1.0 10.0 (0.0046 * firstDifficulty Easy + 0.9954 * moved)
  where
  moved = difficulty - 1.4604 * (score grade - 3.0) * (10.0 - difficulty) / 9.0

score :: Grade -> Number
score = case _ of
  Again -> 1.0
  Hard -> 2.0
  Good -> 3.0
  Easy -> 4.0
