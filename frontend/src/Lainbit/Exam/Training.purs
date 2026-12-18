module Lainbit.Exam.Training
  ( Pick
  , frequent
  , mixed
  , focused
  , retaken
  , size
  ) where

import Prelude

import Data.Array as Array
import Data.Foldable (foldl)
import Data.Maybe (Maybe(..), fromMaybe, maybe)
import Data.Tuple (fst, snd)
import Foreign.Object as Object
import Lainbit.Exam.Questions (Answers, Question, Shelf)

type Pick = { question :: Question, wasMissed :: Boolean }

size :: Int
size = 10

frequent :: Array Shelf -> Array String
frequent shelves = map fst (Array.sortBy (\a b -> compare (snd b) (snd a) <> compare (fst a) (fst b)) (Object.toUnfoldable tally))
  where
  tally = foldl (\found shelf -> Object.unionWith (+) found shelf.topics) Object.empty shelves

mixed :: { today :: String, answers :: Answers, common :: Array String, weak :: Array String, questions :: Array Question } -> Array Pick
mixed { today, answers, common, weak, questions } = Array.take size (chosen <> fill)
  where
  fresh = Array.filter (\q -> not (Object.member q.id answers)) questions
  missed = Array.take 3 (Array.sortWith (dayOf answers) (Array.filter (\q -> isMissed answers q && dayOf answers q /= today) questions))
  weakOnes = spread 3 weak fresh
  frequentOnes = spread (size - Array.length missed - Array.length weakOnes) (Array.filter (not <<< flip Array.elem weak) common) fresh
  chosen = woven [ map (pick false) frequentOnes, map (pick true) missed, map (pick false) weakOnes ]
  fill = map (pick false) (without chosen (fresh <> Array.sortWith (dayOf answers) (Array.filter (\q -> Object.member q.id answers) questions)))

focused :: { today :: String, answers :: Answers, questions :: Array Question } -> Array Pick
focused { today, answers, questions } = Array.take size (missed <> map (pick false) (fresh <> known))
  where
  missed = map (pick true) (Array.take 3 (Array.filter (\q -> isMissed answers q && dayOf answers q /= today) questions))
  fresh = Array.filter (\q -> not (Object.member q.id answers)) questions
  known = without missed (Array.sortWith (dayOf answers) (Array.filter (\q -> Object.member q.id answers) questions))

retaken :: { answers :: Answers, questions :: Array Question } -> Array Pick
retaken { answers, questions } = map (pick true) (Array.take size (Array.sortWith (dayOf answers) (Array.filter (isMissed answers) questions)))

pick :: Boolean -> Question -> Pick
pick wasMissed question = { question, wasMissed }

isMissed :: Answers -> Question -> Boolean
isMissed answers q = maybe false (not <<< _.right) (Object.lookup q.id answers)

dayOf :: Answers -> Question -> String
dayOf answers q = maybe "" _.day (Object.lookup q.id answers)

without :: Array Pick -> Array Question -> Array Question
without chosen = Array.filter (\q -> not (Array.any (\one -> one.question.id == q.id) chosen))

spread :: Int -> Array String -> Array Question -> Array Question
spread count topics questions = if count <= 0 then [] else Array.take count (Array.concatMap round' (Array.range 0 (count - 1)))
  where
  piles = map (\slug -> Array.take count (Array.filter (\q -> Array.head q.topics == Just slug) questions)) topics
  round' index = Array.mapMaybe (\pile -> Array.index pile index) piles

woven :: forall a. Array (Array a) -> Array a
woven lists = Array.concatMap (\index -> Array.mapMaybe (\list -> Array.index list index) lists) (Array.range 0 longest)
  where
  longest = fromMaybe 0 (Array.last (Array.sort (map Array.length lists)))
