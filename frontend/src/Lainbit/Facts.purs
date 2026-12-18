module Lainbit.Facts
  ( Drill(..)
  , Fact
  , Mastery
  , Progress
  , Level(..)
  , Choice
  , tableDrills
  , otherDrills
  , drills
  , drillName
  , drillNamed
  , isTable
  , rowsOf
  , rowLabel
  , factsOf
  , answer
  , numbers
  , superscript
  , factKey
  , levelOf
  , record
  , dueFacts
  , freshFacts
  , dueOn
  , shuffle
  , newPerDay
  , loadDays
  , practiced
  , streakOf
  , leftToday
  , pick
  , quick
  , load
  , save
  , loadChoice
  , saveChoice
  , rowsChosen
  ) where

import Prelude

import Data.Array as Array
import Data.Foldable (sum)
import Data.Int (pow)
import Data.Maybe (Maybe(..), fromMaybe)
import Data.String.CodeUnits (fromCharArray, toCharArray)
import Data.Int as Int
import Data.String (Pattern(..), split)
import Data.Traversable (traverse)
import Data.Tuple (Tuple(..))
import Data.Tuple.Nested ((/\))
import Lainbit.Exam.Days (Day)
import Lainbit.Memory as Memory
import Lainbit.Types (Grade(..), Memory)
import Effect (Effect)
import Effect.Random (randomInt)
import Foreign.Object (Object)
import Foreign.Object as Object
import Lainbit.Storage (Key)
import Lainbit.Storage as Storage

data Drill
  = Multiply
  | Add
  | Subtract
  | Divide
  | Squares
  | Roots
  | Powers
  | Complements
  | Doubles
  | Halves
  | Percents

derive instance Eq Drill

type Fact = { drill :: Drill, row :: Int, step :: Int }

type Mastery =
  { memory :: Memory
  , first :: Day
  , last :: Day
  , due :: Day
  , right :: Int
  , wrong :: Int
  , missed :: Boolean
  }

type Progress = Object Mastery

data Level = Unseen | Shaky | Growing | Known

derive instance Eq Level

tableDrills :: Array Drill
tableDrills = [ Multiply, Add, Subtract, Divide ]

otherDrills :: Array Drill
otherDrills = [ Squares, Roots, Powers, Complements, Doubles, Halves, Percents ]

drills :: Array Drill
drills = tableDrills <> otherDrills

drillName :: Drill -> String
drillName = case _ of
  Multiply -> "multiply"
  Add -> "add"
  Subtract -> "subtract"
  Divide -> "divide"
  Squares -> "squares"
  Roots -> "roots"
  Powers -> "powers"
  Complements -> "complements"
  Doubles -> "doubles"
  Halves -> "halves"
  Percents -> "percents"

drillNamed :: String -> Maybe Drill
drillNamed name = Array.find (\drill -> drillName drill == name) drills

isTable :: Drill -> Boolean
isTable drill = Array.elem drill tableDrills

rowsOf :: Drill -> Array Int
rowsOf = case _ of
  Squares -> [ 1, 2 ]
  Roots -> [ 1, 2 ]
  Powers -> [ 3, 2, 30 ]
  Complements -> [ 10, 100, 1000 ]
  Doubles -> [ 1, 2, 3, 4 ]
  Halves -> [ 1, 2, 3, 4 ]
  Percents -> [ 10, 50, 25, 20, 5 ]
  _ -> Array.range 1 10

rowLabel :: Drill -> Int -> String
rowLabel drill row = case drill of
  Squares -> span "²"
  Roots -> "√" <> show (square ((row - 1) * 10 + 1)) <> "–√" <> show (square (row * 10))
  Powers -> case row of
    3 -> "x³"
    2 -> "2ⁿ"
    _ -> "3ⁿ"
  Complements -> show row
  Doubles -> show (10 * row + 1) <> "–" <> show (10 * row + 10)
  Halves -> show (2 * (10 * row + 1)) <> "–" <> show (2 * (10 * row + 10))
  Percents -> show row <> "%"
  _ -> show row
  where
  square n = n * n
  span mark = show ((row - 1) * 10 + 1) <> mark <> "–" <> show (row * 10) <> mark

stepsOf :: Drill -> Int -> Array Int
stepsOf drill row = case drill, row of
  Complements, 10 -> Array.range 1 9
  Powers, 30 -> Array.range 1 6
  _, _ -> Array.range 1 10

factsOf :: Drill -> Array Int -> Array Fact
factsOf drill rows = do
  row <- Array.filter (\one -> Array.elem one rows) (rowsOf drill)
  step <- stepsOf drill row
  pure { drill, row, step }

hundredParts :: Array Int
hundredParts = [ 13, 27, 38, 41, 56, 62, 75, 84, 91, 99 ]

thousandParts :: Array Int
thousandParts = [ 150, 275, 320, 480, 525, 640, 750, 815, 900, 965 ]

percentBases :: Int -> Array Int
percentBases = case _ of
  10 -> [ 30, 60, 90, 120, 150, 250, 340, 480, 700, 960 ]
  20 -> [ 15, 25, 40, 60, 75, 90, 120, 150, 200, 350 ]
  25 -> [ 8, 12, 20, 36, 48, 60, 80, 100, 160, 240 ]
  50 -> [ 14, 26, 38, 50, 64, 76, 90, 120, 150, 340 ]
  _ -> [ 20, 40, 60, 80, 100, 140, 200, 260, 300, 500 ]

nth :: Array Int -> Int -> Int
nth list step = fromMaybe 0 (Array.index list (step - 1))

numbers :: Fact -> { left :: Int, right :: Int }
numbers { drill, row, step } = case drill of
  Add -> { left: row, right: step }
  Subtract -> { left: row + step, right: row }
  Multiply -> { left: row, right: step }
  Divide -> { left: row * step, right: row }
  Squares -> { left: (row - 1) * 10 + step, right: 2 }
  Roots -> let base = (row - 1) * 10 + step in { left: base * base, right: 2 }
  Powers -> case row of
    3 -> { left: step, right: 3 }
    2 -> { left: 2, right: step }
    _ -> { left: 3, right: step }
  Complements -> { left: if row == 10 then step else nth (if row == 100 then hundredParts else thousandParts) step, right: row }
  Doubles -> { left: 10 * row + step, right: 2 }
  Halves -> { left: 2 * (10 * row + step), right: 2 }
  Percents -> { left: row, right: nth (percentBases row) step }

answer :: Fact -> Int
answer fact = case fact.drill of
  Add -> left + right
  Subtract -> left - right
  Multiply -> left * right
  Divide -> left / right
  Squares -> left * left
  Roots -> (fact.row - 1) * 10 + fact.step
  Powers -> pow left right
  Complements -> right - left
  Doubles -> 2 * left
  Halves -> left / 2
  Percents -> left * right / 100
  where
  { left, right } = numbers fact

superscript :: Int -> String
superscript = fromCharArray <<< map raise <<< toCharArray <<< show
  where
  raise = case _ of
    '0' -> '⁰'
    '1' -> '¹'
    '2' -> '²'
    '3' -> '³'
    '4' -> '⁴'
    '5' -> '⁵'
    '6' -> '⁶'
    '7' -> '⁷'
    '8' -> '⁸'
    '9' -> '⁹'
    other -> other

factKey :: Fact -> String
factKey { drill, row, step } = drillName drill <> ":" <> show row <> ":" <> show step

factFromKey :: String -> Maybe Fact
factFromKey text = case split (Pattern ":") text of
  [ name, row, step ] -> do
    drill <- drillNamed name
    { drill, row: _, step: _ } <$> Int.fromString row <*> Int.fromString step
  _ -> Nothing

levelOf :: Progress -> Fact -> Level
levelOf progress fact = case Object.lookup (factKey fact) progress of
  Nothing -> Unseen
  Just mastery
    | mastery.missed -> Shaky
    | mastery.memory.stability >= fixed -> Known
    | otherwise -> Growing

fixed :: Number
fixed = 21.0

quick :: Int
quick = 4000

gradeOf :: { correct :: Boolean, millis :: Int } -> Grade
gradeOf { correct, millis }
  | not correct = Again
  | millis <= 2000 = Easy
  | millis <= quick = Good
  | otherwise = Hard

record :: Day -> Fact -> { correct :: Boolean, millis :: Int } -> Progress -> Progress
record today fact answered progress = Object.insert (factKey fact) next progress
  where
  grade = gradeOf answered
  found = Object.lookup (factKey fact) progress
  next = case found of
    Nothing ->
      let
        outcome = Memory.review grade 0 Nothing
      in
        { memory: outcome.memory, first: today, last: today, due: today + outcome.days, right: if answered.correct then 1 else 0, wrong: if answered.correct then 0 else 1, missed: not answered.correct }
    Just before
      | before.last == today && answered.correct -> before { right = before.right + 1, missed = false, due = max before.due (today + 1) }
      | otherwise ->
          let
            outcome = Memory.review grade (today - before.last) (Just before.memory)
          in
            before
              { memory = outcome.memory
              , last = today
              , due = today + outcome.days
              , right = before.right + if answered.correct then 1 else 0
              , wrong = before.wrong + if answered.correct then 0 else 1
              , missed = not answered.correct
              }

newPerDay :: Int
newPerDay = 10

mostPerDay :: Int
mostPerDay = 60

dueFacts :: Day -> Progress -> Array Fact
dueFacts today progress = Array.take mostPerDay (map _.fact (Array.sortWith _.due waiting))
  where
  waiting = Array.mapMaybe (\(Tuple key mastery) -> if mastery.due <= today then (\fact -> { fact, due: mastery.due }) <$> factFromKey key else Nothing) (Object.toUnfoldable progress)

freshFacts :: Day -> Progress -> Array Fact -> Array Fact
freshFacts today progress pool = Array.take room (Array.filter (\fact -> not (Object.member (factKey fact) progress)) pool)
  where
  started = Array.length (Array.filter (\mastery -> mastery.first == today) (Object.values progress))
  room = max 0 (newPerDay - started)

dueOn :: Day -> Progress -> Int
dueOn day progress = Array.length (Array.filter (\mastery -> mastery.due <= day) (Object.values progress))

shuffle :: forall a. Array a -> Effect (Array a)
shuffle items = do
  keyed <- traverse (\item -> { item, at: _ } <$> randomInt 0 1000000) items
  pure (map _.item (Array.sortWith _.at keyed))

weight :: Progress -> Fact -> Int
weight progress fact = case levelOf progress fact of
  Shaky -> 8
  Unseen -> 5
  Growing -> 3
  Known -> 1

pick :: Progress -> Array Fact -> Array Fact -> Effect (Maybe Fact)
pick progress recent facts = do
  let
    fresh = Array.filter (\fact -> not (Array.any (\seen -> factKey seen == factKey fact) recent)) facts
    pool = if Array.null fresh then facts else fresh
    weights = map (weight progress) pool
    total = sum weights
  if total <= 0 then pure Nothing
  else do
    roll <- randomInt 0 (total - 1)
    pure (landing roll (Array.zip pool weights))
  where
  landing roll pairs = case Array.uncons pairs of
    Nothing -> Nothing
    Just { head: fact /\ size, tail }
      | roll < size || Array.null tail -> Just fact
      | otherwise -> landing (roll - size) tail

progressKey :: Key Progress
progressKey = Storage.key "lainbit.facts"

load :: Effect Progress
load = fromMaybe Object.empty <$> Storage.read progressKey

save :: Progress -> Effect Unit
save = Storage.write progressKey

daysKey :: Key (Array Day)
daysKey = Storage.key "lainbit.facts.days"

loadDays :: Effect (Array Day)
loadDays = fromMaybe [] <$> Storage.read daysKey

practiced :: Day -> Effect (Array Day)
practiced today = do
  days <- loadDays
  let kept = if Array.elem today days then days else Array.takeEnd 400 (Array.snoc days today)
  Storage.write daysKey kept
  pure kept

streakOf :: Day -> Array Day -> Int
streakOf today days = count (if Array.elem today days then today else today - 1)
  where
  count day = if Array.elem day days then 1 + count (day - 1) else 0

leftToday :: Day -> Effect Int
leftToday day = do
  progress <- load
  choice <- loadChoice
  pure (Array.length (dueFacts day progress) + Array.length (freshFacts day progress (factsOf choice.drill (rowsChosen choice))))

type Choice = { drill :: Drill, rows :: Object (Array Int) }

type Kept = { drill :: String, rows :: Object (Array Int) }

choiceKey :: Key Kept
choiceKey = Storage.key "lainbit.facts.choice"

rowsChosen :: Choice -> Array Int
rowsChosen { drill, rows } = fromMaybe fallback (Object.lookup (drillName drill) rows)
  where
  fallback = if isTable drill then Array.range 2 9 else rowsOf drill

loadChoice :: Effect Choice
loadChoice = do
  saved <- Storage.read choiceKey
  pure case saved of
    Just { drill, rows } -> { drill: fromMaybe Multiply (drillNamed drill), rows }
    Nothing -> { drill: Multiply, rows: Object.empty }

saveChoice :: Choice -> Effect Unit
saveChoice { drill, rows } = Storage.write choiceKey { drill: drillName drill, rows }
