module Lainbit.Facts
  ( Operation (..)
  , Fact (..)
  , Mastery (..)
  , Progress
  , Level (..)
  , Rows
  , tables
  , others
  , isTable
  , rowsOf
  , usualRows
  , chosenRows
  , toggledRow
  , rowLabel
  , factsOf
  , numbersOf
  , answerOf
  , Prompt (..)
  , promptOf
  , solved
  , levelOf
  , recorded
  , dueFacts
  , freshFacts
  , dueBy
  , shuffled
  , picked
  , quick
  , streakOf
  ) where

import Data.List (sortOn)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe, listToMaybe)
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import Data.Time.Calendar (Day, addDays)
import Lainbit.Srs (CardState (..), Grade (..), isDue, review)

data Operation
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
  deriving stock (Show, Read, Eq, Ord, Enum, Bounded)

data Fact = Fact
  { operation :: Operation
  , row :: Int
  , step :: Int
  }
  deriving stock (Show, Read, Eq, Ord)

data Mastery = Mastery
  { state :: CardState
  , right :: Int
  , wrong :: Int
  , missed :: Bool
  }
  deriving stock (Show, Read, Eq)

type Progress = Map Fact Mastery

data Level = Unseen | Shaky | Growing | Known
  deriving stock (Show, Eq, Enum, Bounded)

type Rows = Map Operation [Int]

tables, others :: [Operation]
tables = [Multiply, Add, Subtract, Divide]
others = [Squares, Roots, Powers, Complements, Doubles, Halves, Percents]

isTable :: Operation -> Bool
isTable = (`elem` tables)

rowsOf :: Operation -> [Int]
rowsOf = \case
  Squares -> [1, 2]
  Roots -> [1, 2]
  Powers -> [3, 2, 30]
  Complements -> [10, 100, 1000]
  Doubles -> [1 .. 4]
  Halves -> [1 .. 4]
  Percents -> [10, 50, 25, 20, 5]
  _ -> [1 .. 10]

usualRows :: Operation -> [Int]
usualRows operation
  | isTable operation = [2 .. 9]
  | otherwise = rowsOf operation

chosenRows :: Operation -> Rows -> [Int]
chosenRows operation = Map.findWithDefault (usualRows operation) operation

toggledRow :: Operation -> Int -> Rows -> Rows
toggledRow operation row rows = Map.insert operation toggled rows
  where
    chosen = chosenRows operation rows
    toggled
      | row `elem` chosen = filter (/= row) chosen
      | otherwise = filter (`elem` row : chosen) (rowsOf operation)

rowLabel :: Operation -> Int -> Text
rowLabel operation row = case operation of
  Squares -> spanning (\base -> shown base <> "²") lowest highest
  Roots -> spanning (\base -> "√" <> shown (base * base)) lowest highest
  Powers
    | row == 3 -> "x³"
    | row == 2 -> "2ⁿ"
    | otherwise -> "3ⁿ"
  Doubles -> spanning shown (10 * row + 1) (10 * row + 10)
  Halves -> spanning (shown . (* 2)) (10 * row + 1) (10 * row + 10)
  Percents -> shown row <> "%"
  _ -> shown row
  where
    lowest = (row - 1) * 10 + 1
    highest = row * 10
    spanning write from to = write from <> "–" <> write to

factsOf :: Operation -> [Int] -> [Fact]
factsOf operation rows =
  [ Fact {operation, row, step}
  | row <- rowsOf operation
  , row `elem` rows
  , step <- stepsOf operation row
  ]

stepsOf :: Operation -> Int -> [Int]
stepsOf operation row = case (operation, row) of
  (Complements, 10) -> [1 .. 9]
  (Powers, 30) -> [1 .. 6]
  _ -> [1 .. 10]

numbersOf :: Fact -> (Int, Int)
numbersOf Fact {operation, row, step} = case operation of
  Add -> (row, step)
  Subtract -> (row + step, row)
  Multiply -> (row, step)
  Divide -> (row * step, row)
  Squares -> (base, 2)
  Roots -> (base * base, 2)
  Powers
    | row == 3 -> (step, 3)
    | row == 2 -> (2, step)
    | otherwise -> (3, step)
  Complements
    | row == 10 -> (step, row)
    | row == 100 -> (nth [13, 27, 38, 41, 56, 62, 75, 84, 91, 99], row)
    | otherwise -> (nth [150, 275, 320, 480, 525, 640, 750, 815, 900, 965], row)
  Doubles -> (10 * row + step, 2)
  Halves -> (2 * (10 * row + step), 2)
  Percents -> (row, nth (percentBases row))
  where
    base = (row - 1) * 10 + step
    nth = fromMaybe 0 . listToMaybe . drop (step - 1)

percentBases :: Int -> [Int]
percentBases = \case
  10 -> [30, 60, 90, 120, 150, 250, 340, 480, 700, 960]
  20 -> [15, 25, 40, 60, 75, 90, 120, 150, 200, 350]
  25 -> [8, 12, 20, 36, 48, 60, 80, 100, 160, 240]
  50 -> [14, 26, 38, 50, 64, 76, 90, 120, 150, 340]
  _ -> [20, 40, 60, 80, 100, 140, 200, 260, 300, 500]

answerOf :: Fact -> Int
answerOf fact = case fact.operation of
  Add -> left + right
  Subtract -> left - right
  Multiply -> left * right
  Divide -> left `div` right
  Squares -> left * left
  Roots -> (fact.row - 1) * 10 + fact.step
  Powers -> left ^ right
  Complements -> right - left
  Doubles -> 2 * left
  Halves -> left `div` 2
  Percents -> left * right `div` 100
  where
    (left, right) = numbersOf fact

data Prompt = Prompt
  { before :: Text
  , after :: Text
  }
  deriving stock (Show, Eq)

promptOf :: Fact -> Prompt
promptOf fact = case fact.operation of
  Add -> between "+"
  Subtract -> between "−"
  Multiply -> between "×"
  Divide -> between "÷"
  Squares -> plain (shown left <> raised right)
  Roots -> plain ("√" <> shown left)
  Powers -> plain (shown left <> raised right)
  Complements -> Prompt {before = shown left <> " +", after = "= " <> shown right}
  Doubles -> plain ("dobro de " <> shown left)
  Halves -> plain ("metade de " <> shown left)
  Percents -> plain (shown left <> "% de " <> shown right)
  where
    (left, right) = numbersOf fact
    between symbol = plain (T.unwords [shown left, symbol, shown right])
    plain content = Prompt {before = content <> " =", after = ""}

raised :: Int -> Text
raised = T.map lift . shown
  where
    lift digit = fromMaybe digit (lookup digit (zip "0123456789" "⁰¹²³⁴⁵⁶⁷⁸⁹"))

solved :: Fact -> Text
solved fact = T.unwords (filter (not . T.null) [prompt.before, shown (answerOf fact), prompt.after])
  where
    prompt = promptOf fact

levelOf :: Progress -> Fact -> Level
levelOf progress fact = case Map.lookup fact progress of
  Nothing -> Unseen
  Just mastery
    | mastery.missed -> Shaky
    | mastery.state.stability >= 21 -> Known
    | otherwise -> Growing

quick :: Int
quick = 4000

gradeOf :: Bool -> Int -> Grade
gradeOf correct millis
  | not correct = Again
  | millis <= 2000 = Easy
  | millis <= quick = Good
  | otherwise = Hard

recorded :: Day -> Fact -> Bool -> Int -> Progress -> Progress
recorded today fact correct millis progress = Map.insert fact mastery progress
  where
    found = Map.lookup fact progress
    count known hit = maybe 0 known found + fromEnum hit
    mastery =
      Mastery
        { state = settled ((.state) <$> found)
        , right = count (.right) correct
        , wrong = count (.wrong) (not correct)
        , missed = not correct
        }
    settled = \case
      Just state
        | correct && state.seen == Just today -> state {due = max state.due (addDays 1 today)}
      state -> review today (gradeOf correct millis) state

dueFacts :: Day -> Progress -> [Fact]
dueFacts today progress =
  take
    60
    (map fst (sortOn ((.state.due) . snd) (filter (isDue today . (.state) . snd) (Map.toList progress))))

freshFacts :: Day -> Progress -> [Fact] -> [Fact]
freshFacts today progress = take (max 0 (10 - started)) . filter (`Map.notMember` progress)
  where
    started = length (filter ((== Just today) . (.state.born)) (Map.elems progress))

dueBy :: Day -> Progress -> Int
dueBy day = length . filter (isDue day . (.state)) . Map.elems

shuffled :: Int -> [a] -> [a]
shuffled seed = map snd . sortOn fst . zip (rolls seed)

rolls :: Int -> [Int]
rolls = drop 1 . iterate (\roll -> (roll * 48271 + 11) `mod` 2147483647) . (`mod` 2147483647) . abs

picked :: Int -> Progress -> [Fact] -> [Fact] -> Maybe Fact
picked seed progress recent facts = listToMaybe (drop landing weighted)
  where
    new = filter (`notElem` recent) facts
    pool = if null new then facts else new
    weighted = concatMap (\fact -> replicate (weight fact) fact) pool
    landing = sum (take 1 (drop 2 (rolls seed))) `mod` max 1 (length weighted)
    weight fact = case levelOf progress fact of
      Shaky -> 8
      Unseen -> 5
      Growing -> 3
      Known -> 1

streakOf :: Day -> Set Day -> Int
streakOf today days = length (takeWhile (`Set.member` days) (iterate (addDays (-1)) latest))
  where
    latest = if today `Set.member` days then today else addDays (-1) today

shown :: Int -> Text
shown = T.pack . show
