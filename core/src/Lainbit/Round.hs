module Lainbit.Round
  ( Round (..)
  , Result (..)
  , Desk (..)
  , Turn (..)
  , size
  , daily
  , free
  , isDaily
  , entered
  , combo
  , best
  ) where

import Data.Char (isDigit)
import Data.Maybe (isJust)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Time.Calendar (Day)
import Data.Time.Clock (UTCTime, diffUTCTime)
import Lainbit.Facts

data Result = Result
  { fact :: Fact
  , correct :: Bool
  , millis :: Int
  }
  deriving stock (Show, Eq)

data Round = Round
  { fact :: Fact
  , typed :: Text
  , fixing :: Bool
  , asked :: Int
  , total :: Int
  , queue :: Maybe [Fact]
  , results :: [Result]
  , started :: UTCTime
  , comeback :: Maybe (Fact, Int)
  }
  deriving stock (Show, Eq)

data Desk = Desk
  { now :: UTCTime
  , today :: Day
  , seed :: Int
  , pool :: [Fact]
  }

data Turn = Going Round | Over Round
  deriving stock (Show, Eq)

size :: Int
size = 20

daily :: Desk -> Progress -> Maybe Round
daily desk progress = case shuffled desk.seed (reviews <> new) of
  [] -> Nothing
  first : later -> Just (opened desk first (1 + length later) (Just later))
  where
    reviews = dueFacts desk.today progress
    new = freshFacts desk.today progress desk.pool

free :: Desk -> Progress -> Maybe Round
free desk progress = (\fact -> opened desk fact size Nothing) <$> picked desk.seed progress [] desk.pool

opened :: Desk -> Fact -> Int -> Maybe [Fact] -> Round
opened desk fact total queue =
  Round
    { fact
    , typed = ""
    , fixing = False
    , asked = 0
    , total
    , queue
    , results = []
    , started = desk.now
    , comeback = Nothing
    }

isDaily :: Round -> Bool
isDaily round' = isJust round'.queue

entered :: Desk -> Text -> Round -> Progress -> (Turn, Progress)
entered desk content round' progress
  | round'.fixing = (if typed == wanted then advanced desk progress round' else waiting, progress)
  | T.length typed >= T.length wanted || isSent = judged desk typed round' progress
  | otherwise = (waiting, progress)
  where
    typed = T.take 4 (T.filter isDigit content)
    wanted = answerText round'.fact
    isSent = "\n" `T.isInfixOf` content && not (T.null typed)
    waiting = Going round' {typed}

answerText :: Fact -> Text
answerText = T.pack . show . answerOf

judged :: Desk -> Text -> Round -> Progress -> (Turn, Progress)
judged desk typed round' progress
  | correct = (advanced desk kept answered, kept)
  | otherwise =
      ( Going
          answered
            { typed = ""
            , fixing = True
            , total = if isDaily round' then round'.total + 1 else round'.total
            , comeback = Just (round'.fact, round'.asked + 3)
            }
      , kept
      )
  where
    correct = typed == answerText round'.fact
    millis = max 0 (round (1000 * diffUTCTime desk.now round'.started))
    kept = recorded desk.today round'.fact correct millis progress
    answered = round' {results = Result {fact = round'.fact, correct, millis} : round'.results}

advanced :: Desk -> Progress -> Round -> Turn
advanced desk progress round'
  | asked >= round'.total = Over round'
  | otherwise = case (returning, round'.queue) of
      (Just fact, _) -> asking fact round'.queue Nothing
      (Nothing, Just (fact : later)) -> asking fact (Just later) round'.comeback
      (Nothing, Just []) -> Over round'
      (Nothing, Nothing) ->
        maybe
          (Over round')
          (\fact -> asking fact Nothing round'.comeback)
          (picked desk.seed progress recent desk.pool)
  where
    asked = round'.asked + 1
    recent = map (.fact) (take 3 round'.results)
    returning = case round'.comeback of
      Just (fact, at) | at <= asked || round'.queue == Just [] -> Just fact
      _ -> Nothing
    asking fact queue comeback =
      Going round' {fact, queue, comeback, typed = "", fixing = False, asked, started = desk.now}

combo :: [Result] -> Int
combo = length . takeWhile (.correct)

best :: [Result] -> Int
best results = case dropWhile (not . (.correct)) results of
  [] -> 0
  found -> let (run, rest) = span (.correct) found in max (length run) (best rest)
