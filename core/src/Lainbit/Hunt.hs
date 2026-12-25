module Lainbit.Hunt
  ( Hunt (..)
  , Book
  , begun
  , next
  , guessed
  , isOver
  , dueIn
  , recalled
  , rounds
  ) where

import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (isNothing)
import Data.Text (Text)
import Data.Time.Calendar (Day)
import Lainbit.Srs (CardState (..), Grade (..))
import Lainbit.Srs qualified as Srs

type Book = Map Text CardState

data Hunt = Hunt
  { asked :: Text
  , answer :: Maybe Text
  , right :: Int
  , total :: Int
  , missed :: [Text]
  }
  deriving stock (Show, Eq)

rounds :: Int
rounds = 10

begun :: Int -> Day -> Book -> [Text] -> Maybe Hunt
begun seed today book keys = do
  asked <- picked seed today book keys
  pure Hunt {asked, answer = Nothing, right = 0, total = 0, missed = []}

next :: Int -> Day -> Book -> [Text] -> Hunt -> Hunt
next seed today book keys hunt =
  case picked seed today book (filter (/= hunt.asked) keys) of
    Just asked -> hunt {asked, answer = Nothing}
    Nothing -> hunt

picked :: Int -> Day -> Book -> [Text] -> Maybe Text
picked seed today book keys
  | null weighed = Nothing
  | otherwise = Just (weighed !! (abs seed `mod` length weighed))
  where
    weighed = concat [replicate (weight key) key | key <- keys]
    weight key = case Map.lookup key book of
      Just state | state.due <= today -> 6
      Just _ -> 2
      Nothing -> 1

guessed :: Day -> Text -> Hunt -> Book -> (Hunt, Book)
guessed today answer hunt book
  | Just _ <- hunt.answer = (hunt, book)
  | otherwise =
      ( hunt
          { answer = Just answer
          , right = hunt.right + fromEnum isRight
          , total = hunt.total + 1
          , missed = hunt.missed <> [hunt.asked | not isRight, hunt.asked `notElem` hunt.missed]
          }
      , if isRight && isNothing before
          then book
          else Map.insert hunt.asked (Srs.review today (if isRight then Good else Again) before) book
      )
  where
    isRight = answer == hunt.asked
    before = Map.lookup hunt.asked book

dueIn :: Day -> Book -> [Text]
dueIn today book = [key | (key, state) <- Map.toList book, state.due <= today]

recalled :: Day -> Text -> Grade -> Book -> Book
recalled today key grade = Map.alter (Just . Srs.review today grade) key

isOver :: Hunt -> Bool
isOver hunt = hunt.total >= rounds
