module Lainbit.Mobile.Practice
  ( Practice (..)
  , Training (..)
  , idle
  , trained
  , here
  , stocked
  , dealt
  , shelvesHere
  , boards
  , pool
  , languages
  , facing
  , following
  ) where

import Control.Applicative ((<|>))
import Control.Monad (mfilter)
import Data.List (find, partition)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe, listToMaybe, mapMaybe)
import Data.Text (Text)
import Lainbit.Exam (Board (..), Plan)
import Lainbit.Exam qualified as Exam
import Lainbit.Questions (Answers, Area (..), Language (..), Question, Shelf, tracksOf, weakest)
import Lainbit.Questions qualified as Questions
import Lainbit.Roadmap (Slug, Track)

data Practice = Practice
  { shelves :: [Shelf]
  , loaded :: Maybe ((Board, Area), [Question])
  , answers :: Answers
  , board :: Maybe Board
  , area :: Maybe Area
  , topic :: Maybe Slug
  , year :: Maybe Int
  , onlyWrong :: Bool
  , language :: Language
  , order :: [Text]
  , picked :: Maybe Int
  , turns :: Int
  }

data Training
  = OnBoard Board
  | OnArea Area
  | OnTrack Track
  | OnTopic (Maybe Slug)
  | OnYear (Maybe Int)
  | OnlyWrong
  | Speaking Language
  | Reply Int
  | Following
  | Carding

idle :: Practice
idle =
  Practice
    { shelves = []
    , loaded = Nothing
    , answers = Map.empty
    , board = Nothing
    , area = Nothing
    , topic = Nothing
    , year = Nothing
    , onlyWrong = False
    , language = English
    , order = []
    , picked = Nothing
    , turns = 0
    }

trained :: Training -> Practice -> Practice
trained training practice = case training of
  OnBoard board ->
    practice
      { board = Just board
      , year = Nothing
      , topic = mfilter (const (any (covers practice.topic) (shelvesOf board practice))) practice.topic
      }
  OnArea area -> practice {area = Just area, topic = Nothing}
  OnTrack track -> practice {area = find ((track `elem`) . tracksOf) [minBound .. maxBound], topic = Nothing}
  OnTopic Nothing -> practice {topic = Nothing}
  OnTopic topic ->
    practice
      { topic
      , area = Nothing
      , year = Nothing
      , board = mfilter (any (covers topic) . (`shelvesOf` practice)) practice.board
      }
  OnYear year -> practice {year}
  OnlyWrong -> practice {onlyWrong = not practice.onlyWrong}
  Speaking language -> practice {language}
  _ -> practice

covers :: Maybe Slug -> Shelf -> Bool
covers topic shelf = maybe False (`Map.member` shelf.topics) topic

shelvesOf :: Board -> Practice -> [Shelf]
shelvesOf board = filter ((== board) . (.exam)) . (.shelves)

boards :: Practice -> [Board]
boards practice = filter (\board -> any ((== board) . (.exam)) practice.shelves) [minBound .. maxBound]

here :: Plan -> Practice -> (Board, Area)
here plan practice = (board, area)
  where
    known = boards practice
    preferred = filter (`elem` known) (map (.board) plan.exams) <> known
    board =
      fromMaybe Inep $
        mfilter (`elem` known) practice.board
          <|> find (any (covers practice.topic) . (`shelvesOf` practice)) preferred
          <|> listToMaybe preferred
    own = shelvesOf board practice
    areas = map (.area) own
    topical = (.area) <$> find (covers practice.topic) own
    wanted = fromMaybe Letters (practice.area <|> topical <|> weakest plan)
    area = fromMaybe wanted (find (== wanted) areas <|> listToMaybe areas)

shelvesHere :: Plan -> Practice -> [Shelf]
shelvesHere plan practice = filter ((== area) . (.area)) (shelvesOf board practice)
  where
    (board, area) = here plan practice

stocked :: (Board, Area) -> [Question] -> Practice -> Practice
stocked place questions practice = practice {loaded = Just (place, questions)}

languages :: Practice -> [Language]
languages practice = filter (`elem` mapMaybe (.language) (questionsOf practice)) [minBound .. maxBound]

questionsOf :: Practice -> [Question]
questionsOf = foldMap snd . (.loaded)

pool :: Practice -> [Question]
pool practice = filter fits questions
  where
    questions = questionsOf practice
    isChoosing = length (languages practice) > 1
    fits question =
      maybe True (`elem` question.topics) practice.topic
        && (not isChoosing || maybe True (== practice.language) question.language)
        && maybe True (== question.year) practice.year
        && (not practice.onlyWrong || maybe False (not . (.right)) (Map.lookup question.code practice.answers))

dealt :: Practice -> Practice
dealt practice = practice {order = map (.code) (fresh <> seen), picked = Nothing, turns = 0}
  where
    (seen, fresh) = partition ((`Map.member` practice.answers) . (.code)) (pool practice)

facing :: Practice -> Maybe Question
facing practice = do
  code <- listToMaybe practice.order
  find ((== code) . (.code)) (questionsOf practice)

following :: Practice -> Practice
following practice
  | null rest = (dealt practice) {turns = practice.turns + 1}
  | otherwise = practice {order = rest, picked = Nothing, turns = practice.turns + 1}
  where
    rest = drop 1 practice.order
