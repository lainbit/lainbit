module Lainbit.Training
  ( Subject (..)
  , Focus (..)
  , subjects
  , subjectName
  , subjectOf
  , aimed
  , covers
  , fits
  , topicsFor
  , Pick (..)
  , roundSize
  , mixed
  , focused
  , retaken
  ) where

import Data.List (sortOn, transpose)
import Data.Map.Strict qualified as Map
import Data.Maybe (isJust, isNothing, listToMaybe)
import Data.Ord (Down (..))
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Time.Calendar (Day)
import Lainbit.Board (Board (..))
import Lainbit.Questions
import Lainbit.Roadmap (Slug, Topic (..), Track (..), trackName)
import Lainbit.Study (topicAt)

data Subject = Subject
  { track :: Track
  , tongue :: Maybe Language
  }
  deriving stock (Show, Read, Eq)

data Focus = OnSubject Subject | OnTopic Slug | OnMissed
  deriving stock (Show, Read, Eq)

subjects :: Board -> [Subject]
subjects board =
  [Subject Portuguese Nothing, Subject Portuguese (Just English)]
    <> [Subject Portuguese (Just Spanish) | board == Inep]
    <> [ Subject track Nothing
       | track <- [SchoolMath, History, Geography, Society, Physics, Chemistry, Biology]
       ]

subjectName :: Subject -> Text
subjectName = \case
  Subject _ (Just English) -> "Inglês"
  Subject _ (Just Spanish) -> "Espanhol"
  Subject Portuguese _ -> "Português"
  Subject track _ -> trackName track

subjectOf :: Focus -> Maybe Subject
subjectOf = \case
  OnSubject subject -> Just subject
  OnTopic slug -> (`Subject` Nothing) <$> trackOf slug
  OnMissed -> Nothing

foreignTopic :: Slug
foreignTopic = "lingua-estrangeira"

trackOf :: Slug -> Maybe Track
trackOf slug = (.track) <$> topicAt slug

aimed :: Subject -> Focus -> Focus
aimed usual = \case
  OnTopic slug
    | slug == foreignTopic ->
        OnSubject (if isJust usual.tongue then usual else Subject Portuguese (Just English))
  focus -> focus

belongs :: Subject -> Slug -> Bool
belongs subject slug
  | isJust subject.tongue = slug == foreignTopic
  | otherwise = slug /= foreignTopic && trackOf slug == Just subject.track

covers :: Focus -> Shelf -> Bool
covers focus shelf = case focus of
  OnSubject subject ->
    any (belongs subject) (Map.keys shelf.topics)
      && (subject.tongue /= Just Spanish || shelf.exam == Inep)
  OnTopic slug -> Map.member slug shelf.topics
  OnMissed -> True

fits :: Language -> Focus -> Question -> Bool
fits language focus question = case focus of
  OnSubject subject ->
    any (belongs subject) question.topics
      && (isNothing subject.tongue || subject.tongue == question.language)
  OnTopic slug ->
    slug `elem` question.topics
      && (question.exam /= Inep || maybe True (== language) question.language)
  OnMissed -> True

topicsFor :: Subject -> [Shelf] -> [Slug]
topicsFor subject = filter (belongs subject) . map fst . sortOn (Down . snd) . Map.toAscList . topicsOn

data Pick = Pick
  { question :: Question
  , wasMissed :: Bool
  }
  deriving stock (Show, Eq)

roundSize, missedShare, weakShare :: Int
roundSize = 10
missedShare = 3
weakShare = 3

mixed :: Day -> Answers -> [Slug] -> [Slug] -> [Question] -> [Pick]
mixed today answers common weak questions = take roundSize (chosen <> map new (without chosen (fresh <> known)))
  where
    fresh = filter (not . isKnown answers) questions
    known = oldest answers (filter (isKnown answers) questions)
    missed = take missedShare (oldest answers (filter (isDue today answers) questions))
    weakOnes = spread weakShare weak fresh
    commonOnes = spread (roundSize - length missed - length weakOnes) (filter (`notElem` weak) common) fresh
    chosen = concat (transpose [map new commonOnes, map again missed, map new weakOnes])

focused :: Day -> Answers -> [Question] -> [Pick]
focused today answers questions = take roundSize (missed <> map new (fresh <> without missed known))
  where
    missed = map again (take missedShare (filter (isDue today answers) questions))
    fresh = filter (not . isKnown answers) questions
    known = oldest answers (filter (isKnown answers) questions)

retaken :: Answers -> [Question] -> [Pick]
retaken answers = map again . take roundSize . oldest answers . filter (isMissed answers)

new, again :: Question -> Pick
new question = Pick {question, wasMissed = False}
again question = Pick {question, wasMissed = True}

isKnown, isMissed :: Answers -> Question -> Bool
isKnown answers question = Map.member question.code answers
isMissed answers question = maybe False (not . (.right)) (Map.lookup question.code answers)

isDue :: Day -> Answers -> Question -> Bool
isDue today answers question = isMissed answers question && dayOf answers question /= Just today

dayOf :: Answers -> Question -> Maybe Day
dayOf answers question = (.day) <$> Map.lookup question.code answers

oldest :: Answers -> [Question] -> [Question]
oldest answers = sortOn (dayOf answers)

without :: [Pick] -> [Question] -> [Question]
without picks = filter ((`Set.notMember` taken) . (.code))
  where
    taken = Set.fromList (map (.question.code) picks)

spread :: Int -> [Slug] -> [Question] -> [Question]
spread amount topics questions = take amount (concat (transpose (map pile topics)))
  where
    pile slug = take amount (filter ((== Just slug) . listToMaybe . (.topics)) questions)
