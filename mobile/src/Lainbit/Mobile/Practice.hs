module Lainbit.Mobile.Practice
  ( Practice (..)
  , Training (..)
  , Round (..)
  , idle
  , trained
  , unfocused
  , speaking
  , focusOf
  , subjectHere
  , topicsHere
  , here
  , boards
  , missedHere
  , isReady
  , missing
  , stocked
  , dealt
  , facing
  , asking
  , replied
  , repliedTo
  , rightsOf
  ) where

import Control.Applicative ((<|>))
import Data.Foldable (toList)
import Data.List (find, partition, sortOn)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe, isJust, listToMaybe)
import Data.Ord (Down (..))
import Data.Text (Text)
import Data.Time.Calendar (Day)
import Lainbit.Exam (Board (..), Chosen (..), Plan (..))
import Lainbit.Questions
  ( Answers
  , Language (English)
  , Question (code)
  , Score (..)
  , Shelf (..)
  , holds
  , isRight
  , missedFrom
  , scores
  )
import Lainbit.Roadmap (Slug, Track (Portuguese))
import Lainbit.Training

data Practice = Practice
  { shelves :: [Shelf]
  , bank :: Map Text [Question]
  , answers :: Answers
  , board :: Maybe Board
  , subject :: Subject
  , focus :: Maybe Focus
  , language :: Language
  , ongoing :: Maybe Round
  }

data Round = Round
  { picks :: [Pick]
  , at :: Int
  , replies :: Map Text Int
  , isTurning :: Bool
  }

data Training
  = OnBoard Board
  | Focusing Focus
  | Reply Int
  | Moving Int
  | Restarting
  | Carding
  deriving stock (Show, Eq)

idle :: Practice
idle =
  Practice
    { shelves = []
    , bank = Map.empty
    , answers = Map.empty
    , board = Nothing
    , subject = Subject Portuguese Nothing
    , focus = Nothing
    , language = English
    , ongoing = Nothing
    }

trained :: Plan -> Training -> Practice -> Practice
trained plan training practice = case training of
  OnBoard board ->
    turned
      practice
        { board = Just board
        , subject = fromMaybe practice.subject (subjectHere practice)
        , focus = Just (kept board)
        }
  Focusing (OnSubject subject) -> turned practice {board = Just (here plan practice), subject, focus = Just (OnSubject subject)}
  Focusing focus -> turned practice {focus = Just (aimed practice.subject focus)}
  Moving step -> practice {ongoing = moved step <$> practice.ongoing}
  Restarting -> practice {ongoing = Nothing}
  _ -> practice
  where
    kept board = case focusOf practice of
      OnSubject subject | subject `notElem` subjects board -> OnSubject (Subject subject.track (Just English))
      focus -> focus
    turned changed
      | place changed == place practice = changed
      | otherwise = changed {ongoing = Nothing}
    place now = (here plan now, focusOf now)
    moved step now = now {at = now.at + step, isTurning = True}

unfocused :: Practice -> Practice
unfocused practice = practice {focus = Nothing, ongoing = Nothing}

speaking :: Language -> Practice -> Practice
speaking spoken practice = practice {language = spoken}

focusOf :: Practice -> Focus
focusOf practice = fromMaybe (OnSubject practice.subject) practice.focus

subjectHere :: Practice -> Maybe Subject
subjectHere = subjectOf . focusOf

boards :: Practice -> [Board]
boards practice = filter (\board -> any ((== board) . (.exam)) practice.shelves) [minBound .. maxBound]

shelvesOf :: Board -> Practice -> [Shelf]
shelvesOf board = filter ((== board) . (.exam)) . (.shelves)

here :: Plan -> Practice -> Board
here plan practice = fromMaybe Inep (find reaches preferred <|> listToMaybe preferred)
  where
    known = boards practice
    preferred = filter (`elem` known) (toList practice.board <> map (.board) plan.exams) <> known
    reaches board = any (covers (focusOf practice)) (shelvesOf board practice)

topicsHere :: Plan -> Practice -> [Slug]
topicsHere plan practice = foldMap (`topicsFor` shelvesOf (here plan practice) practice) (subjectHere practice)

missedHere :: Plan -> Practice -> [Text]
missedHere plan practice = missedFrom (here plan practice) practice.answers

shelvesHere :: Plan -> Practice -> [Shelf]
shelvesHere plan practice =
  sortOn
    (\shelf -> (Down shelf.year, isJust shelf.edition))
    (filter isWanted (shelvesOf (here plan practice) practice))
  where
    focus = focusOf practice
    isWanted shelf
      | focus == OnMissed = holds (missedHere plan practice) shelf
      | otherwise = covers focus shelf

missing :: Plan -> Practice -> [Shelf]
missing plan practice = take 1 others <> withMissed <> drop 1 others
  where
    (withMissed, others) = partition (holds (missedHere plan practice)) (absent plan practice)

absent :: Plan -> Practice -> [Shelf]
absent plan practice = filter ((`Map.notMember` practice.bank) . (.file)) (shelvesHere plan practice)

stocked :: [(Text, [Question])] -> Practice -> Practice
stocked found practice = practice {bank = Map.union (Map.fromList found) practice.bank}

isReady :: Day -> Plan -> Practice -> Bool
isReady today plan practice =
  null left
    || focusOf practice /= OnMissed
      && not (any (holds (missedHere plan practice)) left)
      && length (picksFor today plan practice) >= roundSize
  where
    left = absent plan practice

picksFor :: Day -> Plan -> Practice -> [Pick]
picksFor today plan practice = case focusOf practice of
  OnMissed -> retaken practice.answers questions
  OnTopic _ -> focused today practice.answers questions
  OnSubject _ -> mixed today practice.answers (take commonTopics topics) weak questions
  where
    topics = topicsHere plan practice
    weak = [score.slug | score <- scores practice.answers, isWeak score, score.slug `elem` topics]
    questions =
      [ question
      | shelf <- shelvesHere plan practice
      , question <- Map.findWithDefault [] shelf.file practice.bank
      , fits practice.language (focusOf practice) question
      ]

commonTopics :: Int
commonTopics = 8

isWeak :: Score -> Bool
isWeak score = score.total >= 2 && score.right * 10 < score.total * 7

dealt :: Day -> Plan -> Practice -> Practice
dealt today plan practice =
  practice
    { ongoing =
        Just Round {picks = picksFor today plan practice, at = 0, replies = Map.empty, isTurning = False}
    }

facing :: Round -> Maybe Pick
facing now = listToMaybe (drop now.at now.picks)

asking :: Round -> Maybe Question
asking = fmap (.question) . facing

repliedTo :: Round -> Question -> Maybe Int
repliedTo now question = Map.lookup question.code now.replies

replied :: Question -> Int -> Round -> Round
replied question index now = now {replies = Map.insert question.code index now.replies}

rightsOf :: Round -> Int
rightsOf now =
  length
    [() | pick <- now.picks, fmap (isRight pick.question) (repliedTo now pick.question) == Just True]
