module Lainbit.Progress
  ( Progress (..)
  , Mark (..)
  , TopicProgress (..)
  , emptyProgress
  , learnedTopics
  , topicsInProgress
  , updateTopic
  , recordReview
  , recordNote
  , renameCards
  , xp
  , levelFor
  , levelStart
  , currentStreak
  ) where

import Data.Aeson (FromJSON, ToJSON)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import Data.Time.Calendar (Day, addDays)
import GHC.Generics (Generic)
import Lainbit.Roadmap (Slug)
import Lainbit.Srs (CardState, Grade, newCard)
import Lainbit.Srs qualified as Srs

data Mark = Studying | Done
  deriving stock (Show, Eq, Generic)
  deriving anyclass (ToJSON, FromJSON)

data TopicProgress = TopicProgress
  { mark :: Maybe Mark
  , doneGoals :: Set Text
  }
  deriving stock (Show, Eq, Generic)
  deriving anyclass (ToJSON, FromJSON)

data Progress = Progress
  { topics :: Map Slug TopicProgress
  , cards :: Map Text CardState
  , activity :: Map Day Int
  , reviews :: Int
  }
  deriving stock (Show, Eq, Generic)
  deriving anyclass (ToJSON, FromJSON)

emptyProgress :: Progress
emptyProgress = Progress {topics = Map.empty, cards = Map.empty, activity = Map.empty, reviews = 0}

learnedTopics :: Progress -> Set Slug
learnedTopics p = Map.keysSet (Map.filter ((== Just Done) . (.mark)) p.topics)

topicsInProgress :: Progress -> Set Slug
topicsInProgress p = Map.keysSet (Map.filter started p.topics)
  where
    started :: TopicProgress -> Bool
    started t = t.mark /= Just Done && (t.mark == Just Studying || not (Set.null t.doneGoals))

updateTopic :: Day -> Slug -> TopicProgress -> Progress -> Progress
updateTopic today slug new p =
  Progress
    { topics = Map.insert slug new p.topics
    , cards = p.cards
    , activity = if gained > 0 then Map.insertWith (+) today gained p.activity else p.activity
    , reviews = p.reviews
    }
  where
    old = Map.findWithDefault (TopicProgress Nothing Set.empty) slug p.topics
    gained = Set.size (new.doneGoals `Set.difference` old.doneGoals) + newlyLearned
    newlyLearned = if new.mark == Just Done && old.mark /= Just Done then 1 else 0

recordReview :: Day -> Text -> Grade -> Progress -> Progress
recordReview today card grade p =
  Progress
    { topics = p.topics
    , cards = Map.insert card (Srs.review today grade state) p.cards
    , activity = Map.insertWith (+) today 1 p.activity
    , reviews = p.reviews + 1
    }
  where
    state = Map.findWithDefault (newCard today) card p.cards

recordNote :: Day -> Progress -> Progress
recordNote today p =
  Progress
    { topics = p.topics
    , cards = p.cards
    , activity = Map.insertWith max today 1 p.activity
    , reviews = p.reviews
    }

renameCards :: Text -> Text -> Progress -> Progress
renameCards old new p =
  Progress
    { topics = p.topics
    , cards = Map.mapKeys (\key -> maybe key (new <>) (T.stripPrefix old key)) p.cards
    , activity = p.activity
    , reviews = p.reviews
    }

xp :: Progress -> Int
xp p = 100 * Set.size (learnedTopics p) + 10 * goalsDone + 2 * p.reviews
  where
    goalsDone = sum (Set.size . (.doneGoals) <$> Map.elems p.topics)

levelStart :: Int -> Int
levelStart n = 100 * (n - 1) * (n - 1)

levelFor :: Int -> Int
levelFor points = until (\n -> levelStart (n + 1) > points) (+ 1) 1

currentStreak :: Day -> Progress -> Int
currentStreak today p = length (takeWhile active (iterate (addDays (-1)) start))
  where
    active d = Map.findWithDefault 0 d p.activity > 0
    start = if active today then today else addDays (-1) today
