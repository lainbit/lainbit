module Lainbit.Study
  ( Tally (..)
  , tallies
  , statusIn
  , topicAt
  , topicNamed
  , topicsOf
  , nextTopic
  , before
  , after
  , goalsDone
  , toggled
  , marked
  , restarted
  , changeTopic
  , dueOn
  , Plan (..)
  , planFor
  , learnMore
  , moreAtOnce
  , requeue
  , heatmapDays
  , heat
  , activityOn
  , teachersOf
  , arranged
  , duration
  ) where

import Data.List (nub, partition, sortOn)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe, listToMaybe)
import Data.Ord (Down (..))
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import Data.Time.Calendar (Day, DayOfWeek (Monday), addDays, dayOfWeek)
import Lainbit.Curriculum (curriculum, stepOf)
import Lainbit.Lessons (lessonsOf)
import Lainbit.Notes (Card (..), Page, allCards)
import Lainbit.Progress (Mark (..), Progress (..), TopicProgress (..))
import Lainbit.Progress qualified as Progress
import Lainbit.Roadmap
  ( Course
  , Lesson (..)
  , Slug
  , Status (..)
  , Topic (..)
  , Track
  , statusOf
  , trackCourse
  )
import Lainbit.Srs (Grade (Again))
import Lainbit.Srs qualified as Srs

data Tally = Tally
  { track :: Track
  , learned :: Int
  , total :: Int
  }
  deriving stock (Show, Eq)

tallies :: Progress -> [Tally]
tallies progress = map tally [minBound .. maxBound]
  where
    known = Progress.learnedTopics progress
    tally track =
      let slugs = map (.slug) (topicsOf track)
       in Tally {track = track, learned = length (filter (`Set.member` known) slugs), total = length slugs}

statusIn :: Progress -> Topic -> Status
statusIn progress = statusOf (Progress.learnedTopics progress) (Progress.topicsInProgress progress)

topicAt :: Slug -> Maybe Topic
topicAt slug = Map.lookup slug bySlug

topicNamed :: Text -> Maybe Topic
topicNamed title = Map.lookup title byTitle

bySlug, byTitle :: Map Text Topic
bySlug = Map.fromList [(t.slug, t) | t <- curriculum]
byTitle = Map.fromList [(t.title, t) | t <- curriculum]

topicsOf :: Track -> [Topic]
topicsOf track = filter ((== track) . (.track)) curriculum

nextTopic :: Course -> Progress -> Maybe Topic
nextTopic course progress = listToMaybe (withStatus Learning <> withStatus Available)
  where
    inCourse = sortOn place (filter ((== course) . trackCourse . (.track)) curriculum)

    place :: Topic -> Int
    place topic = fromMaybe maxBound (stepOf topic.slug)

    withStatus status = filter ((== status) . statusIn progress) inCourse

before, after :: Topic -> [Topic]
before topic = filter ((`elem` topic.prereqs) . (.slug)) curriculum
after topic = filter ((topic.slug `elem`) . (.prereqs)) curriculum

goalsDone :: Progress -> Topic -> Set Text
goalsDone progress topic = maybe Set.empty (.doneGoals) (Map.lookup topic.slug progress.topics)

toggled :: Text -> Topic -> Progress -> TopicProgress
toggled goal topic progress =
  TopicProgress
    { mark = Just (if statusIn progress topic == Learned then Done else Studying)
    , doneGoals = if goal `Set.member` done then Set.delete goal done else Set.insert goal done
    }
  where
    done = goalsDone progress topic

marked :: Mark -> Topic -> Progress -> TopicProgress
marked mark topic progress = TopicProgress {mark = Just mark, doneGoals = goalsDone progress topic}

restarted :: TopicProgress
restarted = TopicProgress {mark = Nothing, doneGoals = Set.empty}

changeTopic :: Day -> Topic -> TopicProgress -> Progress -> Progress
changeTopic today topic new = Progress.updateTopic today topic.slug valid
  where
    valid =
      TopicProgress
        { mark = new.mark
        , doneGoals = Set.intersection (Set.fromList topic.goals) new.doneGoals
        }

dueOn :: Day -> Progress -> [Page] -> [Card]
dueOn today progress pages = returning <> new
  where
    (returning, new) = dueAndNew today progress pages

data Plan = Plan
  { queue :: [Card]
  , waiting :: Int
  }
  deriving stock (Show, Eq)

planFor :: Day -> Progress -> [Page] -> Plan
planFor today progress pages = Plan {queue = returning <> offered, waiting = length held}
  where
    (returning, new) = dueAndNew today progress pages
    (offered, held) = splitAt (newPerDay + Progress.allowedOn today progress - started) new
    started = length (filter ((== Just today) . (.born)) (Map.elems progress.cards))

learnMore :: Day -> Progress -> Progress
learnMore today = Progress.allowMore today moreAtOnce

newPerDay, moreAtOnce :: Int
newPerDay = 15
moreAtOnce = 10

dueAndNew :: Day -> Progress -> [Page] -> ([Card], [Card])
dueAndNew today progress pages =
  (map fst (sortOn (Down . Srs.overdue today . snd) known), [card | (card, Nothing) <- due])
  where
    known = [(card, state) | (card, Just state) <- due]
    due =
      [ (card, state)
      | card <- allCards pages
      , let state = Map.lookup card.cardId progress.cards
      , maybe True (Srs.isDue today) state
      ]

requeue :: Grade -> [Card] -> [Card]
requeue grade = \case
  card : rest
    | grade == Again -> rest <> [card]
    | otherwise -> rest
  [] -> []

heatmapDays :: Day -> [Day]
heatmapDays today = [addDays (negate (7 * 25)) monday .. today]
  where
    monday = until ((== Monday) . dayOfWeek) (addDays (-1)) today

activityOn :: Progress -> Day -> Int
activityOn progress day = Map.findWithDefault 0 day progress.activity

heat :: Int -> Int
heat count
  | count == 0 = 0
  | count < 3 = 1
  | count < 8 = 2
  | count < 20 = 3
  | otherwise = 4

teachersOf :: Track -> [Text]
teachersOf track = nub [lesson.teacher | topic <- topicsOf track, lesson <- lessonsOf topic.slug]

arranged :: Maybe Text -> [Lesson] -> [Lesson]
arranged favourite lessons = chosen <> others
  where
    (chosen, others) = partition ((== favourite) . Just . (.teacher)) lessons

duration :: Int -> Text
duration minutes
  | minutes < 60 = number minutes <> " min"
  | rest == 0 = number hours <> " h"
  | otherwise = number hours <> " h " <> number rest
  where
    (hours, rest) = minutes `divMod` 60
    number = T.pack . show
