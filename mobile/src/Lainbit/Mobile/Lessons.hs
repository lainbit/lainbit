module Lainbit.Mobile.Lessons
  ( Slice (..)
  , trackKey
  , pathTopics
  , computing
  , statusOf
  , nextOnPath
  , nextLesson
  , lessonsIn
  , watched
  , minutesOf
  , slices
  , currentSlice
  , isUnfolded
  , itemPage
  , studiesOf
  , isStudying
  , courseOf
  ) where

import Data.List (find)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe, listToMaybe, mapMaybe)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import Lainbit.Curriculum (essentials)
import Lainbit.Lessons (lessonsOf)
import Lainbit.Mobile.Model
import Lainbit.Mobile.Studies (Studies (..), only)
import Lainbit.Mobile.Syllabus (Syllabus (..))
import Lainbit.Notes (PageName)
import Lainbit.Parts (Part (..), partsOf)
import Lainbit.Roadmap
  ( Course (Computing, Enem)
  , Lesson (..)
  , Status (..)
  , Topic (..)
  , Track (..)
  , trackCourse
  )
import Lainbit.Study qualified as Study

trackKey :: Track -> Text
trackKey = T.pack . show

pathTopics :: [Topic]
pathTopics = mapMaybe Study.topicAt essentials

computing :: [Track]
computing = [Foundations .. Career]

statusOf :: Model -> Topic -> Status
statusOf model = Study.statusIn model.progress

nextOnPath :: Model -> Maybe Topic
nextOnPath model = listToMaybe (having Learning <> having Available)
  where
    having status = filter ((== status) . statusOf model) pathTopics

lessonsIn :: Model -> Topic -> [Lesson]
lessonsIn model topic = concatMap (\s -> s.lessons) (slices model topic)

nextLesson :: Model -> Topic -> Maybe (Int, Lesson)
nextLesson model topic = find (not . watched model . snd) (zip [1 ..] (lessonsIn model topic))

watched :: Model -> Lesson -> Bool
watched model lesson = Map.member lesson.url model.watches

minutesOf :: Topic -> Int
minutesOf topic = sum (map (\l -> l.minutes) (lessonsOf topic.slug))

data Slice = Slice
  { name :: Text
  , goals :: [Text]
  , lessons :: [Lesson]
  }

slices :: Model -> Topic -> [Slice]
slices model topic = own <> practice <> extra
  where
    parts = partsOf topic.slug
    lessons = lessonsOf topic.slug
    arrange = Study.arranged (Map.lookup (trackKey topic.track) model.teachers)
    grouped = Set.fromList (concatMap (\p -> p.goals) parts)
    covered = Set.fromList (concatMap (\p -> p.lessons) parts)
    own =
      [ Slice
          p.name
          [g | g <- topic.goals, g `elem` p.goals]
          (arrange [l | l <- lessons, l.url `elem` p.lessons])
      | p <- parts
      ]
    loose = [g | g <- topic.goals, not (Set.member g grouped)]
    practice = [Slice "Na prática" loose [] | not (null loose)]
    spare = [l | l <- lessons, not (Set.member l.url covered)]
    extra = [Slice extraName [] (arrange spare) | not (null spare)]
    extraName = if length spare == length lessons then "Aulas" else "Mais aulas"

currentSlice :: Model -> Topic -> Maybe Text
currentSlice model topic = (.name) <$> find isCurrent (slices model topic)
  where
    done = Study.goalsDone model.progress topic
    isCurrent slice = case nextLesson model topic of
      Just (_, next) -> next.url `elem` map (.url) slice.lessons
      Nothing -> any (`Set.notMember` done) slice.goals

isUnfolded :: Model -> Topic -> Text -> Bool
isUnfolded model topic name =
  fromMaybe
    (currentSlice model topic == Just name)
    (Map.lookup (topic.slug, name) model.syllabus.parts)

itemPage :: Topic -> Text -> PageName
itemPage topic item = topic.title <> ", " <> item

studiesOf :: Model -> Studies
studiesOf model = fromMaybe (only Enem) model.studies

isStudying :: Model -> Course -> Bool
isStudying model course = course `elem` (studiesOf model).courses

courseOf :: Screen -> Maybe Course
courseOf = \case
  Vestibular _ -> Just Enem
  Discipline slug -> trackCourse . (.track) <$> Study.topicAt slug
  Course -> Just Computing
  Areas _ -> Just Computing
  Projects -> Just Computing
  _ -> Nothing
