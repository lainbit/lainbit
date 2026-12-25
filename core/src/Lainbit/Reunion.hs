module Lainbit.Reunion
  ( progressOf
  , planOf
  , answersOf
  ) where

import Data.List (find, nub)
import Data.Map.Strict qualified as Map
import Data.Maybe (isJust, isNothing)
import Data.Text qualified as T
import Lainbit.Essay (Essay (..), Theme (..))
import Lainbit.Essay qualified as Essay
import Lainbit.Exam (Kept (..), Plan (..))
import Lainbit.Mock (Mock (..))
import Lainbit.Mock qualified as Mock
import Lainbit.Progress (Mark (..), Progress (..), TopicProgress (..))
import Lainbit.Questions (Answer (..), Answers)
import Lainbit.Srs (CardState (..))

progressOf :: Progress -> Progress -> Progress
progressOf own copy =
  Progress
    { topics = Map.unionWith strongest own.topics copy.topics
    , cards = Map.unionWith later own.cards copy.cards
    , activity = Map.unionWith max own.activity copy.activity
    , reviews = max own.reviews copy.reviews
    , extra = own.extra
    }
  where
    later mine theirs = if theirs.due > mine.due then theirs else mine
    strongest mine theirs =
      TopicProgress
        { mark = find ((`elem` [mine.mark, theirs.mark]) . Just) [Done, Studying]
        , doneGoals = mine.doneGoals <> theirs.doneGoals
        }

planOf :: Plan -> Plan -> Plan
planOf own copy =
  base
    { kept = Map.unionWith later own.kept copy.kept
    , goals = Map.union own.goals copy.goals
    , written = own.written <> copy.written
    , rehearsed = own.rehearsed <> copy.rehearsed
    , drills = nub (own.drills <> copy.drills)
    , essays = foldl' withEssay own.essays copy.essays
    , mocks = foldl' withMock own.mocks copy.mocks
    , dates = nub (own.dates <> copy.dates)
    , sitting = own.sitting
    , current = own.current
    }
  where
    base = if isJust own.started then own else copy
    later mine theirs = if theirs.state.seen > mine.state.seen then theirs else mine

withEssay :: [Essay] -> Essay -> [Essay]
withEssay essays theirs
  | any (`covers` theirs) essays = essays
  | Just mine <- find (theirs `covers`) essays =
      [if one.number == mine.number then theirs {Essay.number = mine.number} else one | one <- essays]
  | otherwise = essays <> [theirs {Essay.number = 1 + maximum (0 : map (.number) essays)}]

covers :: Essay -> Essay -> Bool
covers fuller other =
  (fuller.day, fuller.theme.title) == (other.day, other.theme.title)
    && other.text `T.isPrefixOf` fuller.text
    && (all (T.null . T.strip) other.answers || other.answers == fuller.answers)
    && (Map.null other.marks || other.marks == fuller.marks)
    && (isNothing other.finished || other.finished == fuller.finished)

withMock :: [Mock] -> Mock -> [Mock]
withMock mocks theirs
  | any same mocks = mocks
  | otherwise = mocks <> [theirs {Mock.number = number}]
  where
    number = 1 + maximum (0 : map (.number) mocks)
    same mine = mine {Mock.number = 0} == theirs {Mock.number = 0}

answersOf :: Answers -> Answers -> Answers
answersOf = Map.unionWith joined
  where
    joined mine theirs = newer {carded = mine.carded || theirs.carded}
      where
        newer = if theirs.day > mine.day then theirs else mine
