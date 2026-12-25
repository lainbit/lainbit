module Lainbit.Mobile.Examiner
  ( rehearse
  , preparing
  ) where

import Data.Foldable (find)
import Data.Map.Strict qualified as Map
import Data.Maybe (catMaybes, mapMaybe)
import Data.Text qualified as T
import Data.Time.Calendar (Day)
import Data.Time.Clock (getCurrentTime)
import Lainbit.Exam (Board (..), Plan (..))
import Lainbit.Exam qualified as Exam
import Lainbit.Mobile.Admission (Admission (..), listed)
import Lainbit.Mobile.Clock qualified as Clock
import Lainbit.Mobile.Footsteps
import Lainbit.Mobile.Model
import Lainbit.Mobile.Practice (Practice (..), speaking)
import Lainbit.Mobile.Rehearsal
import Lainbit.Mock
import Lainbit.Questions (Question (..), Shelf (..), answered, drillOf)
import Lainbit.Scale (Items)
import Lainbit.Sitting
import Native.Runtime (Device)

rehearse :: Step -> Model -> IO (Model, Maybe Corner)
rehearse step model = case step of
  Speaking language -> staying <$> keepPractice model {practice = speaking language model.practice}
  Keeping
    | Just draft <- rehearsal.draft
    , isCountable draft.counts -> do
        (today, _) <- moment
        staying
          <$> replanning (\plan -> plan {mocks = plan.mocks <> [kept today draft plan]}) (calmed Dropping)
  Aiming goal -> staying <$> replanning (\plan -> plan {goals = Map.insert board goal plan.goals}) model
  Erasing number ->
    staying
      <$> replanning
        (\plan -> plan {mocks = filter ((/= number) . (.number)) plan.mocks})
        (calmed (Deleting Nothing))
  Beginning choice | Just year <- yearOf board model.practice.shelves rehearsal -> do
    now <- getCurrentTime
    planned <- sitting (const (Just (begun board year model.practice.language choice))) model
    timed <-
      keepClock
        (Just (Clock.set (titleOf board year choice.areas) (ToScreen (Vestibular Taking)) choice.minutes now))
        planned
    pure (timed, Just Taking)
  Picking code option -> staying <$> sitting (fmap (picking code option)) model
  Flagging code -> staying <$> sitting (fmap (flagging code)) model
  Facing index -> staying <$> sitting (fmap (\now -> now {at = index})) (calmed step)
  HandIn
    | Just now <- model.exam.sitting
    , Just sheet <- rehearsal.sheet -> do
        (today, _) <- moment
        let mock = graded today now sheet.questions sheet.items model.exam.mocks
            given = mapMaybe (\question -> (question,) <$> Map.lookup question.code now.paper.chosen) sheet.questions
        remembered <- keepAnswers (\answers -> foldl' (recalling today) answers given) model
        planned <- replanning (handed today mock given) remembered
        stopped <- keepClock Nothing planned
        pure (stopped {screens = [Vestibular Mocks]}, Just (Result mock.number))
  Leave -> do
    left <- sitting (const Nothing) model >>= keepClock Nothing
    pure (left {screens = []}, Just Mocks)
  _ -> pure (staying (calmed step))
  where
    rehearsal = model.rehearsal
    board = boardOf model.exam rehearsal
    staying = (,Nothing)
    calmed change = model {rehearsal = rehearsed model.exam change rehearsal}
    sitting change = replanning (\plan -> plan {sitting = change plan.sitting})
    recalling today answers (question, option) = answered today question option answers
    kept today draft plan =
      (noted today board (T.strip draft.title) parts plan.mocks)
        { essay = if draft.mark > 0 then Just draft.mark else Nothing
        , scores = if board == Inep then foldMap (`counted` parts) rehearsal.scale else Map.empty
        }
      where
        parts = filter ((> 0) . (.right)) draft.counts

handed :: Day -> Mock -> [(Question, Int)] -> Plan -> Plan
handed today mock given plan =
  foldl' (flip Exam.drilled) settled (mapMaybe (uncurry (drillOf today)) given)
  where
    settled = plan {mocks = plan.mocks <> [mock], sitting = Nothing}

preparing :: Device -> Model -> IO Model
preparing device model = case model.screens of
  Vestibular Mocks : _ | Nothing <- model.rehearsal.scale -> do
    scale <- newest (yearsOf Inep model.practice.shelves)
    pure model {rehearsal = model.rehearsal {scale}}
  Vestibular Sisu : _ | Nothing <- model.admission.catalogue -> do
    table <- bundled device "sisu/2026.json"
    pure model {admission = listed table model.admission}
  Vestibular Taking : _ | Just now <- model.exam.sitting -> laid now.board now.paper
  Vestibular (Result number) : _
    | Just mock <- find ((== number) . (.number)) model.exam.mocks
    , Just paper <- mock.taken ->
        laid mock.board paper >>= scoring mock paper
  _ -> pure model
  where
    newest [] = pure Nothing
    newest (year : older) = itemsOf device year >>= maybe (newest older) (pure . Just)
    laid board paper
      | maybe False (isAbout board paper) model.rehearsal.sheet = pure model
      | otherwise = do
          found <-
            traverse
              (bundled device . ("questions/" <>) . (.file))
              (shelvesFor board paper model.practice.shelves)
          items <- if board == Inep then itemsOf device paper.year else pure Nothing
          let sheet = Sheet {board, paper, questions = ordered paper (concat (catMaybes found)), items}
          pure model {rehearsal = model.rehearsal {sheet = Just sheet}}

scoring :: Mock -> Taken -> Model -> IO Model
scoring mock paper model
  | Map.null mock.scores
  , Just sheet <- model.rehearsal.sheet
  , Just items <- sheet.items =
      replanning
        (\plan -> plan {mocks = map (scored (estimated items paper sheet.questions)) plan.mocks})
        model
  | otherwise = pure model
  where
    scored scores one = if one.number == mock.number then one {scores} else one

itemsOf :: Device -> Int -> IO (Maybe Items)
itemsOf device year = bundled device ("questions/vestibular/enem/" <> T.pack (show year) <> "/items.json")
