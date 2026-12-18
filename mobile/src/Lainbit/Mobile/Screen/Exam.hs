module Lainbit.Mobile.Screen.Exam
  ( exam
  ) where

import Data.Maybe (isJust)
import Lainbit.Exam (Plan (..))
import Lainbit.Mobile.Model
import Lainbit.Mobile.Screen.Exam.Dates (dates)
import Lainbit.Mobile.Screen.Exam.Essay (composing)
import Lainbit.Mobile.Screen.Exam.Essays (essays)
import Lainbit.Mobile.Screen.Exam.Mocks (mocking)
import Lainbit.Mobile.Screen.Exam.Questions (questions)
import Lainbit.Mobile.Screen.Exam.Result (result)
import Lainbit.Mobile.Screen.Exam.Setup (setup)
import Lainbit.Mobile.Screen.Exam.Sisu (sisu)
import Lainbit.Mobile.Screen.Exam.Subjects (subjectList)
import Lainbit.Mobile.Screen.Exam.Taking (taking)
import Lainbit.Mobile.Screen.Exam.Today (todayPlan)
import Lainbit.Mobile.Screen.Exam.Week (weekPlan)
import Native.View

exam :: Model -> Corner -> View Msg
exam model = \case
  Subjects -> subjectList model
  Essays -> essays model
  Composing wanted -> composing model wanted
  Mocks -> mocking model
  Taking -> taking model
  Result wanted -> result model wanted
  Questions -> questions model
  Sisu -> sisu model
  Dates -> dates model
  Today | isPlanned -> todayPlan model
  Week | isPlanned -> weekPlan model
  _ -> setup model
  where
    isPlanned = isJust model.exam.started
