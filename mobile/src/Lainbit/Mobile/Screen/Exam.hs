module Lainbit.Mobile.Screen.Exam
  ( exam
  , shownAt
  ) where

import Data.Maybe (isNothing)
import Lainbit.Exam (Plan (..))
import Lainbit.Mobile.Model
import Lainbit.Mobile.Screen.Exam.Anatomy (anatomy)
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
exam model corner' = case shownAt model corner' of
  Subjects -> subjectList model
  Essays -> essays model
  Composing wanted -> composing model wanted
  Mocks -> mocking model
  Taking -> taking model
  Result wanted -> result model wanted
  Questions -> questions model
  Sisu -> sisu model
  Dates -> dates model
  Anatomy -> anatomy model
  Today -> todayPlan model
  Week -> weekPlan model
  Setup -> setup model

shownAt :: Model -> Corner -> Corner
shownAt model corner'
  | isNothing model.exam.started, corner' `elem` [Today, Week] = Setup
  | otherwise = corner'
