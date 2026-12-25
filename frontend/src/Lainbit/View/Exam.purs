module Lainbit.View.Exam (mkExam) where

import Prelude

import Lainbit.Route (Corner(..))
import Lainbit.View.Exam.Anatomy (mkAnatomy)
import Lainbit.View.Exam.Dates (mkDates)
import Lainbit.View.Exam.Desk (Desk)
import Lainbit.View.Exam.Essay (mkEssay)
import Lainbit.View.Exam.Essays (mkEssays)
import Lainbit.View.Exam.Mocks (mkMocks)
import Lainbit.View.Exam.Questions (mkQuestions)
import Lainbit.View.Exam.Setup (mkSetup)
import Lainbit.View.Exam.Sisu (mkSisu)
import Lainbit.View.Exam.Sitting (mkSitting)
import Lainbit.View.Exam.Subjects (mkSubjects)
import Lainbit.View.Exam.Timer (mkTimer)
import Lainbit.View.Exam.Today (today)
import Lainbit.View.Exam.Week (mkWeek)
import Effect (Effect)
import React.Basic (JSX)

mkExam :: Effect (Corner -> Desk -> JSX)
mkExam = do
  week <- mkWeek
  subjects <- mkSubjects
  essays <- mkEssays
  essay <- mkEssay
  mocks <- mkMocks
  questions <- mkQuestions
  setup <- mkSetup
  sitting <- mkSitting
  sisu <- mkSisu
  dates <- mkDates
  timer <- mkTimer
  anatomy <- mkAnatomy
  pure \corner desk -> case corner of
    Today | desk.plan.ready -> today (timer unit) desk
    Week | desk.plan.ready -> week desk
    Subjects -> subjects desk
    Essays -> essays desk
    EssayOn id -> essay { timer: timer unit, desk, id }
    Mocks -> mocks desk
    Sitting id -> sitting { desk, timer: timer unit, id }
    Sisu -> sisu desk
    Anatomy -> anatomy { touch: desk.touch }
    Dates -> dates desk
    Questions topic -> questions { desk, topic }
    _ -> setup desk
