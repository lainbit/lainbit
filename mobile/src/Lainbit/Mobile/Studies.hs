module Lainbit.Mobile.Studies
  ( Studies (..)
  , offered
  , only
  , former
  , toggled
  , current
  ) where

import Data.List (delete)
import Data.Maybe (fromMaybe, listToMaybe)
import Lainbit.Roadmap (Course (..))

data Studies = Studies
  { courses :: [Course]
  , latest :: Course
  }
  deriving stock (Show, Read, Eq)

offered :: [Course]
offered = [Enem, Computing, CivilService]

only :: Course -> Studies
only course = Studies {courses = [course], latest = course}

former :: Studies
former = Studies {courses = [Enem, Computing], latest = Computing}

toggled :: Course -> Studies -> Studies
toggled course studies
  | studies.courses == [course] = studies
  | course `elem` studies.courses = studies {courses = delete course studies.courses}
  | otherwise = studies {courses = filter (`elem` course : studies.courses) offered}

current :: Studies -> Course
current studies
  | studies.latest `elem` studies.courses = studies.latest
  | otherwise = fromMaybe studies.latest (listToMaybe studies.courses)
