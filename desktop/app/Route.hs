module Route (Route (..)) where

import Lainbit.Notes (PageName)
import Lainbit.Roadmap (Course, Slug)

data Route
  = Today
  | Library
  | Trail Course
  | Subject Slug
  | Review
  | Growth
  | Open PageName
  deriving stock (Show, Eq)
