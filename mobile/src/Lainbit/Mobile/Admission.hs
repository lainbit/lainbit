module Lainbit.Mobile.Admission
  ( Admission (..)
  , Step (..)
  , unlisted
  , listed
  , relisted
  , applied
  , decided
  ) where

import Data.List (nub)
import Data.Text (Text)
import Lainbit.Sisu

data Admission = Admission
  { catalogue :: Maybe Catalogue
  , query :: Text
  , isReachable :: Bool
  }

data Step
  = Seeking Text
  | Narrowing
  | Scoring Int Int
  | Restoring
  | Wanting Text
  | Forgetting Text
  deriving stock (Show, Eq)

unlisted :: Admission
unlisted = Admission {catalogue = Nothing, query = "", isReachable = False}

listed :: Maybe Table -> Admission -> Admission
listed table admission = admission {catalogue = catalogued <$> table}

relisted :: Admission -> Admission
relisted admission = admission {query = "", isReachable = False}

applied :: Step -> Admission -> Admission
applied step admission = case step of
  Seeking query -> admission {query}
  Narrowing -> admission {isReachable = not admission.isReachable}
  _ -> admission

decided :: [Int] -> Step -> Choices -> Choices
decided scores step choices = case step of
  Scoring index score ->
    choices {mine = Just [if at == index then min 1000 score else now | (at, now) <- zip [0 ..] scores]}
  Restoring -> choices {mine = Nothing}
  Wanting key -> choices {targets = nub (choices.targets <> [key])}
  Forgetting key -> choices {targets = filter (/= key) choices.targets}
  _ -> choices
