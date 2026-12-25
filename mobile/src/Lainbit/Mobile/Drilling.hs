module Lainbit.Mobile.Drilling
  ( Drilling (..)
  , Step (..)
  , unopened
  , catalogued
  , deskFor
  , filtersFor
  , stepped
  , dealt
  ) where

import Data.List (find)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe, isNothing)
import Data.Time.Calendar (Day)
import Lainbit.Drills
import Lainbit.Questions (Answers, Question)
import Lainbit.Roadmap (Slug, Track (Core))

data Drilling = Drilling
  { booklets :: [Booklet]
  , totals :: Map Slug Int
  , filters :: Filters
  , passing :: Filters
  , onlyMissed :: Bool
  , stream :: Maybe Stream
  , career :: Track
  }

data Step
  = Filtering Filters
  | Retaking Bool
  | Reply Int
  | Next
  | Carding
  deriving stock (Show, Eq)

unopened :: Drilling
unopened =
  Drilling
    { booklets = []
    , totals = Map.empty
    , filters = unfiltered
    , passing = unfiltered
    , onlyMissed = False
    , stream = Nothing
    , career = Core
    }

catalogued :: [Booklet] -> Drilling -> Drilling
catalogued booklets drilling = drilling {booklets, totals = tallied booklets}

filtersFor :: Deal -> Drilling -> Filters
filtersFor deal drilling
  | deal == Mistakes = drilling.passing
  | otherwise = drilling.filters

deskFor :: Day -> Deal -> Drilling -> Desk
deskFor today deal drilling =
  Desk
    { today
    , deal
    , filters = filtersFor deal drilling
    , onlyMissed = drilling.onlyMissed || deal == Mistakes
    }

stepped :: Day -> Deal -> Answers -> Step -> Drilling -> Drilling
stepped today deal answers step drilling = case step of
  Filtering filters
    | deal == Mistakes -> drilling {passing = filters, stream = Nothing}
    | otherwise -> drilling {filters, stream = Nothing}
  Retaking onlyMissed -> drilling {onlyMissed, stream = Nothing}
  Reply index -> drilling {stream = replying index <$> find (isNothing . (.picked)) drilling.stream}
  Next -> drilling {stream = advanced (deskFor today deal drilling) answers <$> drilling.stream}
  Carding -> drilling

dealt :: Monad m => ([Booklet] -> m [Question]) -> Day -> Deal -> Answers -> Drilling -> m Drilling
dealt opened today deal answers drilling = do
  stream <- fed (fromMaybe (started desk answers drilling.booklets) drilling.stream)
  pure drilling {stream = Just stream}
  where
    desk = deskFor today deal drilling
    fed stream = case wanted stream of
      [] -> pure stream
      booklets -> do
        found <- opened booklets
        fed (arrived desk answers found stream)
