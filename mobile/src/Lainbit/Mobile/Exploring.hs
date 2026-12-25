module Lainbit.Mobile.Exploring
  ( Exploring (..)
  , Step (..)
  , unexplored
  , explored
  , figureSize
  ) where

import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Text qualified as T
import Data.Time.Calendar (Day)
import Lainbit.Body
  ( Group (..)
  , Place (..)
  , Region (key)
  , Shapes (..)
  , Side (..)
  , offered
  , placeAt
  , regionWith
  )
import Lainbit.Hunt (Book, Hunt (..), begun, guessed, next)

data Exploring = Exploring
  { shapes :: Maybe Shapes
  , area :: Maybe Text
  , muscle :: Maybe Text
  , query :: Text
  , group :: Group
  , onlyEssential :: Bool
  , hunt :: Maybe Hunt
  , summary :: Maybe Hunt
  , book :: Book
  }
  deriving stock (Show, Eq)

data Step
  = Area (Maybe Text)
  | Muscle Text
  | Touch Side (Double, Double)
  | Look Text
  | Among Group
  | Essential
  | Seek
  | Another
  | Summarize
  | Leave
  deriving stock (Show, Eq)

unexplored :: Exploring
unexplored =
  Exploring
    { shapes = Nothing
    , area = Nothing
    , muscle = Nothing
    , query = ""
    , group = Leg
    , onlyEssential = True
    , hunt = Nothing
    , summary = Nothing
    , book = Map.empty
    }

figureSize :: (Double, Double)
figureSize = (420, 1050)

explored :: Int -> Day -> Step -> Exploring -> Exploring
explored seed today step now = case step of
  Area area -> calm {area}
  Muscle muscle
    | now.muscle == Just muscle -> now {muscle = Nothing}
    | otherwise -> now {muscle = Just muscle, area = maybe now.area (Just . (.key)) (regionWith muscle)}
  Touch side at -> case place side at of
    Just (OnRegion key)
      | Just hunt <- now.hunt ->
          let (answered, book) = guessed today key hunt now.book
           in now {hunt = Just answered, book}
      | otherwise -> calm {area = Just key}
    Just (OnMuscle name) -> calm {muscle = Just name, area = (.key) <$> regionWith name}
    Nothing -> now
  Look query -> now {query = T.filter (/= '\n') query}
  Among group -> now {group}
  Essential -> now {onlyEssential = not now.onlyEssential, muscle = Nothing}
  Seek -> calm {area = Nothing, hunt = begun seed today now.book keys}
  Another -> now {hunt = next seed today now.book keys <$> now.hunt}
  Summarize -> calm {area = Nothing, summary = now.hunt}
  Leave -> calm {area = Nothing}
  where
    calm = now {muscle = Nothing, query = "", hunt = Nothing, summary = Nothing}
    keys = map (.key) (offered now.onlyEssential)
    place side at = do
      shapes <- now.shapes
      placeAt (null now.hunt) now.onlyEssential (if side == Front then shapes.front else shapes.back) at
