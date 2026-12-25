module Lainbit.Dissection
  ( Dissection (..)
  , Step (..)
  , Quiz (..)
  , Sight (..)
  , Look (..)
  , untouched
  , dissected
  , partNamed
  , stopOf
  , poolOf
  , sightOf
  ) where

import Data.List (delete, find, nub)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe, isJust, listToMaybe)
import Data.Text (Text)
import Data.Time.Calendar (Day)
import Lainbit.Hunt (Book, Hunt (..), begun, guessed, next)
import Lainbit.Organs

data Dissection = Dissection
  { manifest :: Manifest
  , shown :: [Text]
  , picked :: Maybe Text
  , isAlone :: Bool
  , at :: Maybe Int
  , trial :: Maybe Quiz
  , summary :: Maybe Hunt
  }
  deriving stock (Show, Eq)

data Quiz = Quiz
  { chase :: Hunt
  , isNaming :: Bool
  , options :: [Text]
  }
  deriving stock (Show, Eq)

data Step
  = Toggle Text
  | Point Text
  | Find Text
  | Alone
  | Stand (Maybe Int)
  | Ask
  | Another
  | Reply Text
  | Summarize
  | Leave
  deriving stock (Show, Eq)

data Look = Plain | Faint | Lit | Right' | Wrong
  deriving stock (Show, Eq)

data Sight = Sight
  { parts :: [(Text, Part, Look)]
  , middle :: (Double, Double, Double)
  , distance :: Double
  }
  deriving stock (Show, Eq)

untouched :: Dissection
untouched =
  Dissection
    { manifest = Map.empty
    , shown = ["body", "digestive"]
    , picked = Nothing
    , isAlone = False
    , at = Nothing
    , trial = Nothing
    , summary = Nothing
    }

listed :: Dissection -> [(Text, Part)]
listed now = [(system, part) | (system, parts) <- Map.toList now.manifest, part <- parts]

partNamed :: Dissection -> Text -> Maybe Part
partNamed now wanted = snd <$> find ((== wanted) . (.id) . snd) (listed now)

stopOf :: Dissection -> Maybe Stop
stopOf now = now.at >>= \index -> listToMaybe (drop index journey)

visible :: Bool -> Dissection -> [(Text, Part)]
visible onlyEssential now =
  [ (system, part)
  | (system, part) <- listed now
  , system `elem` now.shown
  , matters onlyEssential system part
  ]

poolOf :: Bool -> Dissection -> [Part]
poolOf onlyEssential now = [part | (_, part) <- visible onlyEssential now, part.quiz]

dissected :: Int -> Day -> Bool -> Step -> (Dissection, Book) -> (Dissection, Book)
dissected seed today onlyEssential step (now, book) = case step of
  Toggle system
    | system `elem` now.shown -> kept calm {shown = delete system now.shown}
    | otherwise -> kept calm {shown = now.shown <> [system]}
  Point "" -> kept (if isJust now.trial then now else calm)
  Point touched -> case now.trial of
    Just asking
      | asking.isNaming -> kept now
      | otherwise -> maybe (kept now) (answered asking . partKey) (partNamed now touched)
    Nothing -> kept calm {picked = Just touched}
  Find key -> kept $ case find ((== key) . partKey . snd) (listed now) of
    Just (system, part) -> calm {shown = nub (now.shown <> [system]), picked = Just part.id}
    Nothing -> calm
  Alone -> kept now {isAlone = not now.isAlone}
  Stand at -> kept calm {at, shown = nub (now.shown <> ["digestive"])}
  Ask -> kept calm {trial = posed <$> begun seed today book keys}
  Another -> kept now {trial = posed . next seed today book keys . (.chase) <$> now.trial}
  Reply name -> case (now.trial, find ((== name) . bare . (.name)) pool) of
    (Just asking, Just part) -> answered asking (partKey part)
    _ -> kept now
  Summarize -> kept calm {summary = (.chase) <$> now.trial}
  Leave -> kept calm
  where
    calm = now {picked = Nothing, isAlone = False, at = Nothing, trial = Nothing, summary = Nothing}
    kept changed = (changed, book)
    pool = poolOf onlyEssential now
    keys = nub (map partKey pool)
    answered asking key =
      let (hunt, learnt) = guessed today key asking.chase book
       in (now {trial = Just asking {chase = hunt}}, learnt)
    posed hunt =
      let names = nub (map (bare . (.name)) pool)
          asked = maybe "" (.name) (spotOf hunt.asked)
          others = delete asked names
          from = (seed `div` 7) `mod` max 1 (length others - 2)
          (before, after) = splitAt ((seed `div` 11) `mod` 4) (take 3 (drop from others))
       in Quiz {chase = hunt, isNaming = even (seed `div` 3), options = before <> [asked] <> after}

sightOf :: Bool -> Double -> Dissection -> Sight
sightOf onlyEssential aspect now = Sight {parts, middle = centerOf box, distance}
  where
    seen
      | now.isAlone = [(system, part) | (system, part) <- listed now, Just part.id == now.picked]
      | otherwise = visible onlyEssential now
    parts = [(system, part, lookOf part) | (system, part) <- seen]
    judged = now.trial >>= \asking -> (asking.chase.asked,) <$> asking.chase.answer
    asked = case now.trial of
      Just asking | asking.isNaming -> Just asking.chase.asked
      _ -> Nothing
    focus part
      | Just stop <- stopOf now = Just (part.id == stop.organ)
      | Just key <- asked = Just (partKey part == key)
      | Just picked <- now.picked = Just (part.id == picked)
      | otherwise = Nothing
    lookOf part
      | now.isAlone = Plain
      | Just (right, answer) <- judged =
          if partKey part == right then Right' else if partKey part == answer then Wrong else Faint
      | otherwise = maybe Plain (\isFocus -> if isFocus then Lit else Faint) (focus part)
    focused = [part | (_, part, look) <- parts, look `elem` [Lit, Right', Wrong]]
    solid = [part | (system, part) <- seen, system /= "body"]
    box
      | not (null focused) = boxOf focused
      | null solid = boxOf (map snd seen)
      | otherwise = boxOf solid
    (across, down, deep) = sizeOf box
    tall = max down (across / aspect)
    distance
      | now.isAlone = clamped 260 3900 (tall / 0.46 + deep / 2)
      | not (null focused) = clamped 480 2600 (tall / 0.3)
      | otherwise = clamped 330 3900 (tall / 0.54 + deep / 2)
    clamped lowest highest = max lowest . min highest

type Box = ((Double, Double, Double), (Double, Double, Double))

boxOf :: [Part] -> Box
boxOf parts = fromMaybe ((-300, 0, -200), (300, 1700, 200)) (joined parts)
  where
    joined = \case
      [] -> Nothing
      first : rest -> Just (foldr (wider . boundsOf) (boundsOf first) rest)
    wider ((a, b, c), (d, e, f)) ((g, h, i), (j, k, l)) =
      ((min a g, min b h, min c i), (max d j, max e k, max f l))

boundsOf :: Part -> Box
boundsOf part = ((x, z, negate (y + reach dy)), (x + reach dx, z + reach dz, negate y))
  where
    (x, y, z) = part.low
    (dx, dy, dz) = part.step
    reach = (* 65535)

centerOf, sizeOf :: Box -> (Double, Double, Double)
centerOf ((a, b, c), (d, e, f)) = ((a + d) / 2, (b + e) / 2, (c + f) / 2)
sizeOf ((a, b, c), (d, e, f)) = (d - a, e - b, f - c)
