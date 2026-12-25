module Lainbit.Sitting
  ( Offer (..)
  , offersOf
  , yearsOf
  , begun
  , titleOf
  , ordered
  , shelvesFor
  , partsOf
  , estimated
  , counted
  , graded
  ) where

import Data.List (nub, sortOn)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (isNothing)
import Data.Ord (Down (..))
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import Data.Time.Calendar (Day)
import Lainbit.Board
import Lainbit.Mock
import Lainbit.Questions
import Lainbit.Scale (Items, Response (..), estimate, fromCount)

data Offer = Offer
  { label :: Text
  , hint :: Maybe Text
  , areas :: [Area]
  , minutes :: Int
  , count :: Int
  }
  deriving stock (Show, Eq)

regular :: Board -> [Shelf] -> [Shelf]
regular board = filter (\shelf -> shelf.exam == board && isNothing shelf.edition)

yearsOf :: Board -> [Shelf] -> [Int]
yearsOf board = sortOn Down . nub . map (.year) . regular board

offersOf :: Board -> Int -> [Shelf] -> [Offer]
offersOf board year shelves = days <> whole <> map single present
  where
    here = filter ((== year) . (.year)) (regular board shelves)
    present = filter (`elem` map (.area) here) [minBound .. maxBound]
    countIn areas = sum [min 45 shelf.count | shelf <- here, shelf.area `elem` areas]
    choice label hint areas minutes = Offer {label, hint, areas, minutes, count = countIn areas}
    days =
      [ choice label (Just hint) areas minutes
      | board == Inep
      , (label, hint, areas, minutes) <-
          [ ("1º dia", "Linguagens e Humanas", firstDay, 330)
          , ("2º dia", "Natureza e Matemática", secondDay, 300)
          ]
      , all (`elem` present) areas
      ]
    whole = [choice "Prova inteira" (Just "1ª fase") present 300 | board /= Inep, length present > 1]
    single area = choice (areaName area) Nothing [area] ((countIn [area] * 10 `div` 3 + 4) `div` 5 * 5)

firstDay, secondDay :: [Area]
firstDay = [Letters, Humanities]
secondDay = [Nature, Numeracy]

begun :: Board -> Int -> Language -> Offer -> Sitting
begun board year language choice =
  Sitting
    { board
    , paper =
        Taken
          { year
          , areas = choice.areas
          , language = if board == Inep && Letters `elem` choice.areas then Just language else Nothing
          , chosen = Map.empty
          }
    , flagged = Set.empty
    , at = 0
    }

titleOf :: Board -> Int -> [Area] -> Text
titleOf board year areas = examName board <> " " <> T.pack (show year) <> ", " <> part
  where
    part
      | board == Inep, areas == firstDay = "1º dia"
      | board == Inep, areas == secondDay = "2º dia"
      | length areas > 1 = "prova inteira"
      | otherwise = T.intercalate ", " (map areaName areas)

shelvesFor :: Board -> Taken -> [Shelf] -> [Shelf]
shelvesFor board paper =
  filter (\shelf -> shelf.year == paper.year && shelf.area `elem` paper.areas) . regular board

ordered :: Taken -> [Question] -> [Question]
ordered paper questions =
  [ question
  | area <- paper.areas
  , question <- sortOn (.number) (filter ((== Just area) . (.area)) questions)
  , isNothing paper.language || isNothing question.language || question.language == paper.language
  ]

partsOf :: Taken -> [Question] -> [Part]
partsOf paper questions =
  [ Part {area = Just area, right = length (filter (.right) given), total = length given}
  | area <- paper.areas
  , let given = responsesIn area paper questions
  ]

responsesIn :: Area -> Taken -> [Question] -> [Response]
responsesIn area paper questions =
  [ Response
      { code = question.code
      , right = Map.lookup question.code paper.chosen == Just question.answer
      }
  | question <- questions
  , question.area == Just area
  ]

estimated :: Items -> Taken -> [Question] -> Map Area Int
estimated items paper questions =
  Map.mapMaybe id . Map.fromList $
    [(area, estimate items area (responsesIn area paper questions)) | area <- paper.areas]

counted :: Items -> [Part] -> Map Area Int
counted items parts =
  Map.fromList
    [ (area, score)
    | Part {area = Just area, right, total} <- parts
    , total > 0
    , Just score <- [fromCount items area right total]
    ]

graded :: Day -> Sitting -> [Question] -> Maybe Items -> [Mock] -> Mock
graded day sitting questions items mocks =
  (noted day sitting.board title (partsOf paper questions) mocks)
    { scores = foldMap (\known -> estimated known paper questions) items
    , taken = Just paper
    }
  where
    paper = sitting.paper
    title = titleOf sitting.board paper.year paper.areas
