module Lainbit.Mobile.Rehearsal
  ( Rehearsal (..)
  , Draft (..)
  , Sheet (..)
  , Ask (..)
  , Step (..)
  , unrehearsed
  , rested
  , boardOf
  , yearOf
  , offerOf
  , mocksOf
  , isAbout
  , rehearsed
  , digits
  ) where

import Control.Applicative ((<|>))
import Data.List (find, sortOn)
import Data.Maybe (fromMaybe, listToMaybe)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Read (decimal)
import Lainbit.Exam (Board (..), Chosen (..), Plan (..))
import Lainbit.Mock
import Lainbit.Paper (Area, Language)
import Lainbit.Questions (Question, Shelf)
import Lainbit.Scale (Items)
import Lainbit.Sitting (Offer (..), yearsOf)

data Rehearsal = Rehearsal
  { board :: Maybe Board
  , edition :: Maybe Int
  , wanted :: [Area]
  , draft :: Maybe Draft
  , sheet :: Maybe Sheet
  , scale :: Maybe Items
  , shown :: Int
  , isTurning :: Bool
  , ask :: Maybe Ask
  , deleting :: Maybe Int
  }

data Draft = Draft
  { title :: Text
  , counts :: [Part]
  , mark :: Int
  }
  deriving stock (Show, Eq)

data Sheet = Sheet
  { board :: Board
  , paper :: Taken
  , questions :: [Question]
  , items :: Maybe Items
  }

data Ask = Handing | Leaving
  deriving stock (Show, Eq)

data Step
  = OnBoard Board
  | OnYear Int
  | Speaking Language
  | Choosing [Area]
  | Noting
  | Dropping
  | Titling Text
  | Hitting Int Int
  | Totalling Int Int
  | Essaying Int
  | Keeping
  | Aiming Int
  | Deleting (Maybe Int)
  | Erasing Int
  | Beginning Offer
  | Picking Text Int
  | Flagging Text
  | Facing Int
  | Asking (Maybe Ask)
  | HandIn
  | Leave
  | Showing Int
  deriving stock (Show, Eq)

unrehearsed :: Rehearsal
unrehearsed =
  Rehearsal
    { board = Nothing
    , edition = Nothing
    , wanted = []
    , draft = Nothing
    , sheet = Nothing
    , scale = Nothing
    , shown = 0
    , isTurning = False
    , ask = Nothing
    , deleting = Nothing
    }

rested :: Rehearsal -> Rehearsal
rested rehearsal = unrehearsed {sheet = rehearsal.sheet, scale = rehearsal.scale}

boardOf :: Plan -> Rehearsal -> Board
boardOf plan rehearsal = fromMaybe usual rehearsal.board
  where
    usual = maybe Inep (.board) (listToMaybe plan.exams)

yearOf :: Board -> [Shelf] -> Rehearsal -> Maybe Int
yearOf board shelves rehearsal = find ((== rehearsal.edition) . Just) years <|> listToMaybe years
  where
    years = yearsOf board shelves

offerOf :: Rehearsal -> [Offer] -> Maybe Offer
offerOf rehearsal offers = find ((== rehearsal.wanted) . (.areas)) offers <|> listToMaybe offers

mocksOf :: Board -> Plan -> [Mock]
mocksOf board plan = sortOn (.day) (filter ((== board) . (.board)) plan.mocks)

isAbout :: Board -> Taken -> Sheet -> Bool
isAbout board paper sheet =
  sheet.board == board
    && sheet.paper.year == paper.year
    && sheet.paper.areas == paper.areas
    && sheet.paper.language == paper.language

rehearsed :: Plan -> Step -> Rehearsal -> Rehearsal
rehearsed plan step rehearsal = case step of
  OnBoard board -> rehearsal {board = Just board, edition = Nothing, draft = Nothing}
  OnYear year -> rehearsal {edition = Just year}
  Choosing wanted -> rehearsal {wanted}
  Deleting deleting -> rehearsal {deleting}
  Noting ->
    rehearsal
      { draft = Just Draft {title = "", counts = blankParts (boardOf plan rehearsal) plan.mocks, mark = 0}
      }
  Dropping -> rehearsal {draft = Nothing}
  Titling title -> drafting (\draft -> draft {title = T.filter (/= '\n') title})
  Hitting index right -> changing index (\Part {area, total} -> Part {area, right, total})
  Totalling index total -> changing index (\Part {area, right} -> Part {area, right, total})
  Essaying mark -> drafting (\draft -> draft {mark = min 1000 mark})
  Facing _ -> rehearsal {isTurning = True}
  Asking ask -> rehearsal {ask}
  Showing index -> rehearsal {shown = index, isTurning = True}
  _ -> rehearsal
  where
    drafting change = rehearsal {draft = change <$> rehearsal.draft}
    changing index change =
      drafting $ \draft ->
        draft {counts = [if at == index then change part else part | (at, part) <- zip [0 ..] draft.counts]}

digits :: Text -> Int
digits = either (const 0) fst . decimal . T.take 4 . T.filter (`elem` ['0' .. '9'])
