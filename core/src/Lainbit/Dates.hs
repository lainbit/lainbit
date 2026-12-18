module Lainbit.Dates
  ( Chosen (..)
  , Stage (..)
  , Deadline (..)
  , Upcoming (..)
  , Slot (..)
  , Row (..)
  , stageName
  , stageHint
  , officialSite
  , upcoming
  , alerts
  , whenLeft
  , undated
  , rowsOf
  , isExamDay
  , usualWarning
  ) where

import Data.Aeson (FromJSON, ToJSON)
import Data.List (nubBy, sortOn)
import Data.Maybe (mapMaybe)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Time.Calendar (Day, diffDays)
import GHC.Generics (Generic)
import Lainbit.Board

data Chosen = Chosen
  { board :: Board
  , label :: Text
  , date :: Maybe Day
  }
  deriving stock (Show, Eq, Generic)
  deriving anyclass (ToJSON, FromJSON)

data Stage = Waiver | Signup | FirstRound | SecondRound | Results | Call
  deriving stock (Show, Eq, Ord, Enum, Bounded, Generic)
  deriving anyclass (ToJSON, FromJSON)

data Deadline = Deadline
  { number :: Int
  , board :: Board
  , label :: Text
  , stage :: Stage
  , day :: Day
  , warning :: Int
  }
  deriving stock (Show, Eq, Generic)
  deriving anyclass (ToJSON, FromJSON)

data Slot = Dated Int | Tested Board | Blank Board Stage
  deriving stock (Show, Eq)

data Upcoming = Upcoming
  { slot :: Slot
  , deadline :: Deadline
  , left :: Int
  }
  deriving stock (Show, Eq)

data Row = Row
  { slot :: Slot
  , board :: Board
  , label :: Text
  , stage :: Stage
  , found :: Maybe Upcoming
  }
  deriving stock (Show, Eq)

stageName :: Board -> Stage -> Text
stageName board = \case
  Signup -> "Inscrição"
  Waiver -> "Isenção da taxa"
  FirstRound -> case board of
    Inep -> "Primeiro dia de prova"
    Other -> "Prova"
    _ -> "Primeira fase"
  SecondRound
    | board == Inep -> "Segundo dia de prova"
    | otherwise -> "Segunda fase"
  Results -> "Resultado"
  Call -> "Chamada"

stageHint :: Stage -> Maybe Text
stageHint = \case
  Waiver -> Just "Último dia para pedir"
  Signup -> Just "Último dia para se inscrever"
  Results -> Just "Dia em que a nota sai"
  Call -> Just "Dia em que sai a lista de aprovados"
  _ -> Nothing

officialSite :: Board -> Maybe Text
officialSite = \case
  Inep ->
    Just "https://www.gov.br/inep/pt-br/areas-de-atuacao/avaliacao-e-exames-educacionais/enem"
  Fuvest -> Just "https://www.fuvest.br/"
  Unicamp -> Just "https://www.comvest.unicamp.br/"
  Unesp -> Just "https://vestibular.unesp.br/"
  Other -> Nothing

usualWarning :: Int
usualWarning = 7

upcoming :: Day -> [Chosen] -> [Deadline] -> [Upcoming]
upcoming today exams deadlines = sortOn (.deadline.day) (map own deadlines <> mapMaybe tested exams)
  where
    own deadline = ahead (Dated deadline.number) deadline
    ahead slot deadline =
      Upcoming {slot, deadline, left = fromIntegral (diffDays deadline.day today)}
    tested Chosen {board, label, date} = ahead (Tested board) . onDay <$> date
      where
        onDay day =
          Deadline {number = 0, board, label, stage = FirstRound, day, warning = usualWarning}

alerts :: Day -> [Chosen] -> [Deadline] -> [Upcoming]
alerts today exams deadlines =
  filter (\one -> one.left >= 0 && one.left <= one.deadline.warning) (upcoming today exams deadlines)

whenLeft :: Int -> Text
whenLeft = \case
  0 -> "é hoje"
  1 -> "é amanhã"
  left
    | left < 0 -> "já passou"
    | otherwise -> "em " <> T.pack (show left) <> " dias"

undated :: [Chosen] -> [Deadline] -> [Chosen]
undated exams deadlines =
  nubBy
    (\one other -> one.board == other.board)
    [ Chosen {board = one.board, label = one.label, date = Nothing}
    | one <- deadlines
    , all ((/= one.board) . (.board)) exams
    ]

rowsOf :: Day -> [Chosen] -> [Deadline] -> Maybe Slot -> Chosen -> [Row]
rowsOf today exams deadlines opened exam = concatMap rowsAt [minBound .. maxBound]
  where
    marked = upcoming today exams deadlines
    isPlanned = any ((== exam.board) . (.board)) exams
    rowAt slot stage found = Row {slot, board = exam.board, label = exam.label, stage, found}
    rowsAt stage = dated <> [rowAt blank stage Nothing | isPlanned && null dated || opened == Just blank]
      where
        blank = Blank exam.board stage
        dated =
          [ rowAt one.slot stage (Just one)
          | one <- marked
          , one.deadline.board == exam.board
          , one.deadline.stage == stage
          ]

isExamDay :: Row -> Bool
isExamDay row = case row.slot of
  Tested _ -> True
  Dated _ -> False
  Blank _ stage -> stage == FirstRound
