module Lainbit.Essay
  ( Essay (..)
  , Theme (..)
  , Step (..)
  , Skill (..)
  , Guide (..)
  , themes
  , themesFor
  , ownTheme
  , begun
  , steps
  , answerAt
  , isAnswered
  , answering
  , firstEmpty
  , finalStop
  , skillName
  , levels
  , gradeOf
  , wordsIn
  , guide
  ) where

import Data.Aeson (FromJSON, FromJSONKey, ToJSON, ToJSONKey)
import Data.List (find)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe, listToMaybe)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Time.Calendar (Day)
import GHC.Generics (Generic)
import Lainbit.Board

data Essay = Essay
  { number :: Int
  , day :: Day
  , theme :: Theme
  , answers :: [Text]
  , text :: Text
  , marks :: Map Skill Int
  , finished :: Maybe Day
  }
  deriving stock (Show, Eq, Generic)
  deriving anyclass (ToJSON, FromJSON)

data Theme = Theme
  { board :: Board
  , source :: Maybe Text
  , title :: Text
  }
  deriving stock (Show, Eq, Generic)
  deriving anyclass (ToJSON, FromJSON)

data Step = Step
  { question :: Text
  , hint :: Text
  }
  deriving stock (Show, Eq)

data Skill = Formality | Repertoire | Argument | Cohesion | Proposal
  deriving stock (Show, Eq, Ord, Enum, Bounded, Generic)
  deriving anyclass (ToJSON, FromJSON, ToJSONKey, FromJSONKey)

data Guide = Guide
  { name :: Text
  , address :: Text
  }
  deriving stock (Show, Eq)

themes :: [Theme]
themes =
  [ past Inep 2026 "A valorização do Sistema Único de Saúde (SUS) como direito universal"
  , past Inep 2025 "Perspectivas acerca do envelhecimento na sociedade brasileira"
  , past Inep 2024 "Desafios para a valorização da herança africana no Brasil"
  , past
      Inep
      2023
      "Desafios para o enfrentamento da invisibilidade do trabalho de cuidado realizado pela mulher no Brasil"
  , past Inep 2022 "Desafios para a valorização de comunidades e povos tradicionais no Brasil"
  , past Inep 2021 "Invisibilidade e registro civil: garantia de acesso à cidadania no Brasil"
  , past Inep 2020 "O estigma associado às doenças mentais na sociedade brasileira"
  , past Inep 2019 "Democratização do acesso ao cinema no Brasil"
  , past Inep 2018 "Manipulação do comportamento do usuário pelo controle de dados na internet"
  , past Inep 2017 "Desafios para a formação educacional de surdos no Brasil"
  , past Inep 2016 "Caminhos para combater a intolerância religiosa no Brasil"
  , past Inep 2015 "A persistência da violência contra a mulher na sociedade brasileira"
  , past Fuvest 2024 "Educação básica e formação profissional: entre a multitarefa e a reflexão"
  , past Fuvest 2023 "Refugiados ambientais e vulnerabilidade social"
  , past Fuvest 2020 "O papel da ciência no mundo contemporâneo"
  ]
  where
    past board year title =
      Theme {board, source = Just (boardName board <> " " <> T.pack (show (year :: Int))), title}

themesFor :: [Board] -> [Theme]
themesFor boards
  | null found = themes
  | otherwise = found
  where
    found = filter ((`elem` boards) . (.board)) themes

ownTheme :: [Board] -> Text -> Maybe Theme
ownTheme boards proposal
  | T.null title = Nothing
  | otherwise = Just Theme {board, source = Nothing, title}
  where
    title = T.strip proposal
    board
      | Inep `elem` boards = Inep
      | otherwise = fromMaybe Other (listToMaybe boards)

begun :: Day -> Theme -> [Essay] -> Essay
begun day theme essays =
  Essay
    { number = 1 + maximum (0 : map (.number) essays)
    , day
    , theme
    , answers = []
    , text = ""
    , marks = Map.empty
    , finished = Nothing
    }

steps :: Board -> [Step]
steps board =
  [ Step "O que o tema afirma?" "Com as suas palavras, sem repetir a frase."
  , Step "Por que isso acontece?" "Duas causas. Elas viram seus dois parágrafos do meio."
  , Step
      "Que exemplo você conhece?"
      "Um livro, um filme, uma lei, um fato da história. Só o que você sabe explicar."
  , Step
      "Qual é a sua tese?"
      "Uma frase que diz o que você defende e por quê. Se serve para outro tema, está genérica."
  ]
    <> [ Step "O que deve ser feito?" "Quem faz, o que faz, como, para quê, e um detalhe a mais."
       | board == Inep
       ]

answerAt :: Int -> Essay -> Text
answerAt index essay = fromMaybe "" (listToMaybe (drop index essay.answers))

isAnswered :: Essay -> Int -> Bool
isAnswered essay index = not (T.null (T.strip (answerAt index essay)))

answering :: Int -> Text -> Essay -> Essay
answering index answer essay =
  essay {answers = [if at == index then answer else answerAt at essay | at <- stops essay]}

stops :: Essay -> [Int]
stops essay = zipWith const [0 ..] (steps essay.theme.board)

finalStop :: Essay -> Int
finalStop = length . stops

firstEmpty :: Essay -> Maybe Int
firstEmpty essay = find (not . isAnswered essay) (stops essay)

skillName :: Skill -> Text
skillName = \case
  Formality -> "Escrita formal"
  Repertoire -> "Tema e repertório"
  Argument -> "Argumentos"
  Cohesion -> "Ligação entre as ideias"
  Proposal -> "Proposta de intervenção"

levels :: [Int]
levels = [0, 40 .. 200]

gradeOf :: Essay -> Maybe Int
gradeOf essay
  | Map.size essay.marks == length [minBound .. maxBound :: Skill] = Just (sum essay.marks)
  | otherwise = Nothing

wordsIn :: Essay -> Int
wordsIn = length . T.words . (.text)

guide :: Guide
guide =
  Guide
    { name = "Cartilha da redação, do Inep"
    , address =
        "https://www.gov.br/inep/pt-br/centrais-de-conteudo/acervo-linha-editorial/publicacoes-institucionais/avaliacoes-e-exames-da-educacao-basica/a-redacao-do-enem-2026-cartilha-do-a-participante"
    }
