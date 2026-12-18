module Lainbit.Board
  ( Board (..)
  , boardName
  , papersOf
  ) where

import Data.Aeson (FromJSON, ToJSON)
import Data.Text (Text)
import GHC.Generics (Generic)

data Board = Inep | Fuvest | Unicamp | Unesp | Other
  deriving stock (Show, Eq, Ord, Enum, Bounded, Generic)
  deriving anyclass (ToJSON, FromJSON)

boardName :: Board -> Text
boardName = \case
  Inep -> "ENEM"
  Fuvest -> "Fuvest"
  Unicamp -> "Unicamp"
  Unesp -> "Unesp"
  Other -> "Outra"

papersOf :: Board -> Text
papersOf = \case
  Fuvest -> "https://www.fuvest.br/"
  Unicamp -> "https://www.comvest.unicamp.br/vestibulares-anteriores/"
  Unesp -> "https://vestibular.unesp.br/"
  _ ->
    "https://www.gov.br/inep/pt-br/areas-de-atuacao/avaliacao-e-exames-educacionais/enem/provas-e-gabaritos"
