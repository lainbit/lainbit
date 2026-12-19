module Lainbit.Board
  ( Board (..)
  , boardName
  , examName
  , Papers (..)
  , papersOf
  ) where

import Data.Aeson (FromJSON, FromJSONKey, ToJSON, ToJSONKey)
import Data.Text (Text)
import GHC.Generics (Generic)

data Board = Inep | Fuvest | Unicamp | Unesp | Other
  deriving stock (Show, Read, Eq, Ord, Enum, Bounded, Generic)
  deriving anyclass (ToJSON, FromJSON, ToJSONKey, FromJSONKey)

boardName :: Board -> Text
boardName = \case
  Inep -> "ENEM"
  Fuvest -> "Fuvest"
  Unicamp -> "Unicamp"
  Unesp -> "Unesp"
  Other -> "Outra"

examName :: Board -> Text
examName = \case
  Inep -> "Enem"
  board -> boardName board

data Papers = Papers
  { name :: Text
  , address :: Text
  }
  deriving stock (Show, Eq)

papersOf :: Board -> Maybe Papers
papersOf = \case
  Fuvest -> Just (Papers "Site da Fuvest" "https://www.fuvest.br/")
  Unicamp ->
    Just (Papers "Provas no site da Comvest" "https://www.comvest.unicamp.br/vestibulares-anteriores/")
  Unesp -> Just (Papers "Site do vestibular da Unesp" "https://vestibular.unesp.br/")
  Other -> Nothing
  Inep -> Just (Papers "Provas e gabaritos no site do Inep" inep)
  where
    inep =
      "https://www.gov.br/inep/pt-br/areas-de-atuacao/avaliacao-e-exames-educacionais/enem/provas-e-gabaritos"
