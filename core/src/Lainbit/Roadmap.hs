module Lainbit.Roadmap
  ( Slug
  , Course (..)
  , courseName
  , Track (..)
  , trackName
  , trackCourse
  , Topic (..)
  , Stage (..)
  , Resource (..)
  , Book (..)
  , Lesson (..)
  , Status (..)
  , validate
  , statusOf
  , suggestions
  ) where

import Data.Aeson (FromJSON, FromJSONKey, ToJSON, ToJSONKey)
import Data.Graph (SCC (..), stronglyConnComp)
import Data.List (sortOn)
import Data.Map.Strict qualified as Map
import Data.Ord (Down (..))
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import GHC.Generics (Generic)

type Slug = Text

data Course = Computing | Enem | CivilService
  deriving stock (Show, Read, Eq, Enum, Bounded, Generic)
  deriving anyclass (ToJSON, FromJSON)

courseName :: Course -> Text
courseName = \case
  Computing -> "Computação"
  Enem -> "ENEM"
  CivilService -> "Concursos"

data Track
  = Foundations
  | Mathematics
  | Algorithms
  | Systems
  | Networks
  | Databases
  | Intelligence
  | Software
  | Interfaces
  | Languages
  | Theory
  | Functional
  | Career
  | Writing
  | Portuguese
  | SchoolMath
  | Physics
  | Chemistry
  | Biology
  | History
  | Geography
  | Society
  | Core
  | Courts
  | Police
  | Revenue
  | Banking
  | SocialSecurity
  | Education
  deriving stock (Show, Read, Eq, Ord, Enum, Bounded, Generic)
  deriving anyclass (ToJSON, FromJSON, ToJSONKey, FromJSONKey)

trackName :: Track -> Text
trackName = \case
  Foundations -> "Programação"
  Mathematics -> "Matemática"
  Algorithms -> "Algoritmos"
  Systems -> "Computadores e sistemas"
  Networks -> "Redes e segurança"
  Databases -> "Dados"
  Intelligence -> "Inteligência artificial"
  Software -> "Engenharia de software"
  Interfaces -> "Web, apps e jogos"
  Languages -> "Linguagens e compiladores"
  Theory -> "Teoria da computação"
  Functional -> "Programação funcional"
  Career -> "Profissão"
  Writing -> "Redação"
  Portuguese -> "Linguagens"
  SchoolMath -> "Matemática"
  Physics -> "Física"
  Chemistry -> "Química"
  Biology -> "Biologia"
  History -> "História"
  Geography -> "Geografia"
  Society -> "Filosofia e Sociologia"
  Core -> "Básicas"
  Courts -> "Tribunais"
  Police -> "Policial"
  Revenue -> "Fiscal"
  Banking -> "Bancária"
  SocialSecurity -> "INSS"
  Education -> "Educação"

trackCourse :: Track -> Course
trackCourse track
  | track < Writing = Computing
  | track < Core = Enem
  | otherwise = CivilService

data Resource = Resource
  { title :: Text
  , url :: Text
  }
  deriving stock (Show, Eq, Generic)
  deriving anyclass (ToJSON)

data Book = Book
  { title :: Text
  , author :: Text
  , url :: Text
  , free :: Maybe Text
  }
  deriving stock (Show, Eq, Generic)
  deriving anyclass (ToJSON)

data Lesson = Lesson
  { teacher :: Text
  , title :: Text
  , url :: Text
  , minutes :: Int
  }
  deriving stock (Show, Eq, Generic)
  deriving anyclass (ToJSON)

data Topic = Topic
  { slug :: Slug
  , title :: Text
  , track :: Track
  , prereqs :: [Slug]
  , summary :: Text
  , goals :: [Text]
  , resources :: [Resource]
  , project :: Text
  }
  deriving stock (Show, Eq)

data Stage = Stage
  { name :: Text
  , summary :: Text
  , slugs :: [Slug]
  }
  deriving stock (Show, Eq, Generic)
  deriving anyclass (ToJSON)

data Status = Locked | Available | Learning | Learned
  deriving stock (Show, Eq, Ord, Generic)
  deriving anyclass (ToJSON, FromJSON)

validate :: [Topic] -> [Text]
validate topics = duplicated <> missing <> cyclic
  where
    known = Map.fromListWith (+) [(t.slug, 1 :: Int) | t <- topics]
    duplicated = ["duplicated slug: " <> s | (s, n) <- Map.toList known, n > 1]
    missing =
      [ t.slug <> " depends on an unknown topic: " <> p
      | t <- topics
      , p <- t.prereqs
      , p `Map.notMember` known
      ]
    cyclic =
      [ "prerequisite cycle: " <> T.intercalate " -> " slugs
      | CyclicSCC slugs <- stronglyConnComp [(t.slug, t.slug, t.prereqs) | t <- topics]
      ]

statusOf :: Set Slug -> Set Slug -> Topic -> Status
statusOf learned inProgress t
  | t.slug `Set.member` learned = Learned
  | t.slug `Set.member` inProgress = Learning
  | all (`Set.member` learned) t.prereqs = Available
  | otherwise = Locked

suggestions :: Set Slug -> Set Slug -> [Topic] -> [Topic]
suggestions learned inProgress topics =
  withStatus Learning <> sortOn (Down . unlocks) (withStatus Available)
  where
    withStatus s = filter ((== s) . statusOf learned inProgress) topics

    unlocks t = Set.size (descendants (Set.singleton t.slug) [t.slug])

    descendants seen [] = seen
    descendants seen (s : rest) =
      let fresh = filter (`Set.notMember` seen) (Map.findWithDefault [] s children)
       in descendants (foldr Set.insert seen fresh) (fresh <> rest)

    children = Map.fromListWith (<>) [(p, [t.slug]) | t <- topics, p <- t.prereqs]
