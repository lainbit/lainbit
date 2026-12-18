module Lainbit.Types where

import Prelude

import Data.Argonaut.Decode (class DecodeJson)
import Data.Maybe (Maybe)
import Data.Generic.Rep (class Generic)
import Data.Show.Generic (genericShow)
import Lainbit.Named (decodeNamed)
import Lainbit.Properties (Properties)
import Lainbit.Words.Study (words)

data Course = Computing | Enem | CivilService

derive instance Eq Course
derive instance Generic Course _

instance Show Course where
  show = genericShow

instance DecodeJson Course where
  decodeJson = decodeNamed [ Computing, Enem, CivilService ] show

courseName :: Course -> String
courseName = case _ of
  Computing -> words.computing
  Enem -> "ENEM"
  CivilService -> "Concursos"

data Status = Locked | Available | Learning | Learned

derive instance Eq Status
derive instance Generic Status _

instance Show Status where
  show = genericShow

instance DecodeJson Status where
  decodeJson = decodeNamed [ Locked, Available, Learning, Learned ] show

statusLabel :: Status -> String
statusLabel = case _ of
  Locked -> words.status.locked
  Available -> words.status.available
  Learning -> words.status.learning
  Learned -> words.status.learned

statusClass :: Status -> String
statusClass = case _ of
  Locked -> "is-locked"
  Available -> "is-available"
  Learning -> "is-learning"
  Learned -> "is-learned"

type Resource = { title :: String, url :: String }

type Lesson = { teacher :: String, title :: String, url :: String, minutes :: Int }

type Book = { title :: String, author :: String, url :: String, free :: Maybe String }

type Goal = { text :: String, done :: Boolean }

type Section = { name :: String, goals :: Array String, lessons :: Array String }

type Topic =
  { slug :: String
  , title :: String
  , track :: String
  , prereqs :: Array String
  , summary :: String
  , goals :: Array Goal
  , parts :: Array Section
  , resources :: Array Resource
  , lessons :: Array Lesson
  , books :: Array Book
  , project :: String
  , step :: Maybe Int
  , stage :: Maybe Int
  , status :: Status
  }

type Track = { track :: String, name :: String, course :: Course, learned :: Int, total :: Int }

type Stage = { name :: String, summary :: String, slugs :: Array String }

type Roadmap = { topics :: Array Topic, tracks :: Array Track, stages :: Array Stage }

type TopicUpdate = { mark :: Maybe String, doneGoals :: Array String }

type Block = { indent :: Int, text :: String }

type PageInfo = { name :: String, journal :: Boolean, preview :: String, links :: Array String, properties :: Properties }

type Backlink = { page :: String, text :: String }

type Page =
  { name :: String
  , blocks :: Array Block
  , backlinks :: Array Backlink
  }

type Card =
  { cardId :: String
  , page :: String
  , front :: String
  , back :: Array Block
  , options :: Maybe (Array Option)
  , memory :: Maybe Memory
  , elapsed :: Maybe Int
  , topic :: Maybe String
  }

type Option = { text :: String, right :: Boolean }

type Memory = { stability :: Number, difficulty :: Number, lapses :: Int }

type Ahead = { tomorrow :: Int, waiting :: Int, cards :: Int }

data Grade = Again | Hard | Good | Easy

derive instance Eq Grade

gradeName :: Grade -> String
gradeName = case _ of
  Again -> "Again"
  Hard -> "Hard"
  Good -> "Good"
  Easy -> "Easy"

gradeNamed :: String -> Grade
gradeNamed = case _ of
  "Hard" -> Hard
  "Good" -> Good
  "Easy" -> Easy
  _ -> Again

type DayCount = { day :: String, count :: Int }

type Suggestion =
  { slug :: String
  , title :: String
  , summary :: String
  , status :: Status
  }

type Stats =
  { streak :: Int
  , xp :: Int
  , level :: Int
  , levelStart :: Int
  , levelEnd :: Int
  , dueCards :: Int
  , reviews :: Int
  , available :: Int
  , learning :: Int
  , learned :: Int
  , heatmap :: Array DayCount
  , next :: Array Suggestion
  , tracks :: Array Track
  , deck :: Maybe Deck
  }

type Deck =
  { total :: Int
  , unseen :: Int
  , young :: Int
  , mature :: Int
  , retention :: Maybe Int
  , lapses :: Int
  , forecast :: Array Int
  }
