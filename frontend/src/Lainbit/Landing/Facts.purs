module Lainbit.Landing.Facts (Sources, College, Offer, Sisu, examName, Source, Topic, Track, Roadmap, Exam, Found, entrance, found) where

import Prelude

import Data.Argonaut.Decode (class DecodeJson, decodeJson, parseJson, printJsonDecodeError)
import Data.Array as Array
import Data.Either (Either(..))
import Data.Foldable (sum)
import Data.Int as Int
import Control.Alt ((<|>))
import Data.Maybe (Maybe, fromMaybe)
import Data.String as String
import Data.Tuple (Tuple(..))
import Effect (Effect)
import Effect.Exception (throw)
import Lainbit.Words.Landing (Card, Course, Facts)

type Sources = { roadmap :: String, translated :: String, questions :: String, sisu :: String }

type Source = { title :: String, url :: String }

type Topic =
  { slug :: String
  , track :: String
  , title :: String
  , summary :: String
  , goals :: Maybe (Array String)
  , resources :: Maybe (Array Source)
  , lessons :: Maybe (Array { minutes :: Int })
  }

type Track = { track :: String, name :: String, course :: String }

type Roadmap = { topics :: Array Topic, tracks :: Array Track, stages :: Array { name :: String, summary :: String, slugs :: Array String } }

type Exam = { exam :: String, year :: Int, count :: Int }

type College = { short :: String, name :: String, state :: String }

type Offer =
  { college :: Int
  , campus :: String
  , city :: String
  , course :: String
  , degree :: String
  , shift :: String
  , seats :: Int
  , weights :: Array Number
  , minimums :: Array Number
  , cutoff :: Number
  }

type Sisu = { edition :: String, colleges :: Array College, offers :: Array Offer }

type Found = { facts :: Facts, roadmap :: Roadmap, translated :: Roadmap, exams :: Array Exam, sisu :: Sisu }

decoded :: forall a. DecodeJson a => String -> String -> Effect a
decoded name text = case parseJson text >>= decodeJson of
  Right value -> pure value
  Left problem -> throw (name <> ", " <> printJsonDecodeError problem)

course :: (Int -> String) -> Roadmap -> Course
course semester roadmap =
  { courses: Array.length taught
  , areas: Array.length (Array.filter (\track -> track.course == "Computing") roadmap.tracks)
  , lessons: Array.length lessons
  , hours: Int.round (Int.toNumber (sum (lessons <#> _.minutes)) / 60.0)
  , semesters: Array.length roadmap.stages
  , stages: Array.mapWithIndex stage (Array.zip roadmap.stages pictured)
  }
  where
  taught = taughtIn "Computing" roadmap
  lessons = Array.concatMap (fromMaybe [] <<< _.lessons) taught
  tracksOf slugs = Array.mapMaybe (\slug -> _.track <$> Array.find (\topic -> topic.slug == slug) taught) slugs
  pictured = Array.foldl pick [] (roadmap.stages <#> \each -> tracksOf each.slugs)
  pick chosen candidates = Array.snoc chosen (fromMaybe "Foundations" (Array.find (\track -> not (Array.elem track chosen)) candidates <|> Array.head candidates))
  stage index (Tuple { name, summary } track) =
    { name
    , note: semester (index + 1)
    , summary
    , track
    }

subjects :: String -> String -> Roadmap -> Array Card
subjects chosen unit roadmap = Array.filter (\track -> track.course == chosen) roadmap.tracks <#> \track ->
  let
    topics = Array.filter (\topic -> topic.track == track.track) roadmap.topics <#> _.title
  in
    { name: track.name
    , note: show (Array.length topics) <> " " <> (if Array.length topics == 1 then String.take (String.length unit - 1) unit else unit)
    , summary: Array.intercalate ", " (Array.take 3 topics)
    , track: track.track
    }

entrance :: Exam -> Boolean
entrance { exam } = Array.elem exam [ "enem", "fuvest", "unicamp", "unesp" ]

taughtIn :: String -> Roadmap -> Array Topic
taughtIn chosen roadmap = Array.filter (\topic -> Array.elem topic.track tracks) roadmap.topics
  where
  tracks = Array.filter (\track -> track.course == chosen) roadmap.tracks <#> _.track

examName :: String -> String
examName = case _ of
  "enem" -> "ENEM"
  "fuvest" -> "Fuvest"
  "unicamp" -> "Unicamp"
  "unesp" -> "Unesp"
  other -> other

found :: Sources -> Effect Found
found sources = do
  roadmap :: Roadmap <- decoded "roadmap.json" sources.roadmap
  translated :: Roadmap <- decoded "roadmap.en.json" sources.translated
  exams :: Array Exam <- decoded "questions/index.json" sources.questions
  sisu :: Sisu <- decoded "sisu/2026.json" sources.sisu
  pure
    { roadmap
    , translated
    , exams
    , sisu
    , facts:
        { pt: course (\number -> show number <> "º semestre") roadmap
        , en: course (\number -> "Semester " <> show number) translated
        , subjects: subjects "Enem" "assuntos" roadmap
        , careers: subjects "CivilService" "disciplinas" roadmap
        , careerTopics: Array.length (taughtIn "CivilService" roadmap)
        , careerLessons: sum (taughtIn "CivilService" roadmap <#> \topic -> Array.length (fromMaybe [] topic.lessons))
        , topics: Array.length (taughtIn "Enem" roadmap)
        , questions: sum (exams <#> _.count)
        , entranceQuestions: sum (Array.filter entrance exams <#> _.count)
        , careerQuestions: sum (Array.filter (not entrance) exams <#> _.count)
        , enemYears: Array.length (Array.nub (Array.filter (\exam -> exam.exam == "enem") exams <#> _.year))
        , offers: Array.length sisu.offers
        , banks: Array.nub (Array.filter entrance exams <#> _.exam) <#> \name ->
            let
              years = Array.filter (\exam -> exam.exam == name) exams
              sorted = Array.sort (years <#> _.year)
            in
              { name: examName name
              , questions: sum (years <#> _.count)
              , first: fromMaybe 0 (Array.head sorted)
              , last: fromMaybe 0 (Array.last sorted)
              }
        }
    }
