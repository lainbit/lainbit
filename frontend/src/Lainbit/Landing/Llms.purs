module Lainbit.Landing.Llms (llms, llmsFull) where

import Prelude

import Data.Array as Array
import Data.Foldable (foldMap, sum)
import Data.Int as Int
import Data.Maybe (fromMaybe)
import Data.String (joinWith)
import Lainbit.Landing.Facts (Exam, entrance, examName, Found, Roadmap, Topic)

lines :: Array String -> String
lines = joinWith "\n"

summary :: Found -> String
summary { facts } =
  "> lainbit is a free and open source study app with three courses. One is a computer science degree built from "
    <> show facts.en.courses
    <> " complete university lecture series. Another is a daily study plan for ENEM and the Brazilian university entrance exams, with "
    <> show facts.entranceQuestions
    <> " past exam questions. The third prepares for Brazilian civil service exams (concursos), with "
    <> show facts.careerQuestions
    <> " past exam questions. There is no account, and notes stay in the browser and export as Markdown."

exams :: Array Exam -> String
exams list = joinWith "\n"
  ( names <#> \name ->
      let
        found = Array.filter (\exam -> exam.exam == name) list
        years = Array.sort (Array.nub (found <#> _.year))
      in
        "- " <> examName name <> ", " <> show (sum (found <#> _.count)) <> " questions from " <> joinWith ", " (show <$> years)
  )
  where
  names = Array.nub (list <#> _.exam)

llms :: String -> Found -> String
llms site known@{ facts } = lines
  [ "# lainbit"
  , ""
  , summary known
  , ""
  , "The app runs at " <> site <> "/app and works offline. Each discipline is a page with its lectures, notes written beside the video, learning goals and spaced review cards."
  , ""
  , "## Computer science"
  , ""
  , "- [Course page in English](" <> site <> "/en), what the course is and how it works"
  , "- [Full curriculum](" <> site <> "/llms-full.txt), every discipline with its lecture series, goals and length"
  , "- " <> show facts.en.courses <> " disciplines, " <> show facts.en.lessons <> " lectures and about " <> show facts.en.hours <> " hours of video over " <> show facts.en.semesters <> " semesters"
  , ""
  , lines (Array.mapWithIndex (\index stage -> show (index + 1) <> ". " <> stage.name <> ". " <> stage.summary) facts.en.stages)
  , ""
  , "## ENEM and vestibulares"
  , ""
  , "- [Page in Portuguese](" <> site <> "/), the study plan for ENEM, Fuvest and Unicamp"
  , "- A daily plan sized to the minutes the student has each day, with spaced review, weekly essays and timed mock exams"
  , "- " <> show facts.topics <> " topics across " <> joinWith ", " (facts.subjects <#> _.name)
  , "- [Sisu 2026 cutoff scores](" <> site <> "/sisu), " <> show facts.offers <> " course offers with their cutoff scores and weights, one page per course and per institution, from the open data of the Ministry of Education"
  , ""
  , exams (Array.filter entrance known.exams)
  , ""
  , "## Concursos"
  , ""
  , "- " <> show facts.careerTopics <> " disciplines with " <> show facts.careerLessons <> " free lectures across " <> joinWith ", " (facts.careers <#> _.name)
  , "- " <> show facts.careerQuestions <> " questions from past civil service exams with the official answers"
  , ""
  , "## Data"
  , ""
  , "- [Curriculum in Portuguese](" <> site <> "/roadmap.json)"
  , "- [Curriculum in English](" <> site <> "/roadmap.en.json)"
  , "- [Question bank index](" <> site <> "/questions/index.json)"
  , "- [Source code](https://github.com/lainbit/lainbit)"
  , ""
  ]

hours :: Topic -> Int
hours topic = Int.round (Int.toNumber (sum (fromMaybe [] topic.lessons <#> _.minutes)) / 60.0)

discipline :: Topic -> String
discipline topic = lines
  [ "#### " <> topic.title
  , ""
  , topic.summary
  , ""
  , foldMap (\source -> "- Lecture series, [" <> source.title <> "](" <> source.url <> ")\n") (Array.head (fromMaybe [] topic.resources))
      <> "- "
      <> show (Array.length (fromMaybe [] topic.lessons))
      <> " lectures, about "
      <> show (hours topic)
      <> " hours"
  , goals topic
  ]

goals :: Topic -> String
goals topic = case fromMaybe [] topic.goals of
  [] -> ""
  list -> "- Goals, " <> joinWith "; " list <> "\n"

curriculum :: String -> Roadmap -> String
curriculum title roadmap = lines
  [ "## " <> title
  , ""
  , lines (Array.mapWithIndex semester roadmap.stages)
  ]
  where
  semester index stage = lines
    [ "### " <> show (index + 1) <> ". " <> stage.name
    , ""
    , stage.summary
    , ""
    , lines (Array.mapMaybe (\slug -> Array.find (\topic -> topic.slug == slug) roadmap.topics) stage.slugs <#> discipline)
    ]

school :: Roadmap -> String
school roadmap = lines
  [ "## ENEM and vestibulares, in Portuguese"
  , ""
  , lines
      ( Array.filter (\track -> track.course == "Enem") roadmap.tracks <#> \track -> lines
          [ "### " <> track.name
          , ""
          , lines
              ( Array.filter (\topic -> topic.track == track.track) roadmap.topics <#> \topic -> lines
                  [ "#### " <> topic.title
                  , ""
                  , topic.summary
                  , ""
                  , goals topic
                  ]
              )
          ]
      )
  ]

llmsFull :: String -> Found -> String
llmsFull site known = lines
  [ "# lainbit, full curriculum"
  , ""
  , summary known
  , ""
  , "This file lists everything the app teaches. The short version is at " <> site <> "/llms.txt."
  , ""
  , curriculum "Computer science, English curriculum" known.translated
  , curriculum "Computer science, Portuguese curriculum" known.roadmap
  , school known.roadmap
  , "## Question bank"
  , ""
  , exams known.exams
  , ""
  ]
