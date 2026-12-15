module Lainbit.View.Path
  ( path
  , stagesOf
  , nextOnPath
  , trackNameOf
  , bearState
  ) where

import Prelude

import Control.Alt ((<|>))
import Data.Array as Array
import Data.Maybe (Maybe(..), fromMaybe, isJust, isNothing, maybe)
import Lainbit.Art (art, edge)
import Lainbit.Look as Look
import Lainbit.Route (Route(..), href)
import Lainbit.Types (Course(..), Roadmap, Stage, Status(..), Topic, statusClass)
import Lainbit.View.Icon as Icon
import Lainbit.View.Topic (courseTopics, lectureTime)
import React.Basic (JSX, empty)
import React.Basic.DOM as R

type Chapter = { number :: Int, stage :: Stage, topics :: Array Topic }

stagesOf :: Roadmap -> Array Chapter
stagesOf plan = Array.mapWithIndex chapter plan.stages
  where
  chapter index stage =
    { number: index + 1
    , stage
    , topics: Array.mapMaybe (\slug -> Array.find (\t -> t.slug == slug) plan.topics) stage.slugs
    }

nextOnPath :: Roadmap -> Maybe Topic
nextOnPath plan = Array.find (\t -> t.status == Learning) onPath <|> Array.find (\t -> t.status == Available) onPath
  where
  onPath = Array.sortWith (fromMaybe top <<< _.step) (Array.filter (isJust <<< _.step) plan.topics)

trackNameOf :: Roadmap -> Topic -> String
trackNameOf plan topic = maybe "" _.name (Array.find (\t -> t.track == topic.track) plan.tracks)

bearState :: Topic -> String
bearState topic = case topic.status of
  Learned -> "is-learned"
  Learning -> "is-learning"
  Available -> "is-open"
  Locked -> "is-ahead"

isDone :: Chapter -> Boolean
isDone chapter = not (Array.null chapter.topics) && Array.all (\t -> t.status == Learned) chapter.topics

path :: Roadmap -> JSX
path plan = R.div
  { className: "course-page path-page"
  , children:
      [ R.header
          { className: "cover tone-green"
          , children:
              [ edge
              , art "Algorithms"
              , R.h1_ [ R.text "Computação" ]
              , if Array.null chapters then empty else R.p_ [ R.text lead ]
              , maybe empty begin (nextOnPath plan)
              ]
          }
      , R.ol { className: "stages", children: map chapterView chapters }
      , if Array.null chapters then empty else R.p
          { className: "path-more"
          , children:
              [ R.text ("Além do curso, há " <> show (Array.length optional) <> " disciplinas optativas para quando der vontade. ")
              , R.a { href: href (Trail ""), children: [ R.text "Ver todas as áreas" ] }
              , R.text " ou "
              , R.a { href: href Projects, children: [ R.text "escolher um projeto" ] }
              , R.text "."
              ]
          }
      ]
  }
  where
  chapters = stagesOf plan
  current = Array.find (not <<< isDone) chapters
  currentNumber = maybe 0 _.number current
  optional = Array.filter (isNothing <<< _.step) (courseTopics Computing plan)
  onPath = Array.concatMap _.topics chapters
  learned = Array.length (Array.filter (\t -> t.status == Learned) onPath)

  lead = case current of
    Nothing | not (Array.null chapters) -> "Você terminou os " <> show (Array.length chapters) <> " semestres. Agora é escolher as optativas e aprofundar."
    Just chapter | learned > 0 -> "Você está no " <> show chapter.number <> "º semestre, " <> chapter.stage.name <> ". " <> show learned <> " de " <> show (Array.length onPath) <> " disciplinas concluídas."
    _ -> "Um curso completo para estudar sozinho: " <> show (Array.length onPath) <> " disciplinas em " <> show (Array.length chapters) <> " semestres, cada uma com aulas inteiras de universidade, de graça. Nunca programou? Comece pela primeira."

  begin topic = R.div
    { className: "actions"
    , children: [ R.a { className: "button primary", href: href (Topic topic.slug), children: [ R.text ((if topic.status == Learning then "Continuar " else "Começar por ") <> topic.title) ] } ]
    }

  chapterView chapter =
    let
      done = isDone chapter
      count = Array.length (Array.filter (\t -> t.status == Learned) chapter.topics)
      state
        | done = "is-complete"
        | chapter.number == currentNumber = "is-current"
        | otherwise = "is-ahead"
    in
      R.li
        { key: show chapter.number
        , className: "stage " <> state
        , children:
            [ R.span { className: "stage-number", children: [ if done then Icon.check else R.text (show chapter.number) ] }
            , R.div
                { className: "stage-body"
                , children:
                    [ R.header_
                        [ R.h2_ [ R.small_ [ R.text (show chapter.number <> "º semestre") ], R.text chapter.stage.name ]
                        , R.span { className: "stage-count", children: [ R.text (show count <> " de " <> show (Array.length chapter.topics) <> lectureTime chapter.topics) ] }
                        ]
                    , R.p { className: "stage-summary", children: [ R.text chapter.stage.summary ] }
                    , R.ul { className: "stage-topics", children: map topicRow chapter.topics }
                    ]
                }
            ]
        }

  topicRow topic =
    let
      look = Look.track topic.track
    in
      R.li
        { key: topic.slug
        , children:
            [ R.a
                { className: "stage-topic " <> look.tone <> " " <> statusClass topic.status
                , href: href (Topic topic.slug)
                , children:
                    [ R.span { className: "stage-art", children: [ look.art ] }
                    , R.span
                        { className: "stage-name"
                        , children:
                            [ R.strong_ [ R.text topic.title ]
                            , R.small_ [ R.text (trackNameOf plan topic <> lectureTime [ topic ] <> " · " <> stateWord topic) ]
                            ]
                        }
                    , R.span { className: "bear " <> bearState topic }
                    ]
                }
            ]
        }

  stateWord topic = case topic.status of
    Learned -> "aprendido"
    Learning -> "estudando"
    Available -> "liberado"
    Locked -> case Array.find (\t -> Array.elem t.slug topic.prereqs && t.status /= Learned) plan.topics of
      Just missing -> "depois de " <> missing.title
      Nothing -> "mais adiante"
