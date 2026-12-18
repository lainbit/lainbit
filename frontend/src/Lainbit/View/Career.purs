module Lainbit.View.Career (mkCareer) where

import Prelude

import Control.Alt ((<|>))
import Data.Array as Array
import Data.Maybe (Maybe(..), fromMaybe, maybe)
import Effect (Effect)
import Foreign.Object as Object
import Lainbit.Art (edge, prop)
import Lainbit.Exam.Questions (Score)
import Lainbit.Exam.Questions as Bank
import Lainbit.Look as Look
import Lainbit.Route (Route(..), href)
import Lainbit.Storage as Storage
import Lainbit.Teachers (Teachers)
import Lainbit.Teachers as Teachers
import Lainbit.Types (Course(..), Roadmap, Status(..), Topic, Track)
import Lainbit.View.Drills.Subjects (counted, lookOf)
import Lainbit.View.Icon as Icon
import Lainbit.View.Parts (goalsDone)
import Lainbit.View.Select (Align(..), select)
import Lainbit.Words.Study (words)
import React.Basic (JSX, empty)
import React.Basic.DOM as R
import React.Basic.Hooks (Component, component, useLayoutEffect, useState', (/\))
import React.Basic.Hooks as React

type Props =
  { track :: String
  , plan :: Roadmap
  , teachers :: Teachers
  , prefer :: String -> Maybe String -> Effect Unit
  , questionsFor :: String -> Int
  }

type Opening = { title :: String, lead :: String }

mkCareer :: Component Props
mkCareer = component "Career" \props -> React.do
  last /\ setLast <- useState' core
  scores /\ setScores <- useState' ([] :: Array Score)

  useLayoutEffect props.track do
    Bank.loadAnswers >>= setScores <<< Bank.scores
    if props.track == "" then Storage.readText lastKey >>= setLast <<< fromMaybe core
    else Storage.writeText lastKey props.track
    pure (pure unit)

  pure (career props { track = if props.track == "" then last else props.track } scores)

lastKey :: String
lastKey = "lainbit.careers.last"

career :: Props -> Array Score -> JSX
career { track: wanted, plan: { topics, tracks }, teachers, prefer, questionsFor } scores = R.div
  { className: "exam career"
  , children:
      [ R.header
          { className: "cover " <> (Look.track chosen).tone
          , children:
              [ edge
              , (Look.track chosen).art
              , R.h1_ [ R.text opening.title ]
              , R.p_ [ R.text opening.lead ]
              , R.div
                  { className: "actions"
                  , children:
                      [ maybe empty begin next
                      , R.a { className: "button", href: href (Drills ""), children: [ R.text "Treinar questões" ] }
                      ]
                  }
              ]
          }
      , R.nav { className: "career-tabs", _aria: Object.singleton "label" "Carreiras", children: map tab own }
      , R.section
          { className: "career-part"
          , children:
              [ R.header_
                  [ R.h2_ [ R.text (if isCore then "Disciplinas básicas" else "Disciplinas") ]
                  , teacherChoice
                  ]
              , R.ul { className: "career-subjects", children: map subject mine }
              ]
          }
      , if isCore then empty
        else R.section
          { className: "career-part"
          , children:
              [ R.header_ [ R.h2_ [ R.text "A base que cai junto" ] ]
              , R.ul { className: "career-base", children: map basic (within core) }
              ]
          }
      ]
  }
  where
  own = Array.filter (\t -> t.course == CivilService) tracks
  chosen = if Array.any (\t -> t.track == wanted) own then wanted else core
  isCore = chosen == core
  opening = openingOf chosen
  mine = within chosen
  within track = Array.filter (\topic -> topic.track == track) topics
  next = Array.find (\t -> t.status == Learning) mine <|> Array.find (\t -> t.status == Available) mine <|> Array.find (\t -> t.status /= Learned) mine

  begin topic = R.a
    { className: "button primary"
    , href: href (Topic topic.slug)
    , children: [ R.text ((if topic.status == Learning then words.path.continue else words.path.startWith) topic.title) ]
    }

  tab :: Track -> JSX
  tab track = R.a
    { key: track.track
    , className: "career-tab " <> look.tone <> (if track.track == chosen then " is-chosen" else "")
    , href: href (Careers track.track)
    , _aria: if track.track == chosen then Object.singleton "current" "page" else Object.empty
    , children:
        [ look.art
        , R.strong_ [ R.text track.name ]
        , R.small_ [ R.text (if track.learned == 0 then counted (Array.length (within track.track)) "disciplina" "disciplinas" else words.outOf track.learned (Array.length (within track.track))) ]
        ]
    }
    where
    look = Look.track track.track

  subject :: Topic -> JSX
  subject topic = R.li
    { key: topic.slug
    , className: "career-subject " <> look.tone <> (if isNext then " is-suggested" else "")
    , children:
        [ R.a { className: "drill-scene", href: href (Topic topic.slug), tabIndex: -1, _aria: Object.singleton "hidden" "true", children: [ prop look.scene ] }
        , R.div
            { className: "career-words"
            , children:
                [ if isNext then R.span { className: "career-next", children: [ R.text (if topic.status == Learning then "Continue aqui" else "Comece por aqui") ] } else empty
                , R.h3_ [ R.a { href: href (Topic topic.slug), children: [ R.text topic.title ] } ]
                , R.p_ [ R.text topic.summary ]
                , before topic
                , progress topic
                ]
            }
        , R.div
            { className: "career-actions"
            , children:
                [ R.a { className: if isNext then "button primary" else "button", href: href (Topic topic.slug), children: [ R.text (studyLabel topic.status) ] }
                , case questionsFor topic.slug of
                    0 -> empty
                    total -> R.a { className: "button", href: href (Drills topic.slug), children: [ R.text (counted total "questão" "questões") ] }
                , case Array.find (\score -> score.slug == topic.slug) scores of
                    Just score -> R.small_ [ R.text ("Acertou " <> show score.right <> " de " <> show score.total) ]
                    Nothing -> empty
                ]
            }
        ]
    }
    where
    look = lookOf topic.slug
    isNext = map _.slug next == Just topic.slug

  basic topic = R.li
    { key: topic.slug
    , children:
        [ R.a
            { className: "career-basic " <> look.tone
            , href: href (Topic topic.slug)
            , children:
                [ R.span { className: "drill-scene", children: [ prop look.scene ] }
                , R.span { className: "career-words", children: [ R.strong_ [ R.text topic.title ], R.small_ [ R.text (stateOf topic) ] ] }
                ]
            }
        ]
    }
    where
    look = lookOf topic.slug

  before topic = case Array.filter (\t -> Array.elem t.slug topic.prereqs && t.status /= Learned) topics of
    [] -> empty
    missing -> R.p
      { className: "career-before"
      , children:
          [ R.text words.trail.easierAfter ] <> Array.intercalate [ R.text ", " ]
            (map (\t -> [ R.a { key: t.slug, href: href (Topic t.slug), children: [ R.text t.title ] } ]) missing)
      }

  teacherChoice = case Teachers.available mine of
    [] -> empty
    names -> select
      { id: ""
      , className: ""
      , label: "Professor"
      , align: End
      , value: fromMaybe "" (Teachers.preferred teachers chosen)
      , options: [ { value: "", label: words.trail.anyTeacher, hint: "" } ] <> map (\name -> { value: name, label: name, hint: "" }) names
      , onChange: \name -> prefer chosen (if name == "" then Nothing else Just name)
      }

progress :: Topic -> JSX
progress topic = R.div
  { className: "career-progress" <> (if topic.status == Learned then " is-done" else "")
  , children:
      [ R.span { className: "career-bar", style: R.css { "--done": show (percent topic) <> "%" } }
      , R.small_ ([ R.text (stateOf topic) ] <> if topic.status == Learned then [ Icon.check ] else [])
      ]
  }

percent :: Topic -> Int
percent topic
  | topic.status == Learned = 100
  | otherwise = Array.length (goalsDone topic) * 100 / max 1 (Array.length topic.goals)

stateOf :: Topic -> String
stateOf topic
  | topic.status == Learned = "Concluída"
  | Array.null (goalsDone topic) = counted (Array.length topic.goals) "assunto" "assuntos"
  | otherwise = words.outOf (Array.length (goalsDone topic)) (Array.length topic.goals) <> " assuntos"

studyLabel :: Status -> String
studyLabel = case _ of
  Learned -> "Rever"
  Learning -> "Continuar"
  _ -> "Estudar"

core :: String
core = "Core"

openingOf :: String -> Opening
openingOf = case _ of
  "Courts" -> { title: "Tribunais", lead: "Para concursos como TJ, TRT e TRF." }
  "Police" -> { title: "Carreira policial", lead: "Para concursos como PF, PRF e Polícia Civil." }
  "Revenue" -> { title: "Carreira fiscal", lead: "Para concursos como Receita Federal, Sefaz e ISS." }
  "Banking" -> { title: "Carreira bancária", lead: "Para concursos como Banco do Brasil e Caixa." }
  "SocialSecurity" -> { title: "INSS", lead: "Para a prova de técnico do INSS." }
  _ -> { title: "Comece pela base", lead: "O que cai em quase todo edital, seja qual for a carreira." }
