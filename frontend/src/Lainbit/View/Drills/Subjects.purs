module Lainbit.View.Drills.Subjects
  ( Subject
  , Look
  , lookOf
  , subjectTile
  , mixedTile
  , sceneView
  , goal
  , bears
  , thousands
  , counted
  ) where

import Prelude

import Data.Array as Array
import Data.Maybe (Maybe(..), maybe)
import Data.String.CodeUnits as String
import Data.Tuple (Tuple(..))
import Foreign.Object as Object
import Lainbit.Art (art, prop)
import Lainbit.Exam.Days (fromIso, toIso)
import Lainbit.Exam.Questions (Answer)
import Lainbit.Route (Route(..), href)
import React.Basic (JSX)
import React.Basic.DOM as R

type Subject = { slug :: String, look :: Look, title :: String, fact :: String }

type Look = { scene :: String, tone :: String }

lookOf :: String -> Look
lookOf = case _ of
  "portugues-concursos" -> dressed "Portuguese" "yellow"
  "direito-administrativo" -> dressed "CivilService" "blue"
  "administracao-publica" -> dressed "Software" "pink"
  "direito-constitucional" -> dressed "History" "orange"
  "informatica-concursos" -> dressed "Foundations" "lime"
  "raciocinio-logico" -> dressed "Theory" "purple"
  "matematica-concursos" -> dressed "SchoolMath" "green"
  "redacao-concursos" -> dressed "Writing" "coral"
  "direito-civil" -> dressed "Courts" "sand"
  "processo-civil" -> dressed "calendar" "blue"
  "direito-penal" -> dressed "Police" "coral"
  "processo-penal" -> dressed "Networks" "yellow"
  "legislacao-penal-especial" -> dressed "flask" "purple"
  "direitos-humanos" -> dressed "Geography" "pink"
  "direito-do-trabalho" -> dressed "Career" "green"
  "processo-do-trabalho" -> dressed "clock" "orange"
  "direito-previdenciario" -> dressed "SocialSecurity" "lime"
  "direito-tributario" -> dressed "Revenue" "sand"
  "contabilidade-geral" -> dressed "Core" "coral"
  "estatistica-concursos" -> dressed "Mathematics" "blue"
  "matematica-financeira" -> dressed "Algorithms" "lime"
  "conhecimentos-bancarios" -> dressed "Banking" "purple"
  "vendas-negociacao" -> dressed "Society" "green"
  _ -> dressed "CivilService" "blue"
  where
  dressed scene tone = { scene, tone: "tone-" <> tone }

sceneView :: JSX -> JSX
sceneView picture = R.span { className: "drill-scene", children: [ picture ] }

subjectTile :: Subject -> JSX
subjectTile { slug, look, title, fact } = tile "" { slug, tone: look.tone, picture: prop look.scene, title, fact }

mixedTile :: JSX
mixedTile = tile " is-wide" { slug: "todas", tone: "tone-purple", picture: art "cards", title: "Tudo misturado", fact: "Deixe o ursinho sortear de todas as disciplinas" }

tile :: String -> { slug :: String, tone :: String, picture :: JSX, title :: String, fact :: String } -> JSX
tile kind { slug, tone, picture, title, fact } = R.li
  { key: slug
  , className: "drill-tile" <> kind
  , children:
      [ R.a
          { className: "drill-subject " <> tone
          , href: href (Drills slug)
          , children:
              [ sceneView picture
              , R.span { className: "drill-words", children: [ R.strong_ [ R.text title ], R.span_ [ R.text fact ] ] }
              ]
          }
      ]
  }

dailyGoal :: Int
dailyGoal = 10

goal :: String -> Array Answer -> JSX
goal today answers = R.section
  { className: "drill-goal"
  , children:
      [ R.div
          { className: "drill-words"
          , children: [ R.strong_ [ R.text title ], R.span_ [ R.text fact ] ]
          }
      , bears today answers
      ]
  }
  where
  results = map _.right (Array.filter (\answer -> answer.day == today) answers)
  done = Array.length results
  rights = Array.length (Array.filter identity results)
  title
    | done == 0 = "Dez questões por dia"
    | done < dailyGoal = "Faltam " <> show (dailyGoal - done) <> " para a meta de hoje"
    | otherwise = "Meta de hoje batida"

  fact
    | done == 0 && streak > 0 = counted streak "dia seguido" "dias seguidos" <> ". Responda uma hoje para continuar."
    | done == 0 = "Cada resposta acende um ursinho."
    | otherwise = counted rights "acerto" "acertos" <> " em " <> show done <> (if streak > 1 then ", " <> show streak <> " dias seguidos" else "")

  days = Object.fromFoldable (map (\answer -> Tuple answer.day unit) answers)
  streak = maybe 0 (\day -> if studied day then run day else run (day - 1)) (fromIso today)
  studied day = Object.member (toIso day) days
  run day = if studied day then 1 + run (day - 1) else 0

bears :: String -> Array Answer -> JSX
bears today answers = R.div
  { className: "drill-bears"
  , role: "img"
  , _aria: Object.singleton "label" (show (Array.length results) <> " de " <> show dailyGoal <> " questões hoje")
  , title: show (Array.length results) <> " de " <> show dailyGoal <> " questões hoje"
  , children: Array.mapWithIndex bear slots
  }
  where
  results = map _.right (Array.filter (\answer -> answer.day == today) answers)
  shown = map Just (Array.takeEnd dailyGoal results)
  slots = shown <> Array.replicate (dailyGoal - Array.length shown) Nothing
  bear index result = R.span { key: show index, className: "drill-bear" <> maybe "" (if _ then " is-right" else " is-wrong") result }

counted :: Int -> String -> String -> String
counted n one many = thousands n <> " " <> (if n == 1 then one else many)

thousands :: Int -> String
thousands n
  | n < 1000 = show n
  | otherwise = thousands (n / 1000) <> "." <> String.drop 1 (show (1000 + n `mod` 1000))
