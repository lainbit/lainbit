module Lainbit.View.Drills.Subjects
  ( Subject
  , lookOf
  , subjectRow
  , sticker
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
import Lainbit.Art (prop)
import Lainbit.Exam.Days (fromIso, toIso)
import Lainbit.Exam.Questions (Answer)
import Lainbit.Route (Route(..), href)
import Lainbit.Tone (trackTone)
import React.Basic (JSX)
import React.Basic.DOM as R

type Subject = { slug :: String, scene :: String, tone :: String, title :: String, fact :: String }

type Look = { scene :: String, tone :: String }

lookOf :: String -> Look
lookOf slug = { scene, tone: "tone-" <> trackTone scene }
  where
  scene = sceneOf slug

sceneOf :: String -> String
sceneOf = case _ of
  "portugues-concursos" -> "Portuguese"
  "raciocinio-logico" -> "Algorithms"
  "matematica-concursos" -> "SchoolMath"
  "informatica-concursos" -> "Foundations"
  "direito-constitucional" -> "History"
  "direito-administrativo" -> "Core"
  "redacao-concursos" -> "Writing"
  "direito-civil" -> "Courts"
  "processo-civil" -> "Courts"
  "direito-do-trabalho" -> "Career"
  "processo-do-trabalho" -> "Career"
  "direito-penal" -> "Police"
  "processo-penal" -> "Police"
  "legislacao-penal-especial" -> "Police"
  "direitos-humanos" -> "Society"
  "contabilidade-geral" -> "Revenue"
  "direito-tributario" -> "Revenue"
  "estatistica-concursos" -> "Mathematics"
  "conhecimentos-bancarios" -> "Banking"
  "matematica-financeira" -> "Banking"
  "vendas-negociacao" -> "Society"
  "direito-previdenciario" -> "SocialSecurity"
  _ -> "CivilService"

sticker :: String -> JSX
sticker scene = R.span { className: "drill-sticker", children: [ prop scene ] }

subjectRow :: Subject -> JSX
subjectRow { slug, scene, tone, title, fact } = R.li
  { key: slug
  , children:
      [ R.a
          { className: "drill-subject " <> tone
          , href: href (Drills slug)
          , children:
              [ sticker scene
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
