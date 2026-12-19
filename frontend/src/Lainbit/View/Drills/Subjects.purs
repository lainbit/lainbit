module Lainbit.View.Drills.Subjects
  ( Subject
  , Look
  , lookOf
  , subjectTile
  , mixedTile
  , goal
  , goalBar
  , thousands
  , counted
  ) where

import Prelude

import Data.Array as Array
import Data.Maybe (Maybe(..), isJust, maybe)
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
  "didatica" -> dressed "Education" "pink"
  "psicologia-educacao" -> dressed "Intelligence" "purple"
  "curriculo-escolar" -> dressed "Languages" "sand"
  "legislacao-educacional" -> dressed "CivilService" "lime"
  "educacao-inclusiva" -> dressed "Society" "coral"
  "alfabetizacao-letramento" -> dressed "pencil" "yellow"
  "gestao-escolar" -> dressed "Systems" "green"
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
          { className: "drill-goal-head"
          , children:
              [ R.div { className: "drill-words", children: [ R.h2_ [ R.text title ], R.span_ [ R.text fact ] ] }
              , R.p { className: "drill-count", children: [ R.strong_ [ R.text (show done) ], R.text (" de " <> show dailyGoal) ] }
              ]
          }
      , R.ol
          { className: "drill-crowd"
          , role: "img"
          , _aria: Object.singleton "label" (show done <> " de " <> show dailyGoal <> " questões hoje")
          , children: Array.mapWithIndex seat (slotsOf results)
          }
      ]
  }
  where
  results = resultsOn today answers
  done = Array.length results
  rights = Array.length (Array.filter identity results)
  left = dailyGoal - done

  title
    | done == 0 = "Acorde os dez ursinhos de hoje"
    | left == 1 = "Falta só um ursinho"
    | left > 0 = "Faltam " <> show left <> " ursinhos"
    | otherwise = "Todos acordados, meta batida"

  fact
    | done == 0 && streak > 0 = counted streak "dia seguido" "dias seguidos" <> ". Responda uma hoje para continuar."
    | done == 0 = "Cada questão que você responde acorda um."
    | otherwise = counted rights "acerto" "acertos" <> " hoje" <> (if streak > 1 then ", " <> show streak <> " dias seguidos" else "")

  seat index result = R.li
    { key: show index
    , className: "drill-seat" <> markOf result <> (if index == done then " is-next" else "")
    , children: [ if isJust result then art "bit" else R.span { className: "drill-bear" } ]
    }

  days = Object.fromFoldable (map (\answer -> Tuple answer.day unit) answers)
  streak = maybe 0 (\day -> if studied day then run day else run (day - 1)) (fromIso today)
  studied day = Object.member (toIso day) days
  run day = if studied day then 1 + run (day - 1) else 0

goalBar :: String -> Array Answer -> JSX
goalBar today answers = R.div
  { className: "drill-goal-bar"
  , children:
      [ R.p
          { className: "drill-label"
          , children:
              [ R.text (if done >= dailyGoal then "Meta de hoje batida" else "Meta de hoje")
              , R.strong_ [ R.text (show done <> " de " <> show dailyGoal) ]
              ]
          }
      , R.div
          { className: "drill-bears"
          , role: "img"
          , _aria: Object.singleton "label" (show done <> " de " <> show dailyGoal <> " questões hoje")
          , children: Array.mapWithIndex bear (slotsOf results)
          }
      ]
  }
  where
  results = resultsOn today answers
  done = Array.length results
  bear index result = R.span { key: show index, className: "drill-bear" <> markOf result, title: maybe "Ainda dormindo" (if _ then "Acertou" else "Errou") result }

resultsOn :: String -> Array Answer -> Array Boolean
resultsOn today = map _.right <<< Array.filter (\answer -> answer.day == today)

slotsOf :: Array Boolean -> Array (Maybe Boolean)
slotsOf results = shown <> Array.replicate (dailyGoal - Array.length shown) Nothing
  where
  shown = map Just (Array.takeEnd dailyGoal results)

markOf :: Maybe Boolean -> String
markOf = maybe "" (if _ then " is-right" else " is-wrong")

counted :: Int -> String -> String -> String
counted n one many = thousands n <> " " <> (if n == 1 then one else many)

thousands :: Int -> String
thousands n
  | n < 1000 = show n
  | otherwise = thousands (n / 1000) <> "." <> String.drop 1 (show (1000 + n `mod` 1000))
