module Lainbit.Look
  ( Look
  , track
  , page
  , toneOf
  , inked
  , paintOf
  , colors
  , scenes
  , Sky
  , skyAt
  ) where

import Prelude

import Data.Array as Array
import Data.Char (toCharCode)
import Data.Foldable (foldl)
import Data.Maybe (Maybe(..), maybe)
import Data.String (Pattern(..), stripPrefix)
import Data.String.CodeUnits (toCharArray)
import Foreign.Object as Object
import Lainbit.Art (art)
import Lainbit.Dom (journalDay)
import Lainbit.Properties (Properties)
import Lainbit.Types (Topic)
import React.Basic (JSX, empty)

type Look = { tone :: String, art :: JSX }

track :: String -> Look
track name = { tone: "tone-" <> tone, art: art name }
  where
  tone = case name of
    "Foundations" -> "blue"
    "Mathematics" -> "yellow"
    "Interfaces" -> "purple"
    "Algorithms" -> "coral"
    "Systems" -> "green"
    "Networks" -> "pink"
    "Databases" -> "orange"
    "Software" -> "sand"
    "Intelligence" -> "lime"
    "Languages" -> "orange"
    "Theory" -> "pink"
    "Functional" -> "purple"
    "Career" -> "yellow"
    "Writing" -> "coral"
    "Portuguese" -> "yellow"
    "SchoolMath" -> "blue"
    "Physics" -> "purple"
    "Chemistry" -> "green"
    "Biology" -> "lime"
    "History" -> "orange"
    "Geography" -> "sand"
    _ -> "pink"

page :: Maybe Topic -> String -> Properties -> Look
page topic name properties =
  { tone: maybe natural.tone toneOf (Object.lookup "cor" properties)
  , art: case Object.lookup "capa" properties of
      Just "nenhuma" -> empty
      Just scene -> art scene
      Nothing -> natural.art
  }
  where
  natural = case topic, journalDay name of
    Just t, _ -> track t.track
    Nothing, Just _ -> { tone: "tone-purple", art: art "journal" }
    Nothing, Nothing -> { tone: toneFor name, art: art "sheet" }

toneOf :: String -> String
toneOf name = maybe "" _.tone (Array.find (\color -> color.name == name) colors)

inked :: String -> String
inked name = "texto " <> name

paintOf :: String -> String
paintOf name = case stripPrefix (Pattern "texto ") name of
  Just ink -> "is-inked " <> toneOf ink
  Nothing -> "is-colored " <> toneOf name

toneFor :: String -> String
toneFor name = maybe "tone-purple" _.tone (Array.index colors (hash name `mod` Array.length colors))

colors :: Array { name :: String, tone :: String }
colors =
  [ { name: "azul", tone: "tone-blue" }
  , { name: "amarelo", tone: "tone-yellow" }
  , { name: "roxo", tone: "tone-purple" }
  , { name: "coral", tone: "tone-coral" }
  , { name: "verde", tone: "tone-green" }
  , { name: "laranja", tone: "tone-orange" }
  , { name: "rosa", tone: "tone-pink" }
  , { name: "lima", tone: "tone-lime" }
  , { name: "areia", tone: "tone-sand" }
  ]

scenes :: Array { name :: String, label :: String }
scenes =
  [ { name: "sheet", label: "Folha" }
  , { name: "Portuguese", label: "Livro" }
  , { name: "Writing", label: "Lápis" }
  , { name: "Foundations", label: "Notebook" }
  , { name: "Mathematics", label: "Esquadro" }
  , { name: "SchoolMath", label: "Gráfico" }
  , { name: "Interfaces", label: "Janela" }
  , { name: "Functional", label: "Lambda" }
  , { name: "Algorithms", label: "Degraus" }
  , { name: "Systems", label: "Servidor" }
  , { name: "Software", label: "Blocos" }
  , { name: "Languages", label: "Código" }
  , { name: "Theory", label: "Fita" }
  , { name: "Intelligence", label: "Rede" }
  , { name: "Networks", label: "Cadeado" }
  , { name: "Databases", label: "Tabelas" }
  , { name: "Career", label: "Mochila" }
  , { name: "Physics", label: "Pêndulo" }
  , { name: "Chemistry", label: "Frasco" }
  , { name: "Biology", label: "Planta" }
  , { name: "History", label: "Templo" }
  , { name: "Geography", label: "Globo" }
  , { name: "Society", label: "Conversa" }
  , { name: "journal", label: "Calendário" }
  , { name: "cards", label: "Cartões" }
  , { name: "flame", label: "Fogo" }
  , { name: "sleep", label: "Dormindo" }
  ]

hash :: String -> Int
hash = foldl (\total char -> (total * 31 + toCharCode char) `mod` 9973) 7 <<< toCharArray

type Sky = { time :: String, greeting :: String }

skyAt :: Int -> Sky
skyAt hour
  | hour < 5 = { time: "is-late", greeting: "Ainda por aqui?" }
  | hour < 12 = { time: "is-morning", greeting: "Bom dia!" }
  | hour < 18 = { time: "is-evening", greeting: "Boa tarde!" }
  | hour < 23 = { time: "is-night", greeting: "Boa noite!" }
  | otherwise = { time: "is-late", greeting: "Boa noite!" }
