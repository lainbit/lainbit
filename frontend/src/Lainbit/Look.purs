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
import Lainbit.Art (art)
import Lainbit.Dom (journalDay)
import Lainbit.Properties (Properties)
import Lainbit.Properties as Properties
import Lainbit.Types (Topic)
import Lainbit.Words.Look (aliases, words)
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
  { tone: maybe natural.tone toneOf (Properties.lookup Properties.Color properties)
  , art: case Properties.lookup Properties.Scene properties of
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

colors :: Array { name :: String, tone :: String, label :: String, alias :: String }
colors =
  [ color "azul" "tone-blue" _.azul
  , color "amarelo" "tone-yellow" _.amarelo
  , color "roxo" "tone-purple" _.roxo
  , color "coral" "tone-coral" _.coral
  , color "verde" "tone-green" _.verde
  , color "laranja" "tone-orange" _.laranja
  , color "rosa" "tone-pink" _.rosa
  , color "lima" "tone-lime" _.lima
  , color "areia" "tone-sand" _.areia
  ]
  where
  color name tone labelOf = { name, tone, label: labelOf words.colors, alias: labelOf aliases.colors }

scenes :: Array { name :: String, label :: String }
scenes =
  [ { name: "sheet", label: words.scenes.sheet }
  , { name: "Portuguese", label: words.scenes.book }
  , { name: "Writing", label: words.scenes.pencil }
  , { name: "Foundations", label: words.scenes.notebook }
  , { name: "Mathematics", label: words.scenes.setSquare }
  , { name: "SchoolMath", label: words.scenes.chart }
  , { name: "Interfaces", label: words.scenes.window }
  , { name: "Functional", label: words.scenes.lambda }
  , { name: "Algorithms", label: words.scenes.steps }
  , { name: "Systems", label: words.scenes.server }
  , { name: "Software", label: words.scenes.blocks }
  , { name: "Languages", label: words.scenes.code }
  , { name: "Theory", label: words.scenes.tape }
  , { name: "Intelligence", label: words.scenes.network }
  , { name: "Networks", label: words.scenes.padlock }
  , { name: "Databases", label: words.scenes.tables }
  , { name: "Career", label: words.scenes.backpack }
  , { name: "Physics", label: words.scenes.pendulum }
  , { name: "Chemistry", label: words.scenes.flask }
  , { name: "Biology", label: words.scenes.plant }
  , { name: "History", label: words.scenes.temple }
  , { name: "Geography", label: words.scenes.globe }
  , { name: "Society", label: words.scenes.chat }
  , { name: "journal", label: words.scenes.calendar }
  , { name: "cards", label: words.scenes.cards }
  , { name: "flame", label: words.scenes.flame }
  , { name: "sleep", label: words.scenes.sleeping }
  ]

hash :: String -> Int
hash = foldl (\total char -> (total * 31 + toCharCode char) `mod` 9973) 7 <<< toCharArray

type Sky = { time :: String, greeting :: String }

skyAt :: Int -> Sky
skyAt hour
  | hour < 5 = { time: "is-late", greeting: words.greetings.late }
  | hour < 12 = { time: "is-morning", greeting: words.greetings.morning }
  | hour < 18 = { time: "is-evening", greeting: words.greetings.afternoon }
  | hour < 23 = { time: "is-night", greeting: words.greetings.evening }
  | otherwise = { time: "is-late", greeting: words.greetings.evening }
