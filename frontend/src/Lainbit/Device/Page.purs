module Lainbit.Device.Page
  ( Line
  , Page
  , linesFrom
  , fromLines
  , keyOf
  , checkName
  , isJournal
  , withoutProperties
  , infoOf
  , linksTo
  , backlinksIn
  , renamed
  , normalize
  , latestBy
  , welcome
  ) where

import Prelude

import Data.Argonaut.Core (Json, toArray, toNumber, toObject, toString)
import Data.Argonaut.Core as Json
import Data.Array as Array
import Data.Array.NonEmpty as NonEmpty
import Data.Int as Int
import Data.Map as Map
import Data.Maybe (Maybe(..), fromMaybe, isJust, isNothing, maybe)
import Data.Number (nan)
import Data.String (Pattern(..), joinWith, split, stripPrefix, toLower, trim)
import Data.String.CodeUnits as CodeUnits
import Data.String.Regex (Regex)
import Data.String.Regex as Regex
import Data.String.Regex.Flags as Flags
import Data.String.Regex.Unsafe (unsafeRegex)
import Data.Traversable (mapAccumL, traverse)
import Data.Tuple (Tuple(..))
import Effect (Effect)
import Effect.Exception (throw)
import Foreign.Object as Object
import Lainbit.Exam.Days (fromIso)
import Lainbit.Properties as Properties
import Lainbit.Types (Backlink, PageInfo)

type Line = { indent :: Number, text :: String }

type Page = { name :: String, lines :: Array Line }

linesFrom :: Json -> Maybe (Array Line)
linesFrom = toArray >=> traverse \json -> do
  block <- toObject json
  text <- Object.lookup "text" block >>= toString
  pure { indent: fromMaybe nan (Object.lookup "indent" block >>= toNumber), text }

fromLines :: Array Line -> Json
fromLines = Json.fromArray <<< map \{ indent, text } ->
  Json.fromObject (Object.fromFoldable [ Tuple "indent" (Json.fromNumber indent), Tuple "text" (Json.fromString text) ])

keyOf :: String -> String
keyOf = toLower <<< trim

checkName :: String -> Effect Unit
checkName name = when (name == "" || trim name /= name || CodeUnits.length name > 200) do
  throw "Nome de página inválido: vazio, longo demais ou com espaço nas pontas."

isJournal :: String -> Boolean
isJournal name = Regex.test day name && isJust (fromIso name)

day :: Regex
day = unsafeRegex "^[1-9]\\d{3}-\\d{2}-\\d{2}$" Flags.noFlags

withoutProperties :: String -> String
withoutProperties = joinWith "\n" <<< Array.filter (isNothing <<< Properties.fromText) <<< split (Pattern "\n")

linksIn :: String -> Array String
linksIn text = Array.filter (_ /= "") (map (trim <<< inside) (Array.catMaybes found))
  where
  found = maybe [] NonEmpty.toArray (Regex.match link text)
  inside whole = CodeUnits.slice 2 (CodeUnits.length whole - 2) whole

link :: Regex
link = unsafeRegex "\\[\\[([\\s\\S]*?)\\]\\]" Flags.global

linksTo :: String -> String -> Boolean
linksTo name text = Array.any (\other -> keyOf other == keyOf name) (linksIn text)

renamed :: String -> String -> Array Line -> Array Line
renamed old to = map \line -> line { text = Regex.replace' link follow line.text }
  where
  follow whole = case _ of
    [ Just name ] | keyOf name == keyOf old -> "[[" <> to <> "]]"
    _ -> whole

normalize :: Array Line -> Array Line
normalize lines = (mapAccumL settle [] lines).value
  where
  settle open { indent, text } =
    let
      outer = Array.filter (_ < indent) open
    in
      { accum: Array.snoc outer indent, value: { indent: Int.toNumber (Array.length outer), text } }

infoOf :: Page -> PageInfo
infoOf { name, lines } =
  { name
  , journal: isJournal name
  , preview: fromMaybe "" (Array.find isPlain (map (trim <<< withoutProperties <<< _.text) lines) >>= split (Pattern "\n") >>> Array.head)
  , links: latestBy keyOf (lines >>= linksIn <<< _.text)
  , properties: fromMaybe Object.empty (Array.head lines >>= Properties.fromText <<< _.text)
  }
  where
  isPlain text = text /= "" && isNothing (stripPrefix (Pattern "```") text)

backlinksIn :: String -> Page -> Array Backlink
backlinksIn name page = Array.filter (linksTo name <<< _.text) (map (\line -> { page: page.name, text: withoutProperties line.text }) page.lines)

latestBy :: forall a. (a -> String) -> Array a -> Array a
latestBy key items = Array.mapMaybe (\each -> Map.lookup each latest) (Array.nub (map key items))
  where
  latest = Map.fromFoldable (map (\item -> Tuple (key item) item) items)

welcome :: Page
welcome =
  { name: "Comece por aqui"
  , lines:
      [ top "icone:: 🌸\ncor:: rosa"
      , top "Esta página é sua. Mude, apague, faça o que quiser."
      , top "Digite `/` numa linha vazia para ver tudo que dá para inserir"
      , top "Escreva `[[` para ligar esta página a outra"
      , top "Marque `#card` numa pergunta e escreva a resposta dentro dela. Ela aparece em Revisar"
      , top "Quanto é $2^{10}$? #card"
      , inner "$1024$"
      , top "Para esconder um pedaço da frase, selecione as palavras e toque em Lacuna"
      , top "A {{mitocôndria}} faz a respiração celular #card"
      , top "Para treinar como na prova, escreva as alternativas como tarefas e marque a certa"
      , top "Qual destes biomas só existe no Brasil? #card"
      , inner "TODO Pampa"
      , inner "TODO Pantanal"
      , inner "DONE Caatinga"
      , inner "TODO Mata Atlântica"
      , inner "A Caatinga ocupa perto de 10% do país, quase toda no Nordeste."
      , top "Estuda para o vestibular? Abra Hoje e monte seu plano. Estuda computação? Abra Computação na lateral"
      ]
  }
  where
  top = { indent: 0.0, text: _ }
  inner = { indent: 1.0, text: _ }
