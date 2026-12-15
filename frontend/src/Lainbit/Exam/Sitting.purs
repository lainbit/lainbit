module Lainbit.Exam.Sitting
  ( Sitting
  , Choice
  , choices
  , load
  , save
  , clear
  , ordered
  , partsOf
  , responsesIn
  , titleOf
  ) where

import Prelude

import Data.Argonaut.Core (stringify)
import Data.Argonaut.Decode (decodeJson, parseJson)
import Data.Argonaut.Encode (encodeJson)
import Data.Array as Array
import Data.Either (hush)
import Data.Foldable (sum)
import Data.Maybe (Maybe(..), fromMaybe, maybe)
import Data.String (joinWith)
import Effect (Effect)
import Foreign.Object (Object)
import Foreign.Object as Object
import Lainbit.Browser (get, page, run, thing)
import Lainbit.Dom (store, stored)
import Lainbit.Exam (Part, areas)
import Lainbit.Exam.Questions (Question, Shelf)
import Lainbit.Exam.Questions as Bank
import Lainbit.Exam.Scale (Response)

type Sitting =
  { exam :: String
  , year :: Int
  , areas :: Array String
  , language :: Maybe String
  , chosen :: Object String
  , flagged :: Array String
  , at :: Int
  , minutes :: Int
  , started :: String
  }

type Choice = { label :: String, hint :: String, areas :: Array String, minutes :: Int, count :: Int }

choices :: Array Shelf -> String -> Int -> Array Choice
choices shelves exam year = days <> whole <> singles
  where
  here = Array.filter (\shelf -> shelf.exam == exam && shelf.year == year) shelves
  present = Array.filter (\area -> Array.any (\shelf -> shelf.area == area) here) (map _.id areas)
  countIn wanted = sum (map (\shelf -> min 45 shelf.count) (Array.filter (\shelf -> Array.elem shelf.area wanted) here))
  paced wanted = (countIn wanted * 10 / 3 + 4) / 5 * 5

  enemDays =
    [ { label: "1º dia", hint: "Linguagens e Humanas, 5h30", areas: [ "languages", "humanities" ], minutes: 330 }
    , { label: "2º dia", hint: "Natureza e Matemática, 5h", areas: [ "sciences", "math" ], minutes: 300 }
    ]

  days
    | exam /= "enem" = []
    | otherwise = map (\day -> { label: day.label, hint: day.hint, areas: day.areas, minutes: day.minutes, count: countIn day.areas }) (Array.filter (\day -> Array.all (\area -> Array.elem area present) day.areas) enemDays)

  whole
    | exam == "enem" || Array.length present < 2 = []
    | otherwise = [ { label: "Prova inteira", hint: "1ª fase, 5h", areas: present, minutes: 300, count: countIn present } ]

  singles = map (\area -> { label: nameOf area, hint: "", areas: [ area ], minutes: paced [ area ], count: countIn [ area ] }) present

nameOf :: String -> String
nameOf id = maybe id _.name (Array.find (\area -> area.id == id) areas)

titleOf :: { exam :: String, year :: Int, areas :: Array String } -> String
titleOf { exam, year, areas: wanted } = Bank.examName exam <> " " <> show year <> " · " <> part
  where
  part
    | exam == "enem" && wanted == [ "languages", "humanities" ] = "1º dia"
    | exam == "enem" && wanted == [ "sciences", "math" ] = "2º dia"
    | Array.length wanted > 1 = "prova inteira"
    | otherwise = joinWith ", " (map nameOf wanted)

ordered :: { areas :: Array String, language :: Maybe String } -> Array Question -> Array Question
ordered { areas: wanted, language } questions = Array.sortBy order (Array.filter fits questions)
  where
  fits q = Array.elem q.area wanted && maybe true (\mine -> maybe true (_ == mine) q.language) language
  rank q = fromMaybe 99 (Array.elemIndex q.area wanted)
  order a b = compare (rank a) (rank b) <> compare a.number b.number

partsOf :: Array String -> Array Question -> Object String -> Array Part
partsOf wanted questions chosen = map partFor wanted
  where
  partFor area =
    let
      own = Array.filter (\q -> q.area == area) questions
    in
      { area, right: Array.length (Array.filter (\q -> Object.lookup q.id chosen == Just q.answer) own), total: Array.length own }

responsesIn :: String -> Array Question -> Object String -> Array Response
responsesIn area questions chosen = map (\q -> { id: q.id, right: Object.lookup q.id chosen == Just q.answer }) (Array.filter (\q -> q.area == area) questions)

load :: Effect (Maybe Sitting)
load = do
  saved <- stored storageKey
  pure (saved >>= \text -> hush (parseJson text >>= decodeJson))

save :: Sitting -> Effect Unit
save sitting = store storageKey (stringify (encodeJson sitting))

clear :: Effect Unit
clear = get "localStorage" page >>= run "removeItem" [ thing storageKey ]

storageKey :: String
storageKey = "lainbit.sitting"
