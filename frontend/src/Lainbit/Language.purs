module Lainbit.Language
  ( Language(..)
  , Translated
  , language
  , pick
  , tag
  , code
  , isBrazilian
  , number
  , decimal
  , count
  , list
  , dress
  , follow
  ) where

import Prelude

import Data.Argonaut.Core (toObject, toString)
import Data.Argonaut.Parser (jsonParser)
import Data.Array as Array
import Data.Either (hush)
import Data.Int as Int
import Data.Maybe (Maybe(..), fromMaybe)
import Data.Nullable (toMaybe)
import Data.String.Regex (test)
import Data.String.Regex.Flags (ignoreCase)
import Data.String.Regex.Unsafe (unsafeRegex)
import Effect (Effect)
import Effect.Exception (try)
import Effect.Unsafe (unsafePerformEffect)
import Foreign.Object as Object
import Lainbit.Browser (Thing, call, construct, find, get, page, run, set, thing)

data Language = Portuguese | English

derive instance Eq Language

type Translated a = { pt :: a, en :: a }

detected :: Effect String
detected = do
  saved <- chosen
  case saved of
    Just wanted | wanted == "pt" || wanted == "en" -> pure wanted
    _ -> do
      tags <- spoken
      pure if Array.any (test portuguese) tags then "pt" else "en"
  where
  portuguese = unsafeRegex "^pt\\b" ignoreCase

chosen :: Effect (Maybe String)
chosen = do
  stored <- try do
    storage <- get "localStorage" page
    toMaybe <$> call "getItem" [ thing "lainbit.settings" ] storage
  pure do
    text <- join (hush stored)
    settings <- hush (jsonParser text) >>= toObject
    Object.lookup "language" settings >>= toString

spoken :: Effect (Array String)
spoken = do
  navigator <- get "navigator" page
  many <- find "languages" navigator
  one <- find "language" navigator
  pure (fromMaybe [ fromMaybe "" one ] many)

formatter :: String -> Array Thing -> Thing
formatter name options = unsafePerformEffect do
  kind <- get "Intl" page >>= get name
  construct kind ([ thing tag ] <> options)

numbers :: Thing
numbers = formatter "NumberFormat" []

lists :: Thing
lists = formatter "ListFormat" [ thing { style: "long", "type": "conjunction" } ]

language :: Language
language = unsafePerformEffect (fromCode <$> detected)
  where
  fromCode = case _ of
    "pt" -> Portuguese
    _ -> English

pick :: forall a. Translated a -> a
pick words = case language of
  Portuguese -> words.pt
  English -> words.en

isBrazilian :: Boolean
isBrazilian = language == Portuguese

code :: String
code = case language of
  Portuguese -> "pt"
  English -> "en"

tag :: String
tag = case language of
  Portuguese -> "pt-BR"
  English -> "en"

number :: Int -> String
number amount = unsafePerformEffect (call "format" [ thing (Int.toNumber amount) ] numbers)

decimals :: Thing
decimals = formatter "NumberFormat" [ thing { maximumFractionDigits: 1 } ]

decimal :: Number -> String
decimal amount = unsafePerformEffect (call "format" [ thing amount ] decimals)

count :: Int -> String -> String -> String
count amount one many = number amount <> " " <> if amount == 1 then one else many

list :: Array String -> String
list items = unsafePerformEffect (call "format" [ thing items ] lists)

dress :: { description :: String } -> Effect Unit
dress { description } = do
  document <- get "document" page
  root <- get "documentElement" document
  set "lang" tag root
  meta <- toMaybe <$> call "querySelector" [ thing "meta[name=description]" ] document
  case meta of
    Just found -> set "content" description found
    Nothing -> pure unit
  manifest <- toMaybe <$> call "querySelector" [ thing "link[rel=manifest]" ] document
  case manifest of
    Just found -> set "href" (pick { pt: "manifest.json", en: "manifest.en.json" }) found
    Nothing -> pure unit

follow :: Effect Unit
follow = do
  wanted <- detected
  when (wanted /= code) (get "location" page >>= run "reload" [])
