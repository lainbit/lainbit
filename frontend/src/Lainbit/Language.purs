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
  , settingsKey
  ) where

import Prelude

import Data.Array as Array
import Data.Int as Int
import Data.Maybe (Maybe(..))
import Data.String.Regex (test)
import Data.String.Regex.Flags (ignoreCase)
import Data.String.Regex.Unsafe (unsafeRegex)
import Effect (Effect)
import Effect.Unsafe (unsafePerformEffect)
import Foreign.Object as Object
import Lainbit.Storage (Key)
import Lainbit.Storage as Storage
import Data.Foldable (traverse_)
import Lainbit.Dom.Element (first, root)
import Lainbit.Dom.Intl as Intl
import Web.DOM.Element as Element
import Web.HTML (window)
import Web.HTML.Location as Location
import Web.HTML.Navigator as Navigator
import Web.HTML.Window as Window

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
  settings <- Storage.read settingsKey
  pure (settings >>= Object.lookup "language")

spoken :: Effect (Array String)
spoken = do
  navigator <- window >>= Window.navigator
  many <- Navigator.languages navigator
  one <- Navigator.language navigator
  pure (if Array.null many then [ one ] else many)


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
number amount = numbers (Int.toNumber amount)

numbers :: Number -> String
numbers = Intl.number tag

decimal :: Number -> String
decimal = Intl.decimal tag

count :: Int -> String -> String -> String
count amount one many = number amount <> " " <> if amount == 1 then one else many

list :: Array String -> String
list = Intl.list tag

dress :: { description :: String } -> Effect Unit
dress { description } = do
  everything <- root
  Element.setAttribute "lang" tag everything
  let whole = Element.toParentNode everything
  first "meta[name=description]" whole >>= traverse_ (Element.setAttribute "content" description)
  first "link[rel=manifest]" whole >>= traverse_ (Element.setAttribute "href" (pick { pt: "manifest.json", en: "manifest.en.json" }))

follow :: Effect Unit
follow = do
  wanted <- detected
  when (wanted /= code) (window >>= Window.location >>= Location.reload)

settingsKey :: Key (Object.Object String)
settingsKey = Storage.key "lainbit.settings"
