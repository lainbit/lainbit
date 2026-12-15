module Lainbit.Language
  ( Language(..)
  , Translated
  , language
  , pick
  , tag
  , code
  , isBrazilian
  , number
  , count
  , list
  , dress
  , follow
  ) where

import Prelude

import Data.Function.Uncurried (Fn2, runFn2)
import Data.Int as Int
import Data.Maybe (Maybe(..))
import Data.Nullable (toMaybe)
import Effect (Effect)
import Effect.Unsafe (unsafePerformEffect)
import Lainbit.Browser (call, get, page, run, set, thing)

data Language = Portuguese | English

derive instance Eq Language

type Translated a = { pt :: a, en :: a }

foreign import detected :: Effect String
foreign import numberImpl :: Fn2 String Number String
foreign import listImpl :: Fn2 String (Array String) String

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
number = runFn2 numberImpl tag <<< Int.toNumber

count :: Int -> String -> String -> String
count amount one many = number amount <> " " <> if amount == 1 then one else many

list :: Array String -> String
list = runFn2 listImpl tag

dress :: { description :: String } -> Effect Unit
dress { description } = do
  document <- get "document" page
  root <- get "documentElement" document
  set "lang" tag root
  meta <- toMaybe <$> call "querySelector" [ thing "meta[name=description]" ] document
  case meta of
    Just found -> set "content" description found
    Nothing -> pure unit

follow :: Effect Unit
follow = do
  wanted <- detected
  when (wanted /= code) (get "location" page >>= run "reload" [])
