module Lainbit.Device.Store
  ( readJson
  , writeJson
  , isMissing
  , pageNames
  , nameLike
  , readBlocks
  , writeBlocks
  , dropPage
  , readPage
  , readPages
  , writePage
  , readProgress
  , readProgressWith
  , writeProgress
  , reviseProgress
  ) where

import Prelude

import Data.Argonaut.Core (Json, stringify)
import Data.Argonaut.Core as Json
import Data.Argonaut.Parser (jsonParser)
import Data.Array as Array
import Data.Either (Either(..), either)
import Data.Maybe (Maybe, fromMaybe, isNothing, maybe)
import Data.String (Pattern(..), stripPrefix)
import Data.Traversable (traverse)
import Effect (Effect)
import Effect.Exception (throw, try)
import Lainbit.Device.Page (Page, fromLines, keyOf, linesFrom)
import Lainbit.Device.Progress (Progress)
import Lainbit.Device.Progress as Progress
import Web.HTML (window)
import Web.HTML.Window (localStorage)
import Web.Storage.Storage (Storage)
import Web.Storage.Storage as Storage

storage :: Effect Storage
storage = window >>= localStorage

readJson :: String -> Effect (Maybe Json)
readJson key = storage >>= Storage.getItem key >>= traverse (either throw pure <<< jsonParser)

writeJson :: String -> Json -> Effect Unit
writeJson key json = do
  written <- try (storage >>= Storage.setItem key (stringify json))
  case written of
    Left _ -> throw "Este navegador não deixou salvar, talvez por falta de espaço. Baixe uma cópia das suas notas em Personalizar."
    Right _ -> pure unit

isMissing :: String -> Effect Boolean
isMissing key = isNothing <$> (storage >>= Storage.getItem key)

pageNames :: Effect (Array String)
pageNames = do
  notes <- storage
  count <- Storage.length notes
  keys <- traverse (\index -> Storage.key index notes) (Array.filter (_ < count) (Array.range 0 count))
  pure (Array.sortWith keyOf (Array.mapMaybe (_ >>= stripPrefix (Pattern pagePrefix)) keys))

nameLike :: String -> Effect String
nameLike name = fromMaybe name <<< Array.find (\other -> keyOf other == keyOf name) <$> pageNames

readBlocks :: String -> Effect Json
readBlocks name = fromMaybe (Json.fromArray []) <$> readJson (pagePrefix <> name)

writeBlocks :: String -> Json -> Effect Unit
writeBlocks name = writeJson (pagePrefix <> name)

dropPage :: String -> Effect Unit
dropPage name = storage >>= Storage.removeItem (pagePrefix <> name)

readPage :: String -> Effect Page
readPage name = do
  blocks <- readBlocks name
  maybe (throw ("Unreadable page: " <> name)) (pure <<< { name, lines: _ }) (linesFrom blocks)

readPages :: Effect (Array Page)
readPages = pageNames >>= traverse readPage

writePage :: Page -> Effect Unit
writePage { name, lines } = writeBlocks name (fromLines lines)

readProgressWith :: Array String -> Effect Progress
readProgressWith sections = do
  progress <- readProgress
  unless (Array.all (Progress.has progress) sections) (throw "Unreadable progress")
  pure progress

readProgress :: Effect Progress
readProgress = readJson progressKey >>= maybe (pure Progress.none) (maybe (throw "Unreadable progress") pure <<< Progress.fromJson)

writeProgress :: Progress -> Effect Unit
writeProgress = writeJson progressKey <<< Progress.toJson

reviseProgress :: Array String -> (Progress -> Progress) -> Effect Unit
reviseProgress sections change = readProgressWith sections >>= writeProgress <<< change

pagePrefix :: String
pagePrefix = "lainbit.page."

progressKey :: String
progressKey = "lainbit.progress"
