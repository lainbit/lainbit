module Lainbit.Copy.Bring (bring) where

import Prelude

import Control.Alt ((<|>))
import Control.Monad.Error.Class (throwError)
import Control.Promise (toAffE)
import Data.Argonaut.Core (Json, toObject)
import Data.Argonaut.Decode (class DecodeJson, decodeJson, parseJson)
import Data.Array as Array
import Data.Either (Either(..), either, hush)
import Data.Foldable (for_)
import Data.FoldableWithIndex (forWithIndex_)
import Data.Maybe (Maybe(..), fromMaybe, maybe)
import Data.Nullable (toMaybe)
import Data.String (Pattern(..), joinWith, length, split, stripSuffix, toLower, trim)
import Effect (Effect)
import Effect.Aff (Aff, attempt, message, runAff_)
import Effect.Class (liftEffect)
import Effect.Exception (error, try)
import Foreign.Object (Object)
import Foreign.Object as Object
import Lainbit.Browser (Thing, call, get, hear, make, page, run, set, thing)
import Lainbit.Copy.Bytes as Bytes
import Lainbit.Copy.Files (Note, fullCopy)
import Lainbit.Copy.Keeps as Keeps
import Lainbit.Copy.Storage as Storage
import Lainbit.Copy.Zip (Method(..), Packed)
import Lainbit.Copy.Zip as Zip
import Lainbit.Device as Device
import Lainbit.Dom (store)

bring :: Effect Unit -> (String -> Effect Unit) -> Effect Unit
bring settle onError = do
  picker <- get "document" page >>= call "createElement" [ thing "input" ]
  set "type" "file" picker
  set "accept" (joinWith "," accepted) picker
  void $ hear "change" false picker \_ -> do
    chosen <- get "files" picker >>= call "item" [ thing 0 ]
    for_ (toMaybe chosen) \file -> flip runAff_ (textIn file) case _ of
      Left problem -> onError (message problem)
      Right text -> do
        settle
        try (bringBack text) >>= case _ of
          Left problem -> onError (message problem)
          Right _ -> get "location" page >>= run "reload" []
  run "click" [] picker
  where
  accepted =
    [ ".zip"
    , ".json"
    , "application/zip"
    , "application/x-zip-compressed"
    , "application/octet-stream"
    , "application/json"
    ]

bringBack :: String -> Effect Unit
bringBack text = do
  let
    source = hush (parseJson text)
    names = source >>= read "pages" <#> map (_.name :: Note -> String)
  unless (maybe false (Array.all isName) names) (throwError (error (explain Foreign)))
  before <- Storage.contents
  result <- try do
    Device.bringBack text
    keepAll before (fromMaybe Object.empty (source >>= read Storage.keepsKey))
  for_ (either Just (const Nothing) result) \problem -> do
    Storage.rollBack before
    throwError problem

read :: forall a. DecodeJson a => String -> Json -> Maybe a
read key source = toObject source >>= Object.lookup key >>= decodeJson >>> hush

isName :: String -> Boolean
isName name = name /= "" && trim name == name && length name <= 200

keepAll :: Object String -> Object String -> Effect Unit
keepAll own saved = forWithIndex_ (Keeps.join own saved) \key text ->
  when (Object.lookup key own /= Just text) (store key text)

data Flaw = Foreign | Broken | Locked | Unpackable

explain :: Flaw -> String
explain = case _ of
  Foreign ->
    "Esse arquivo não é uma cópia do lainbit."
  Broken ->
    "Esse arquivo veio incompleto ou estragado. Suas notas daqui continuam como estavam. "
      <> "Baixe ou envie o arquivo de novo."
  Locked ->
    "Esse .zip tem senha. Abra no computador e " <> choose
  Unpackable ->
    "Este navegador não consegue abrir esse .zip. Abra você e " <> choose
  where
  choose = "escolha o arquivo " <> fullCopy <> " que está dentro dele."

fail :: forall a. Flaw -> Aff a
fail = throwError <<< error <<< explain

orFail :: forall a. Flaw -> Maybe a -> Aff a
orFail flaw = maybe (fail flaw) pure

textIn :: Thing -> Aff String
textIn file = do
  mark <- sliceOf file 0 4
  if Zip.isZip mark then unzipped file else toAffE (call "text" [] file)

sliceOf :: Thing -> Int -> Int -> Aff (Array Int)
sliceOf file from to = attempt numbers >>= either (const (fail Broken)) pure
  where
  numbers = do
    buffer <- blobOf file from to >>= bufferOf
    liftEffect (make "Uint8Array" [ buffer ] >>= Bytes.toNumbers)

blobOf :: Thing -> Int -> Int -> Aff Thing
blobOf file from to = liftEffect (call "slice" [ thing from, thing to ] file)

bufferOf :: Thing -> Aff Thing
bufferOf blob = toAffE (call "arrayBuffer" [] blob)

unzipped :: Thing -> Aff String
unzipped file = do
  size <- liftEffect (get "size" file)
  ending <- sliceOf file (max 0 (size - Zip.tailSize)) size
  directory <- orFail Broken (Zip.directoryIn ending)
  let directoryEnd = directory.at + directory.size
  unless (directoryEnd < size) (fail Broken)
  listing <- sliceOf file directory.at directoryEnd
  entries <- Array.filter (not <<< isJunk) <$> orFail Broken (Zip.entriesIn directory listing)
  entry <- orFail Foreign (Array.find isFullCopy entries <|> Array.find isJson entries)
  when entry.isLocked (fail Locked)
  when (entry.method == Unknown) (fail Unpackable)
  opening <- sliceOf file entry.at (entry.at + Zip.headerSize)
  start <- orFail Broken (Zip.contentStart entry opening)
  raw <- blobOf file start (start + entry.packed)
  content <- if entry.method == Stored then bufferOf raw else inflated raw
  readable <- liftEffect (make "Uint8Array" [ content ])
  isWhole <- liftEffect (matches entry readable)
  unless isWhole (fail Broken)
  liftEffect (make "TextDecoder" [] >>= call "decode" [ readable ])
  where
  foldersOf entry = split (Pattern "/") entry.path
  isJunk entry = Array.elem "__MACOSX" (foldersOf entry)
  isFullCopy entry = Array.last (foldersOf entry) == Just fullCopy
  isJson entry = stripSuffix (Pattern ".json") (toLower entry.path) /= Nothing

matches :: Packed -> Thing -> Effect Boolean
matches entry content = do
  size <- get "length" content
  if size == entry.size then eq entry.crc <$> Bytes.checksum content else pure false

inflated :: Thing -> Aff Thing
inflated raw = do
  opener <- liftEffect (try (make "DecompressionStream" [ thing "deflate-raw" ]))
  case opener of
    Left _ -> fail Unpackable
    Right stream -> attempt (open stream) >>= either (const (fail Broken)) pure
  where
  open stream = do
    source <- liftEffect (call "stream" [] raw)
    flow <- liftEffect (call "pipeThrough" [ stream ] source)
    liftEffect (make "Response" [ flow ]) >>= bufferOf
