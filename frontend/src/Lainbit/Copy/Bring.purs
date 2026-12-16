module Lainbit.Copy.Bring (bring) where

import Prelude

import Control.Alt ((<|>))
import Control.Monad.Error.Class (throwError)
import Data.Argonaut.Core (Json, toObject)
import Data.Argonaut.Decode (class DecodeJson, decodeJson, parseJson)
import Data.Array as Array
import Data.Either (Either(..), either, hush)
import Data.Int as Int
import Data.Foldable (for_)
import Data.FoldableWithIndex (forWithIndex_)
import Data.Maybe (Maybe(..), fromMaybe, maybe)
import Data.String (Pattern(..), joinWith, length, split, stripSuffix, toLower, trim)
import Effect (Effect)
import Effect.Aff (Aff, attempt, message, runAff_)
import Effect.Class (liftEffect)
import Effect.Exception (error, try)
import Foreign.Object (Object)
import Foreign.Object as Object
import Lainbit.Copy.Bytes as Copy
import Lainbit.Copy.Files (Note, fullCopy)
import Lainbit.Copy.Keeps as Keeps
import Lainbit.Copy.Storage as Storage
import Lainbit.Storage as Store
import Lainbit.Copy.Zip (Method(..), Packed)
import Lainbit.Copy.Zip as Zip
import Lainbit.Device as Device
import Lainbit.Dom.Bytes (Bytes)
import Lainbit.Dom.Bytes as Bytes
import Lainbit.Dom.Files (pick)
import Web.File.Blob (Blob, EndByte(..), StartByte(..), idxFromInt)
import Web.File.Blob as Blob
import Web.File.File as File
import Web.HTML (window)
import Web.HTML.Location as Location
import Web.HTML.Window as Window
import Lainbit.Words.Copy (words)

bring :: Effect Unit -> (String -> Effect Unit) -> Effect Unit
bring settle onError = pick { accept: joinWith "," accepted, capture: Nothing } \file ->
  flip runAff_ (textIn (File.toBlob file)) case _ of
    Left problem -> onError (message problem)
    Right text -> do
      settle
      try (bringBack text) >>= case _ of
        Left problem -> onError (message problem)
        Right _ -> window >>= Window.location >>= Location.reload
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
  when (Object.lookup key own /= Just text) (Store.writeText key text)

data Flaw = Foreign | Broken | Locked | Unpackable

explain :: Flaw -> String
explain = case _ of
  Foreign -> words.notACopy
  Broken -> words.broken
  Locked -> words.locked fullCopy
  Unpackable -> words.unpackable fullCopy

fail :: forall a. Flaw -> Aff a
fail = throwError <<< error <<< explain

orFail :: forall a. Flaw -> Maybe a -> Aff a
orFail flaw = maybe (fail flaw) pure

textIn :: Blob -> Aff String
textIn file = do
  mark <- sliceOf file 0 4
  if Zip.isZip mark then unzipped file else Bytes.textOf file

sliceOf :: Blob -> Int -> Int -> Aff (Array Int)
sliceOf file from to = attempt numbers >>= either (const (fail Broken)) pure
  where
  numbers = Bytes.ofBlob (blobOf file from to) >>= liftEffect <<< Bytes.toNumbers

blobOf :: Blob -> Int -> Int -> Blob
blobOf file from to = Blob.slice' (StartByte (idxFromInt from)) (EndByte (idxFromInt to)) file

unzipped :: Blob -> Aff String
unzipped file = do
  let size = Int.floor (Blob.size file)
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
  let raw = blobOf file start (start + entry.packed)
  readable <- if entry.method == Stored then Bytes.ofBlob raw else inflated raw
  isWhole <- liftEffect (matches entry readable)
  unless isWhole (fail Broken)
  liftEffect (Bytes.decode readable)
  where
  foldersOf entry = split (Pattern "/") entry.path
  isJunk entry = Array.elem "__MACOSX" (foldersOf entry)
  isFullCopy entry = Array.last (foldersOf entry) == Just fullCopy
  isJson entry = stripSuffix (Pattern ".json") (toLower entry.path) /= Nothing

matches :: Packed -> Bytes -> Effect Boolean
matches entry content = do
  size <- Bytes.size content
  if size == entry.size then eq entry.crc <$> Copy.checksum content else pure false

inflated :: Blob -> Aff Bytes
inflated raw = attempt (Bytes.inflate raw) >>= case _ of
  Left _ -> fail Broken
  Right Nothing -> fail Unpackable
  Right (Just content) -> pure content
