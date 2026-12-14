module Lainbit.Copy (Latest, latest, save, bring) where

import Prelude

import Control.Alt ((<|>))
import Control.Monad.Error.Class (throwError)
import Control.Promise (toAffE)
import Data.Argonaut.Core (Json, fromObject, fromString, stringify, toObject)
import Data.Argonaut.Decode (class DecodeJson, decodeJson, parseJson)
import Data.Argonaut.Encode (encodeJson)
import Data.Array as Array
import Data.Either (Either(..), either, hush)
import Data.Foldable (foldM, for_)
import Data.FoldableWithIndex (forWithIndex_)
import Data.Int as Int
import Data.JSDate as JSDate
import Data.Maybe (Maybe(..), fromMaybe, isNothing, maybe)
import Data.Nullable (toMaybe)
import Data.String (Pattern(..), joinWith, length, split, stripPrefix, stripSuffix, toLower, trim)
import Data.Traversable (for)
import Data.Tuple (Tuple(..))
import Effect (Effect)
import Effect.Aff (Aff, attempt, message, runAff_)
import Effect.Class (liftEffect)
import Effect.Exception (error, try)
import Effect.Timer (setTimeout)
import Foreign.Object (Object)
import Foreign.Object as Object
import Lainbit.Browser (Thing, call, get, hear, make, page, run, set, thing)
import Lainbit.Copy.Crc as Crc
import Lainbit.Copy.Files (File, Note, files, fullCopy)
import Lainbit.Copy.Keeps as Keeps
import Lainbit.Copy.Zip (Method(..), Packed, Stamp)
import Lainbit.Copy.Zip as Zip
import Lainbit.Device as Device
import Lainbit.Dom (store, stored)
import Lainbit.Exam (Plan)

type Latest = { day :: String, time :: String }

latest :: Effect (Maybe Latest)
latest = do
  saved <- stored storageKey
  pure (saved >>= \text -> hush (parseJson text >>= decodeJson))

save :: Effect { file :: String, at :: Latest }
save = do
  stamp <- now
  kept <- storage
  text <- Device.backup
  source <- either (const (throwError unreadableHere)) pure (parseJson text)
  notes <- maybe (throwError unreadableHere) pure (read "pages" source)
  let
    at = { day: dayOf stamp, time: padded stamp.hour <> ":" <> padded stamp.minute }
    file = "lainbit-" <> at.day <> ".zip"
    essays = maybe [] _.essays (read "exam" source :: Maybe Plan)
  zip <- packed stamp (files at.day { notes: notes :: Array Note, essays, backup: withKeeps (Keeps.pick kept) source })
  download file zip
  void (try (store storageKey (stringify (encodeJson at))))
  pure { file, at }
  where
  unreadableHere = error "Não deu para montar a cópia. Recarregue a página e tente de novo."

withKeeps :: Object String -> Json -> String
withKeeps keeps source = stringify (maybe source (fromObject <<< Object.insert keepsKey (encodeJson (map fromString keeps))) (toObject source))

read :: forall a. DecodeJson a => String -> Json -> Maybe a
read key source = toObject source >>= Object.lookup key >>= decodeJson >>> hush

packed :: Stamp -> Array File -> Effect Thing
packed stamp all = do
  encoder <- make "TextEncoder" []
  parts <- for all \{ path, text } -> do
    content <- call "encode" [ thing text ] encoder
    size <- get "length" content
    crc <- checksum content
    let entry = { path, size, crc }
    opening <- bytes (Zip.header stamp entry)
    pure { entry, pieces: [ opening, content ] }
  closing <- bytes (Zip.closing stamp (map _.entry parts))
  make "Blob" [ thing (Array.concatMap _.pieces parts <> [ closing ]), thing { type: "application/zip" } ]

bytes :: Array Int -> Effect Thing
bytes numbers = make "Uint8Array" [ thing numbers ]

numbersIn :: Thing -> Effect (Array Int)
numbersIn content = get "Array" page >>= call "from" [ content ]

checksum :: Thing -> Effect Int
checksum content = do
  size <- get "length" content
  Crc.finish <$> foldM feed Crc.start (Array.range 0 (size / slice))
  where
  slice = 65536
  feed crc index = Crc.feed crc <$> (call "subarray" [ thing (index * slice), thing ((index + 1) * slice) ] content >>= numbersIn)

download :: String -> Thing -> Effect Unit
download name content = do
  addresses <- get "URL" page
  address <- call "createObjectURL" [ content ] addresses
  link <- get "document" page >>= call "createElement" [ thing "a" ]
  set "href" (address :: String) link
  set "download" name link
  run "click" [] link
  void (setTimeout 60000 (run "revokeObjectURL" [ thing address ] addresses))

now :: Effect Stamp
now = do
  moment <- JSDate.now
  let field part = Int.floor <$> part moment
  year <- field JSDate.getFullYear
  month <- field JSDate.getMonth
  day <- field JSDate.getDate
  hour <- field JSDate.getHours
  minute <- field JSDate.getMinutes
  second <- field JSDate.getSeconds
  pure { year, month: month + 1, day, hour, minute, second }

dayOf :: Stamp -> String
dayOf { year, month, day } = joinWith "-" [ show year, padded month, padded day ]

padded :: Int -> String
padded number = if number < 10 then "0" <> show number else show number

storage :: Effect (Object String)
storage = do
  all <- get "localStorage" page
  size <- get "length" all
  keys <- for (if size == 0 then [] else Array.range 0 (size - 1)) \index -> call "key" [ thing index ] all
  Object.fromFoldable <$> Array.catMaybes <$> for (Array.filter isOurs keys) \key -> do
    value <- stored key
    pure (Tuple key <$> value)

isOurs :: String -> Boolean
isOurs key = stripPrefix (Pattern "lainbit.") key /= Nothing

bring :: Effect Unit -> (String -> Effect Unit) -> Effect Unit
bring settle onError = do
  picker <- get "document" page >>= call "createElement" [ thing "input" ]
  set "type" "file" picker
  set "accept" ".zip,.json,application/zip,application/x-zip-compressed,application/octet-stream,application/json" picker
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

bringBack :: String -> Effect Unit
bringBack text = do
  let
    source = hush (parseJson text)
    names = source >>= read "pages" <#> map (_.name :: Note -> String)
  unless (maybe false (Array.all isName) names) (throwError (error (explain Foreign)))
  before <- storage
  result <- try do
    Device.bringBack text
    keepAll before (fromMaybe Object.empty (source >>= read keepsKey))
  for_ (either Just (const Nothing) result) \problem -> do
    rollBack before
    throwError problem

isName :: String -> Boolean
isName name = name /= "" && trim name == name && length name <= 200

keepAll :: Object String -> Object String -> Effect Unit
keepAll own saved = forWithIndex_ (Keeps.join own saved) \key text -> when (Object.lookup key own /= Just text) (store key text)

rollBack :: Object String -> Effect Unit
rollBack before = do
  after <- storage
  all <- get "localStorage" page
  for_ (Object.keys after) \key -> when (isNothing (Object.lookup key before)) (run "removeItem" [ thing key ] all)
  forWithIndex_ before \key text -> when (Object.lookup key after /= Just text) (store key text)

data Flaw = Foreign | Broken | Locked | Unpackable

explain :: Flaw -> String
explain = case _ of
  Foreign -> "Esse arquivo não é uma cópia do lainbit."
  Broken -> "Esse arquivo veio incompleto ou estragado. Suas notas daqui continuam como estavam. Baixe ou envie o arquivo de novo."
  Locked -> "Esse .zip tem senha. Abra no computador e escolha o arquivo " <> fullCopy <> " que está dentro dele."
  Unpackable -> "Este navegador não consegue abrir esse .zip. Abra você e escolha o arquivo " <> fullCopy <> " que está dentro dele."

fail :: forall a. Flaw -> Aff a
fail = throwError <<< error <<< explain

orFail :: forall a. Flaw -> Maybe a -> Aff a
orFail flaw = maybe (fail flaw) pure

textIn :: Thing -> Aff String
textIn file = do
  mark <- sliceOf file 0 4
  if Zip.isZip mark then unzipped file else toAffE (call "text" [] file)

sliceOf :: Thing -> Int -> Int -> Aff (Array Int)
sliceOf file from to = attempt (blobOf file from to >>= bufferOf >>= numbersOf) >>= either (const (fail Broken)) pure
  where
  numbersOf buffer = liftEffect (make "Uint8Array" [ buffer ] >>= numbersIn)

blobOf :: Thing -> Int -> Int -> Aff Thing
blobOf file from to = liftEffect (call "slice" [ thing from, thing to ] file)

bufferOf :: Thing -> Aff Thing
bufferOf blob = toAffE (call "arrayBuffer" [] blob)

unzipped :: Thing -> Aff String
unzipped file = do
  size <- liftEffect (get "size" file)
  ending <- sliceOf file (max 0 (size - Zip.tailSize)) size
  directory <- orFail Broken (Zip.directoryIn ending)
  unless (directory.at + directory.size < size) (fail Broken)
  entries <- sliceOf file directory.at (directory.at + directory.size) >>= Zip.entriesIn directory >>> orFail Broken
  entry <- orFail Foreign (Array.find (named fullCopy) entries <|> Array.find (\e -> endsWith ".json" e && not (isJunk e)) entries)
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
  named name entry = Array.last (split (Pattern "/") entry.path) == Just name && not (isJunk entry)
  endsWith ending entry = stripSuffix (Pattern ending) (toLower entry.path) /= Nothing
  isJunk entry = Array.any (\folder -> folder == "__MACOSX") (split (Pattern "/") entry.path)

matches :: Packed -> Thing -> Effect Boolean
matches entry content = do
  size <- get "length" content
  if size /= entry.size then pure false else (_ == entry.crc) <$> checksum content

inflated :: Thing -> Aff Thing
inflated raw = do
  opener <- liftEffect (try (make "DecompressionStream" [ thing "deflate-raw" ]))
  case opener of
    Left _ -> fail Unpackable
    Right stream -> attempt (open stream) >>= either (const (fail Broken)) pure
  where
  open stream = liftEffect do
    source <- call "stream" [] raw
    flow <- call "pipeThrough" [ stream ] source
    make "Response" [ flow ]
    >>= bufferOf

storageKey :: String
storageKey = "lainbit.copied"

keepsKey :: String
keepsKey = "keeps"
