module Lainbit.Code.Worker.Haskell (main) where

import Prelude

import Data.Array as Array
import Data.Either (Either(..))
import Data.Foldable (for_, sum)
import Data.Maybe (Maybe(..), fromMaybe, isNothing)
import Data.Nullable (Nullable, toMaybe, toNullable)
import Data.String (Pattern(..), joinWith, split, stripPrefix, trim)
import Data.String as String
import Data.String.CodeUnits (charAt)
import Data.String.Regex (Regex, replace, test)
import Data.String.Regex.Flags (global, noFlags)
import Data.String.Regex.Unsafe (unsafeRegex)
import Effect (Effect)
import Effect.Aff (Aff, attempt, launchAff_)
import Effect.Class (liftEffect)
import Effect.Exception (error, try)
import Control.Monad.Error.Class (throwError)
import Control.Parallel (parTraverse)
import Control.Promise (toAffE)
import Data.Traversable (for)
import Data.Tuple (Tuple(..))
import Effect.Ref (Ref)
import Effect.Ref as Ref
import Effect.Uncurried (mkEffectFn1)
import Effect.Unsafe (unsafePerformEffect)
import Lainbit.Browser (Thing, call, get, make, page, set, the, thing)
import Lainbit.Code.Worker (Message, begin, blank, emit, finish, listen, loadScript, now, post, report, stored)

base :: String
base = "https://cdn.jsdelivr.net/gh/augustss/MicroHs@0.18.0.1/web-mhs/"

cellMark :: Int
cellMark = 29

chunkMark :: Int
chunkMark = 30

data Kind = Declaration | Alone

derive instance Eq Kind

type Chunk = { line :: Int, lines :: Array String, kind :: Kind }

type Reading =
  { cell :: Int
  , chunks :: Array Int
  , chunk :: Int
  , bytes :: Array Int
  , failing :: Boolean
  , problem :: Array String
  , over :: Boolean
  }

reading :: Ref Reading
reading = unsafePerformEffect (Ref.new { cell: -1, chunks: [], chunk: -1, bytes: [], failing: false, problem: [], over: false })

chunkLines :: Ref (Array (Array Int))
chunkLines = unsafePerformEffect (Ref.new [])

regex :: String -> Regex
regex text = unsafeRegex text noFlags

isBlank :: String -> Boolean
isBlank = String.null <<< trim

isIndented :: String -> Boolean
isIndented text = case charAt 0 text of
  Just ' ' -> true
  Just '\t' -> true
  _ -> false

isComment :: String -> Boolean
isComment = test (regex "^\\s*--")

withoutLiterals :: String -> String
withoutLiterals = replace (unsafeRegex "\"([^\"\\\\]|\\\\.)*\"|'([^'\\\\]|\\\\.)'" global) "\"\""

kindOf :: Array String -> Kind
kindOf lines =
  if test (regex "^(data|type|newtype|class|instance|deriving|infixl|infixr|infix|default|pattern|foreign)\\b") first then Declaration
  else if test (regex "^(import|let|:)") first then Alone
  else if test (regex "^([a-z_][\\w']*|\\([^)]*\\))(\\s*,\\s*([a-z_][\\w']*|\\([^)]*\\)))*\\s*::") first then Declaration
  else if test (regex "(^|[^!#$%&*+./<=>?@\\\\^|~:-])=($|[^!#$%&*+./<=>?@\\\\^|~:-])") (withoutLiterals (joinWith "\n" lines)) then Declaration
  else Alone
  where
  first = fromMaybe "" (Array.head lines)

chunks :: String -> Array Chunk
chunks source = group (map settle (Array.foldl step [] numbered))
  where
  numbered = Array.mapWithIndex (\index text -> { line: index + 1, text }) (split (Pattern "\n") source)
  step found row
    | isBlank row.text || isComment row.text || isIndented row.text = case Array.unsnoc found of
        Just { init, last } -> Array.snoc init last { lines = Array.snoc last.lines row.text }
        Nothing -> if isBlank row.text || isComment row.text then found else [ { line: row.line, lines: [ row.text ], kind: Alone } ]
    | otherwise = Array.snoc found { line: row.line, lines: [ row.text ], kind: Alone }
  settle chunk =
    let
      lines = Array.reverse (Array.dropWhile isBlank (Array.reverse chunk.lines))
    in
      chunk { lines = lines, kind = kindOf lines }
  group = Array.foldl join []
  join found chunk = case Array.unsnoc found of
    Just { init, last } | last.kind == Declaration && chunk.kind == Declaration ->
      Array.snoc init last { lines = last.lines <> chunk.lines }
    _ -> Array.snoc found chunk

script :: Array String -> { text :: String, lines :: Array (Array Int) }
script cells =
  { text: joinWith "\n" ([ ":set prompt=", ":set prompt-cont=" ] <> Array.concatMap _.inputs parts <> [ mark cellMark, "" ])
  , lines: map _.starts parts
  }
  where
  parts = map part cells
  part source =
    let
      found = withMain (chunks source)
    in
      { inputs: [ mark cellMark ] <> Array.concatMap input found, starts: map _.line found }
  input chunk = [ mark chunkMark ] <> case Array.head chunk.lines of
    Just first | chunk.kind == Alone && Array.length chunk.lines == 1 && String.take 1 first == ":" -> chunk.lines
    _ -> [ ":{" ] <> chunk.lines <> [ ":}" ]
  mark code = "putStr \"\\" <> show code <> "\""

withMain :: Array Chunk -> Array Chunk
withMain found = case Array.find defines found of
  Just chunk | not (Array.any calls found) -> Array.snoc found { line: chunk.line, lines: [ "main" ], kind: Alone }
  _ -> found
  where
  defines chunk = chunk.kind == Declaration && Array.any (test (regex "^main\\s*(::|=)")) chunk.lines
  calls chunk = chunk.kind == Alone && map trim chunk.lines == [ "main" ]

decode :: Array Int -> Effect String
decode bytes = do
  array <- make "Uint8Array" [ thing bytes ]
  make "TextDecoder" [] >>= call "decode" [ array ]

problemStart :: Regex
problemStart = regex "^(no location: error: |\\*\\*\\* Exception: |\"[^\"]*\": line \\d+)"

readLine :: Effect Unit
readLine = do
  current <- Ref.read reading
  text <- decode current.bytes
  Ref.modify_ (_ { bytes = [] }) reading
  if current.failing || test problemStart text then
    Ref.modify_ (_ { failing = true, problem = Array.snoc current.problem (fromMaybe text (stripPrefix (Pattern "no location: error: ") text)) }) reading
  else emit blank { text = text <> "\n" }

partial :: Effect Unit
partial = do
  current <- Ref.read reading
  unless (Array.null current.bytes) do
    text <- decode current.bytes
    Ref.modify_ (_ { bytes = [] }) reading
    if current.failing then Ref.modify_ (_ { problem = Array.snoc current.problem text }) reading
    else emit blank { text = text }

closeChunk :: Effect Unit
closeChunk = do
  partial
  current <- Ref.read reading
  when (current.failing && not (Array.null current.problem)) do
    starts <- Ref.read chunkLines
    let at = fromMaybe 0 (Array.index starts current.cell >>= flip Array.index current.chunk)
    emit blank { kind = "error", text = trim (joinWith "\n" current.problem), line = at }
    _ <- finish
    Ref.modify_ (_ { problem = [], over = true }) reading
    post { "type": "done" }

closeCell :: Int -> Effect Unit
closeCell total = do
  before <- Ref.read reading
  when (before.cell >= 0) closeChunk
  current <- Ref.read reading
  unless current.over (advance current)
  where
  advance current = do
    failed <- if current.cell >= 0 then finish else pure false
    let next = current.cell + 1
    if failed || next >= total then do
      Ref.modify_ (_ { over = true }) reading
      post { "type": "done" }
    else do
      when (current.cell < 0) (post { "type": "running" })
      Ref.modify_ (_ { cell = next, chunk = -1, failing = false, problem = [], bytes = [] }) reading
      begin next

hear :: Int -> Int -> Effect Unit
hear total code = do
  current <- Ref.read reading
  unless current.over do
    if code == cellMark then closeCell total
    else if current.cell < 0 then pure unit
    else if code == chunkMark then do
      when (current.chunk >= 0) closeChunk
      unlessOver $ Ref.modify_ (\now -> now { chunk = now.chunk + 1, failing = false }) reading
    else if code == 10 then readLine
    else Ref.modify_ (\now -> now { bytes = Array.snoc now.bytes code }) reading

unlessOver :: Effect Unit -> Effect Unit
unlessOver effect = do
  current <- Ref.read reading
  unless current.over effect

pieces :: Array { url :: String, size :: Number }
pieces =
  [ { url: base <> "mhs-embed.js", size: 112203.0 }
  , { url: base <> "mhs-embed.wasm", size: 1864641.0 }
  ]

engine :: Aff { script :: String, assembly :: String }
engine = do
  store <- toAffE (get "caches" page >>= call "open" [ thing "lainbit-haskell-1" ])
  missing <- parTraverse (\piece -> toAffE (call "match" [ thing piece.url ] store) <#> \kept -> if isNothing (toMaybe (the kept :: Nullable Thing)) then piece.size else 0.0) pieces
  download <- liftEffect do
    done <- Ref.new 0.0
    said <- Ref.new 0.0
    started <- now
    pure { done, said, started, total: sum missing }
  liftEffect do
    post { "type": "loading" }
    when (download.total > 0.0) (report download true)
  found <- parTraverse (stored store download <<< _.url) pieces
  when (download.total > 0.0) do
    liftEffect (post { "type": "progress", done: download.total, total: download.total, left: 0.0, stage: "prepare" })
  urls <- liftEffect $ for (Array.zip found [ "text/javascript", "application/wasm" ]) \(Tuple bytes kind) -> do
    blob <- make "Blob" [ thing [ bytes ], thing { "type": kind } ]
    get "URL" page >>= call "createObjectURL" [ blob ]
  case urls of
    [ code, assembly ] -> pure { script: code, assembly }
    _ -> throwError (error "haskell")

main :: Effect Unit
main = listen \message -> launchAff_ do
  ready <- attempt engine
  case ready of
    Left _ -> liftEffect (post { "type": "broken" })
    Right files -> liftEffect (start message files)

start :: Message -> { script :: String, assembly :: String } -> Effect Unit
start message files = do
  let built = script message.cells
  Ref.write built.lines chunkLines
  input <- make "TextEncoder" [] >>= call "encode" [ thing built.text ]
  size :: Int <- get "length" input
  at <- Ref.new 0
  let
    total = Array.length message.cells
    stdin = mkEffectFn1 \(_ :: Thing) -> do
      position <- Ref.modify (_ + 1) at
      if position > size then pure (toNullable Nothing)
      else Just <$> get (show (position - 1)) input <#> toNullable
    stdout = mkEffectFn1 \(code :: Nullable Int) -> for_ (toMaybe code) (hear total)
    setup = mkEffectFn1 \(_ :: Thing) -> do
      system <- get "Module" page >>= get "FS"
      _ <- call "init" [ thing stdin, thing stdout, thing stdout ] system :: Effect Thing
      pure unit
  set "Module"
    { arguments: [ "--stdin" ]
    , locateFile: mkEffectFn1 \file -> pure (if String.contains (Pattern ".wasm") file then files.assembly else base <> file) :: Effect String
    , preRun: [ setup ]
    , printErr: mkEffectFn1 \text -> emit blank { kind = "err", text = text <> "\n" }
    , onAbort: mkEffectFn1 \(_ :: Thing) -> post { "type": "broken" }
    }
    page
  loaded <- try (loadScript files.script)
  case loaded of
    Left _ -> post { "type": "broken" }
    Right _ -> pure unit
