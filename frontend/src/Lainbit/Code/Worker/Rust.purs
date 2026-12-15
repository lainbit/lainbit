module Lainbit.Code.Worker.Rust (main) where

import Prelude

import Control.Parallel (parTraverse)
import Control.Promise (Promise, toAffE)
import Data.Array as Array
import Data.Array.NonEmpty as NonEmpty
import Data.Either (Either(..))
import Data.Foldable (for_)
import Data.Int as Int
import Data.Maybe (Maybe(..), fromMaybe, isNothing, maybe)
import Data.Foldable (sum)
import Data.Nullable (Nullable, toMaybe)
import Data.String (Pattern(..), joinWith, split, trim)
import Data.String as String
import Data.String.CodeUnits (charAt, singleton)
import Data.String.Regex (Regex, match, replace, replace', test)
import Data.String.Regex.Flags (global, multiline, noFlags)
import Data.String.Regex.Unsafe (unsafeRegex)
import Effect (Effect)
import Effect.Aff (Aff, attempt, launchAff_)
import Effect.Class (liftEffect)
import Effect.Exception (error, try)
import Control.Monad.Error.Class (throwError)
import Effect.Ref (Ref)
import Effect.Ref as Ref
import Effect.Uncurried (mkEffectFn1, mkEffectFn2)
import Effect.Unsafe (unsafePerformEffect)
import Lainbit.Browser (Thing, call, construct, get, make, page, run, the, thing)
import Lainbit.Code.Worker (begin, blank, emit, finish, importModule, listen, post)

base :: String
base = "https://raw.githubusercontent.com/LyonSyonII/rubri/00de75bcec3d8cf5156aef2382c738cbfe069986/example/public/wasm-rustc/"

shimUrl :: String
shimUrl = "https://cdn.jsdelivr.net/npm/@bjorn3/browser_wasi_shim@0.4.2/+esm"

type Piece = { name :: String, size :: Number }

libraries :: Array Piece
libraries =
  [ { name: "libaddr2line-b8754aeb03c02354", size: 222678.0 }
  , { name: "libadler-05c3545f6cd12159", size: 28501.0 }
  , { name: "liballoc-0dab879bc41cd6bd", size: 2413042.0 }
  , { name: "libcfg_if-c7fd2cef50341546", size: 5575.0 }
  , { name: "libcompiler_builtins-a99947d020d809d6", size: 462202.0 }
  , { name: "libcore-4b8e8a815d049db3", size: 16104772.0 }
  , { name: "libgimli-598847d27d7a3cbf", size: 2720511.0 }
  , { name: "libhashbrown-d2ff91fdf93cacb2", size: 648851.0 }
  , { name: "liblibc-dc63949c664c3fce", size: 1129348.0 }
  , { name: "libmemchr-2d3a423be1a6cb96", size: 445464.0 }
  , { name: "libminiz_oxide-b109506a0ccc4c6a", size: 223230.0 }
  , { name: "libobject-7b48def7544c748b", size: 3311493.0 }
  , { name: "libpanic_abort-c93441899b93b849", size: 5947.0 }
  , { name: "libpanic_unwind-11d9ba05b60bf694", size: 16866.0 }
  , { name: "librustc_demangle-59342a335246393d", size: 331397.0 }
  , { name: "librustc_std_workspace_alloc-552b185085090ff6", size: 3341.0 }
  , { name: "librustc_std_workspace_core-5d8a121daa7eeaa9", size: 4473.0 }
  , { name: "librustc_std_workspace_std-97f43841ce452f7d", size: 5723.0 }
  , { name: "libstd-bdedb7706a556da2", size: 5635299.0 }
  , { name: "libstd_detect-cca21eebc4281add", size: 168744.0 }
  , { name: "libunwind-747b693f90af9445", size: 17685.0 }
  ]

pieces :: Array { url :: String, size :: Number }
pieces =
  Array.cons { url: base <> "bin/miri.opt.1718474653.wasm.gz", size: 17386509.0 }
    (map (\piece -> { url: base <> "lib/rustlib/x86_64-unknown-linux-gnu/lib/" <> piece.name <> ".rlib.gz", size: piece.size }) libraries)

arguments :: Array String
arguments =
  [ "miri"
  , "--sysroot"
  , "/sysroot"
  , "main.rs"
  , "--edition=2021"
  , "--target"
  , "x86_64-unknown-linux-gnu"
  , "-Zmir-opt-level=3"
  , "-Zmiri-ignore-leaks"
  , "-Zmiri-permissive-provenance"
  , "-Zmiri-preemption-rate=0"
  , "-Zmiri-disable-alignment-check"
  , "-Zmiri-disable-data-race-detector"
  , "-Zmiri-disable-stacked-borrows"
  , "-Zmiri-disable-validation"
  , "-Zmir-emit-retag=false"
  , "-Zmiri-disable-isolation"
  , "-Zmiri-panic-on-unsupported"
  , "--color=never"
  , "-Awarnings"
  ]

type Engine = { shim :: Thing, miri :: Thing, libraries :: Array Thing }

engine :: Ref (Maybe Engine)
engine = unsafePerformEffect (Ref.new Nothing)

type Download = { done :: Ref Number, total :: Number, started :: Number, said :: Ref Number }

now :: Effect Number
now = get "Date" page >>= call "now" []

report :: Download -> Boolean -> Effect Unit
report download force = do
  moment <- now
  said <- Ref.read download.said
  when (force || moment - said > 150.0) do
    Ref.write moment download.said
    done <- Ref.read download.done
    let
      elapsed = (moment - download.started) / 1000.0
      left = if done > 0.0 && elapsed > 0.8 then (download.total - done) / (done / elapsed) else -1.0
    post { "type": "progress", done, total: download.total, left, stage: "download" }

counted :: Download -> Thing -> Effect Thing
counted download body = do
  counter <- make "TransformStream"
    [ thing
        { transform: mkEffectFn2 \chunk controller -> do
            size <- get "byteLength" chunk
            Ref.modify_ (_ + size) download.done
            report download false
            run "enqueue" [ chunk ] controller
        }
    ]
  call "pipeThrough" [ counter ] body

gzipped :: Thing -> Download -> String -> Aff Thing
gzipped store download url = do
  kept <- toAffE (call "match" [ thing url ] store)
  case toMaybe (the kept :: Nullable Thing) of
    Just response -> toAffE (call "arrayBuffer" [] response)
    Nothing -> do
      response <- toAffE (call "fetch" [ thing url ] page)
      ok <- liftEffect (get "ok" response)
      unless ok (throwError (error url))
      bytes <- toAffE do
        body <- get "body" response >>= counted download
        make "Response" [ body ] >>= call "arrayBuffer" []
      _ <- toAffE (make "Response" [ bytes ] >>= \copy -> call "put" [ thing url, copy ] store :: Effect (Promise Thing))
      pure bytes

unzipped :: Thing -> Download -> String -> Aff Thing
unzipped store download url = do
  bytes <- gzipped store download url
  plain <- toAffE do
    body <- make "Response" [ bytes ] >>= get "body"
    stream <- make "DecompressionStream" [ thing "gzip" ]
    piped <- call "pipeThrough" [ stream ] body
    make "Response" [ piped ] >>= call "arrayBuffer" []
  liftEffect (make "Uint8Array" [ plain ])

load :: Aff Engine
load = liftEffect (Ref.read engine) >>= case _ of
  Just ready -> pure ready
  Nothing -> do
    store <- toAffE (get "caches" page >>= call "open" [ thing "lainbit-rust-1" ])
    missing <- parTraverse (\piece -> toAffE (call "match" [ thing piece.url ] store) <#> \kept -> if isNothing (toMaybe (the kept :: Nullable Thing)) then piece.size else 0.0) pieces
    download <- liftEffect do
      done <- Ref.new 0.0
      said <- Ref.new 0.0
      started <- now
      pure { done, said, started, total: sum missing }
    liftEffect do
      post { "type": "loading" }
      when (download.total > 0.0) (report download true)
    shim <- importModule shimUrl
    found <- parTraverse (unzipped store download <<< _.url) pieces
    liftEffect (post { "type": "progress", done: download.total, total: download.total, left: 0.0, stage: "prepare" })
    case Array.uncons found of
      Nothing -> throwError (error "empty")
      Just { head, tail } -> do
        assembly <- liftEffect (get "WebAssembly" page)
        miri <- toAffE (call "compile" [ head ] assembly)
        let ready = { shim, miri, libraries: tail }
        liftEffect (Ref.write (Just ready) engine)
        pure ready

classOf :: Thing -> String -> Effect Thing
classOf shim name = get name shim

file :: Thing -> Thing -> Effect Thing
file shim bytes = classOf shim "File" >>= \kind -> construct kind [ bytes ]

directory :: Thing -> Array (Array Thing) -> Effect Thing
directory shim entries = classOf shim "Directory" >>= \kind -> construct kind [ thing entries ]

preopen :: Thing -> String -> Array (Array Thing) -> Effect Thing
preopen shim name entries = do
  contents <- make "Map" [ thing entries ]
  kind <- classOf shim "PreopenDirectory"
  construct kind [ thing name, contents ]

type Result = { out :: String, err :: String, code :: Int }

execute :: Engine -> String -> Aff Result
execute ready source = do
  outs <- liftEffect (Ref.new [])
  errs <- liftEffect (Ref.new [])
  decoder <- liftEffect (make "TextDecoder" [])
  encoder <- liftEffect (make "TextEncoder" [])
  let
    shim = ready.shim
    sink into = do
      kind <- classOf shim "ConsoleStdout"
      construct kind [ thing (mkEffectFn1 \bytes -> call "decode" [ bytes ] decoder >>= \text -> Ref.modify_ (flip Array.snoc text) into) ]
  wasi <- liftEffect do
    libs <- Array.zipWithA (\piece bytes -> file shim bytes <#> \made -> [ thing (piece.name <> ".rlib"), made ]) libraries ready.libraries
    libFolder <- directory shim libs
    target <- directory shim [ [ thing "lib", libFolder ] ]
    rustlib <- directory shim [ [ thing "x86_64-unknown-linux-gnu", target ] ]
    lib <- directory shim [ [ thing "rustlib", rustlib ] ]
    sysroot <- preopen shim "/sysroot" [ [ thing "lib", lib ] ]
    code <- call "encode" [ thing source ] encoder >>= file shim
    root <- preopen shim "/" [ [ thing "main.rs", code ] ]
    temporary <- preopen shim "/tmp" []
    empty <- make "Uint8Array" [ thing 0 ] >>= file shim
    input <- classOf shim "OpenFile" >>= \kind -> construct kind [ empty ]
    out <- sink outs
    err <- sink errs
    kind <- classOf shim "WASI"
    construct kind [ thing arguments, thing ([] :: Array String), thing [ input, out, err, temporary, sysroot, root ] ]
  running <- liftEffect (Ref.new (Nothing :: Maybe Thing))
  threads <- liftEffect (Ref.new 1)
  imports <- liftEffect do
    memory <- get "WebAssembly" page >>= get "Memory" >>= \kind -> construct kind [ thing { initial: 256, maximum: 4096, shared: false } ]
    wasiImport <- get "wasiImport" wasi
    pure
      { env: { memory }
      , wasi:
          { "thread-spawn": mkEffectFn1 \start -> do
              id <- Ref.modify (_ + 1) threads
              current <- Ref.read running
              for_ current \made -> do
                exports <- get "exports" made
                void (call "wasi_thread_start" [ thing (id - 1), start ] exports :: Effect Thing)
              pure (id - 1)
          }
      , wasi_snapshot_preview1: (wasiImport :: Thing)
      }
  made <- toAffE (get "WebAssembly" page >>= call "instantiate" [ ready.miri, thing imports ])
  liftEffect do
    Ref.write (Just made) running
    outcome <- try (call "start" [ made ] wasi)
    code <- case outcome of
      Right exit -> pure exit
      Left problem -> fromMaybe 1 <<< toMaybe <$> (get "code" (thing problem) :: Effect (Nullable Int))
    out <- joinWith "" <$> Ref.read outs
    err <- joinWith "" <$> Ref.read errs
    pure { out, err, code }

cellMark :: String
cellMark = "\x1e"

valueMark :: String
valueMark = "\x1f"

regex :: String -> Regex
regex text = unsafeRegex text noFlags

type Scan = { block :: Boolean, string :: Boolean }

type Line = { number :: Int, raw :: String, code :: String }

strip :: Scan -> String -> { code :: String, scan :: Scan }
strip start text = go 0 "" start
  where
  at index = charAt index text
  go index kept scan = case at index of
    Nothing -> { code: kept, scan }
    Just char
      | scan.block -> if char == '*' && at (index + 1) == Just '/' then go (index + 2) kept scan { block = false } else go (index + 1) kept scan
      | scan.string ->
          if char == '\\' then go (index + 2) kept scan
          else if char == '"' then go (index + 1) (kept <> "\"") scan { string = false }
          else go (index + 1) kept scan
      | char == '/' && at (index + 1) == Just '/' -> { code: kept, scan }
      | char == '/' && at (index + 1) == Just '*' -> go (index + 2) kept scan { block = true }
      | char == '"' -> go (index + 1) (kept <> "\"") scan { string = true }
      | char == '\'' && at (index + 1) == Just '\\' -> go (closing (index + 3)) (kept <> "' '") scan
      | char == '\'' && at (index + 2) == Just '\'' -> go (index + 3) (kept <> "' '") scan
      | otherwise -> go (index + 1) (kept <> singleton char) scan
  closing index = case at index of
    Nothing -> index
    Just '\'' -> index + 1
    _ -> closing (index + 1)

balance :: String -> Int
balance code = Array.foldl step 0 (split (Pattern "") code)
  where
  step total char
    | Array.elem char [ "{", "(", "[" ] = total + 1
    | Array.elem char [ "}", ")", "]" ] = total - 1
    | otherwise = total

data Kind = Item | Statement

derive instance Eq Kind

type Chunk = { lines :: Array Line, kind :: Kind }

codeOf :: Chunk -> String
codeOf chunk = trim (joinWith "\n" (map _.code chunk.lines))

isComplete :: Chunk -> Boolean
isComplete chunk = test (regex "[;}]$") (codeOf chunk)

isAttribute :: Chunk -> Boolean
isAttribute chunk = test (regex "^#!?\\[[^\\n]*\\]$") (codeOf chunk)

isLoose :: Chunk -> Boolean
isLoose chunk = codeOf chunk == ""

itemPattern :: Regex
itemPattern = regex "^(#!?\\[[^\\n]*\\]\\s*)*(pub(\\([^)]*\\))?\\s+)?((unsafe|async|extern(\\s+\"[^\"]*\")?|default)\\s+)*(fn|struct|enum|impl|trait|use|mod|const|static|type|union|macro_rules!|extern\\s+crate)\\b"

continuation :: Regex
continuation = regex "^(\\.|\\?|else\\b|\\)|\\]|\\}|&&|\\|\\||[-+*/%=<>]|as\\b)"

chunks :: String -> Array Chunk
chunks source = map settle (Array.filter (not <<< isLoose) found.chunks)
  where
  rows = Array.mapWithIndex (\index raw -> { number: index + 1, raw }) (split (Pattern "\n") source)
  found = Array.foldl step { chunks: [], scan: { block: false, string: false }, depth: 0 } rows
  step state row =
    let
      opens = state.depth > 0 || state.scan.string || state.scan.block
      stripped = strip state.scan row.raw
      line = { number: row.number, raw: row.raw, code: stripped.code }
      text = trim stripped.code
      joins last = opens || isLoose last || isAttribute last || not (isComplete last) || (text /= "" && test continuation text)
      next = case Array.unsnoc state.chunks of
        Just { init, last } | joins last || text == "" -> Array.snoc init last { lines = Array.snoc last.lines line }
        _ -> Array.snoc state.chunks { lines: [ line ], kind: Statement }
    in
      { chunks: next, scan: stripped.scan, depth: max 0 (state.depth + balance stripped.code) }
  settle chunk =
    let
      kept = Array.reverse (Array.dropWhile (\line -> trim line.raw == "") (Array.reverse chunk.lines))
      trimmed = chunk { lines = kept }
    in
      trimmed { kind = if test itemPattern (codeOf trimmed) then Item else Statement }

type Out = { text :: String, cell :: Int, line :: Int }

mainPattern :: Regex
mainPattern = regex "\\bfn\\s+main\\s*\\("

program :: Array String -> Array Out
program sources = items <> [ plain "fn main() {" ] <> body <> [ plain "}" ]
  where
  parsed = map chunks sources
  plain text = { text, cell: -1, line: 0 }
  mapped cell line = { text: line.raw, cell, line: line.number }
  renamed cell line = (mapped cell line) { text = replace mainPattern "fn lainbit_main(" line.raw }
  ownMain cellChunks = Array.any (\chunk -> chunk.kind == Item && test mainPattern (codeOf chunk)) cellChunks
  items = join (Array.mapWithIndex (\cell cellChunks -> join (map (\chunk -> if chunk.kind == Item then map (renamed cell) chunk.lines else []) cellChunks)) parsed)
  body = join (Array.mapWithIndex section parsed)
  section cell cellChunks =
    let
      statements = Array.filter (\chunk -> chunk.kind == Statement) cellChunks
      lastIndex = Array.length statements - 1
      shown index chunk =
        if index == lastIndex && not (isComplete chunk) && not (test (regex "^let\\b") (codeOf chunk)) then wrapped cell chunk
        else map (mapped cell) chunk.lines
    in
      [ plain "print!(\"\\u{1e}\"); eprint!(\"\\u{1e}\");" ]
        <> join (Array.mapWithIndex shown statements)
        <> (if ownMain cellChunks then [ plain "lainbit_main();" ] else [])
  wrapped cell chunk = case Array.unsnoc (map (mapped cell) chunk.lines) of
    Nothing -> []
    Just { init, last } ->
      let
        closed = Array.snoc init last { text = last.text <> "); if lainbit_value != \"()\" { println!(\"\\u{1f}{}\", lainbit_value); } }" }
      in
        case Array.uncons closed of
          Just { head, tail } -> Array.cons head { text = "{ let lainbit_value = format!(\"{:?}\", " <> head.text } tail
          Nothing -> closed

locate :: Array Out -> Int -> Maybe Out
locate lines number = Array.index lines (number - 1) >>= \found -> if found.cell < 0 then Nothing else Just found

group :: Array (Maybe String) -> Int -> Maybe String
group groups index = join (Array.index groups index)

numberAt :: Array (Maybe String) -> Int -> Maybe Int
numberAt groups index = group groups index >>= Int.fromString

diagnostics :: String -> Array String
diagnostics stderr = Array.filter keep (map trim (split (Pattern "\n\n") stderr))
  where
  keep block = test (regex "^error") block && not (test (regex "^error: (could not compile|aborting)") block)

rewrite :: Array Out -> String -> String
rewrite lines text = replace' gutter renumber (replace' place moved text)
  where
  place = unsafeRegex "--> main\\.rs:(\\d+):(\\d+)" global
  gutter = unsafeRegex "^( *)(\\d+)( \\|)" (global <> multiline)
  moved whole groups = case numberAt groups 0 >>= locate lines, group groups 1 of
    Just found, Just column -> "--> " <> show found.line <> ":" <> column
    _, _ -> whole
  renumber whole groups = case numberAt groups 1 >>= locate lines of
    Just found ->
      let
        width = String.length (fromMaybe "" (group groups 1))
        label = show found.line
        padding = joinWith "" (Array.replicate (width - String.length label) " ")
      in
        fromMaybe "" (group groups 0) <> padding <> label <> fromMaybe "" (group groups 2)
    Nothing -> whole

firstPlace :: Array Out -> String -> Maybe Out
firstPlace lines block = do
  groups <- match (regex "--> main\\.rs:(\\d+):(\\d+)") block
  numberAt (NonEmpty.toArray groups) 1 >>= locate lines

compileFailed :: Array Out -> Int -> String -> Effect Unit
compileFailed lines total stderr = do
  let
    placed = map (\block -> { block, place: firstPlace lines block }) (diagnostics stderr)
    target = fromMaybe (total - 1) (Array.findMap (map _.cell <<< _.place) placed)
    mine = Array.filter (maybe true (\place -> place.cell == target) <<< _.place) placed
    shown = if Array.null mine then [ { block: trim stderr, place: Nothing } ] else mine
  for_ (Array.range 0 (target - 1)) \cell -> when (cell < target) do
    begin cell
    emit blank { kind = "blocked" }
    void finish
  begin target
  for_ shown \found -> emit blank { kind = "error", text = rewrite lines found.block, line = maybe 0 _.line found.place }
  void finish
  post { "type": "done" }

panicPattern :: Regex
panicPattern = regex "thread '[^']*' panicked at main\\.rs:(\\d+):(\\d+):\\n([\\s\\S]*?)(\\nnote: |\\nerror: |$)"

ran :: Array Out -> Result -> Effect Unit
ran lines result = do
  let
    outs = Array.drop 1 (split (Pattern cellMark) result.out)
    errs = Array.drop 1 (split (Pattern cellMark) result.err)
    started = max (Array.length outs) (Array.length errs)
  for_ (Array.range 0 (started - 1)) \cell -> when (cell < started) do
    begin cell
    let
      out = fromMaybe "" (Array.index outs cell)
      err = fromMaybe "" (Array.index errs cell)
      outLines = split (Pattern "\n") out
      lastIndex = Array.length outLines - 1
    for_ (Array.mapWithIndex (\index text -> { index, text }) outLines) \row ->
      case String.stripPrefix (Pattern valueMark) row.text of
        Just value -> emit blank { kind = "value", text = value }
        Nothing -> unless (row.index == lastIndex && row.text == "") do
          emit blank { text = row.text <> if row.index == lastIndex then "" else "\n" }
    case match panicPattern err of
      Just found -> do
        let
          groups = NonEmpty.toArray found
          before = trim (maybe "" (\index -> String.take index err) (String.indexOf (Pattern "thread '") err))
          place = numberAt groups 1 >>= locate lines
        unless (before == "") (emit blank { kind = "err", text = before <> "\n" })
        emit blank
          { kind = "error"
          , text = trim (fromMaybe "" (group groups 3))
          , line = maybe 0 (\at -> if at.cell == cell then at.line else 0) place
          }
      Nothing -> do
        unless (trim err == "") (emit blank { kind = "err", text = err })
        when (cell == started - 1 && result.code /= 0) do
          emit blank { kind = "error", text = "exit " <> show result.code }
    void finish
  post { "type": "done" }

main :: Effect Unit
main = listen \message -> launchAff_ do
  let
    total = Array.length message.cells
    lines = program message.cells
    source = joinWith "\n" (map _.text lines)
  loaded <- attempt load
  case loaded of
    Left _ -> liftEffect (post { "type": "broken" })
    Right ready -> do
      liftEffect do
        post { "type": "running" }
        begin 0
      result <- execute ready source
      liftEffect
        if result.code /= 0 && Array.length (split (Pattern cellMark) result.err) < 2 then compileFailed lines total result.err
        else ran lines result
