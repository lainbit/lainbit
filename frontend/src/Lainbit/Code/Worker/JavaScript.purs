module Lainbit.Code.Worker.JavaScript (main) where

import Prelude

import Data.Array as Array
import Data.Array.NonEmpty as NonEmpty
import Data.Either (Either(..))
import Data.Foldable (for_)
import Data.Int as Int
import Data.Maybe (Maybe(..), fromMaybe)
import Data.Nullable (null)
import Data.String (Pattern(..), contains, indexOf, joinWith, stripPrefix)
import Data.String as String
import Data.String.Regex (match, replace, test)
import Data.String.Regex.Flags (noFlags)
import Data.String.Regex.Unsafe (unsafeRegex)
import Data.Traversable (traverse)
import Effect (Effect)
import Effect.Aff (Aff, Milliseconds(..), attempt, delay, launchAff_)
import Effect.Class (liftEffect)
import Effect.Exception (try)
import Effect.Ref (Ref)
import Effect.Ref as Ref
import Effect.Uncurried (EffectFn2, mkEffectFn1, mkEffectFn3, runEffectFn2)
import Effect.Unsafe (unsafePerformEffect)
import Lainbit.Browser (Thing, call, find, get, hear, make, page, run, set, the, thing)
import Lainbit.Code.Worker (importModule, blank, cells, emit, flush, listen, loadScript, post, rowLimit)
import Unsafe.Reference (unsafeRefEq)

sucrase :: String
sucrase = "https://esm.sh/sucrase@3.35.1?bundle"

address :: Ref String
address = unsafePerformEffect (Ref.new "")

tagOf :: Thing -> Effect String
tagOf value = get "Object" page >>= get "prototype" >>= get "toString" >>= call "call" [ value ]

asText :: Thing -> Effect String
asText value = get "String" page >>= call "call" [ thing null, value ]

isFunction :: String -> Boolean
isFunction = contains (Pattern "Function]")

isPlain :: String -> Boolean
isPlain tag = Array.elem tag [ "[object Null]", "[object Undefined]", "[object Number]", "[object Boolean]", "[object Symbol]", "[object String]", "[object BigInt]" ]

isObject :: String -> Boolean
isObject tag = not (isPlain tag || isFunction tag)

fresh :: Effect Thing
fresh = make "Set" []

shown :: Thing -> Int -> Thing -> Effect String
shown value depth seen = do
  tag <- tagOf value
  case tag of
    "[object String]" -> if depth > 0 then get "JSON" page >>= call "stringify" [ value ] else asText value
    "[object BigInt]" -> (_ <> "n") <$> asText value
    _
      | isFunction tag -> do
          name <- fromMaybe "" <$> find "name" value
          pure ("[Function " <> (if name == "" then "anonymous" else name) <> "]")
      | isPlain tag -> asText value
      | otherwise -> do
          known <- call "has" [ value ] seen
          if known then pure "[Circular]"
          else if depth > 4 then pure (if tag == "[object Array]" then "[Array]" else "[Object]")
          else do
            run "add" [ value ] seen
            text <- describe tag
            run "delete" [ value ] seen
            pure text
  where
  inner part = shown part (depth + 1) seen
  wrap open parts close = if Array.null parts then open <> close else open <> " " <> joinWith ", " parts <> " " <> close
  listed :: forall a. Effect a
  listed = get "Array" page >>= call "from" [ value ]
  describe = case _ of
    "[object Array]" -> do
      items <- listed
      parts <- traverse inner items
      pure (wrap "[" parts "]")
    "[object Map]" -> do
      pairs :: Array (Array Thing) <- listed
      size :: Int <- get "size" value
      parts <- traverse (\pair -> (\key part -> key <> " => " <> part) <$> inner (at 0 pair) <*> inner (at 1 pair)) pairs
      pure (wrap ("Map(" <> show size <> ") {") parts "}")
    "[object Set]" -> do
      items <- listed
      size :: Int <- get "size" value
      parts <- traverse inner items
      pure (wrap ("Set(" <> show size <> ") {") parts "}")
    "[object Error]" -> do
      name <- asText =<< get "name" value
      message <- asText =<< get "message" value
      pure (name <> ": " <> message)
    "[object Date]" -> either (const "Invalid Date") identity <$> try (call "toISOString" [] value)
    "[object RegExp]" -> asText value
    _ -> do
      maker <- find "constructor" value
      plain <- get "Object" page
      kind <- case maker of
        Just found | not (unsafeRefEq found plain) -> (\name -> if name == "" then "" else name <> " ") <$> (fromMaybe "" <$> find "name" found)
        _ -> pure ""
      entries :: Array (Array Thing) <- get "Object" page >>= call "entries" [ value ]
      parts <- traverse (\entry -> (\part -> quoted (the (at 0 entry)) <> ": " <> part) <$> inner (at 1 entry)) entries
      pure (kind <> wrap "{" parts "}")
  quoted name = if test identifier name then name else unsafePerformEffect (get "JSON" page >>= call "stringify" [ thing name ])
  identifier = unsafeRegex "^[A-Za-z_$][\\w$]*$" noFlags
  either onLeft onRight = case _ of
    Left problem -> onLeft problem
    Right found -> onRight found

at :: Int -> Array Thing -> Thing
at index items = fromMaybe (thing null) (Array.index items index)

printLine :: String -> Array Thing -> Effect Unit
printLine kind parts = do
  texts <- traverse (\part -> fresh >>= shown part 0) parts
  emit blank { kind = kind, text = joinWith " " texts <> "\n" }

cellText :: Thing -> Effect String
cellText value = do
  tag <- tagOf value
  case tag of
    "[object Undefined]" -> pure ""
    "[object String]" -> asText value
    _ -> fresh >>= shown value 1

table :: Thing -> Effect Unit
table data_ = do
  tag <- tagOf data_
  if not (isObject tag) then printLine "out" [ data_ ]
  else do
    entries :: Array (Array Thing) <- get "Object" page >>= call "entries" [ data_ ]
    kinds <- traverse (tagOf <<< at 1) entries
    let objects = Array.zipWith (\entry kind -> { entry, isRow: isObject kind }) entries kinds
    columns <- Array.foldM
      ( \kept row ->
          if row.isRow then do
            names :: Array String <- get "Object" page >>= call "keys" [ at 1 row.entry ]
            pure (kept <> Array.filter (\name -> not (Array.elem name kept)) (Array.nub names))
          else pure kept
      )
      []
      objects
    let
      plain = Array.any (not <<< _.isRow) objects
      heads = [ "(index)" ] <> columns <> (if plain then [ "Values" ] else [])
    rows <- traverse
      ( \row -> do
          index <- asText (at 0 row.entry)
          values <- traverse (\name -> if row.isRow then get name (at 1 row.entry) >>= cellText else pure "") columns
          extra <- if plain then (if row.isRow then pure [ "" ] else Array.singleton <$> cellText (at 1 row.entry)) else pure []
          pure ([ index ] <> values <> extra)
      )
      (Array.take rowLimit objects)
    emit blank { kind = "table", columns = heads, rows = rows, total = Array.length entries }

lineOf :: Thing -> Effect Int
lineOf error = do
  current <- Ref.read address
  lineNumber <- find "lineNumber" error
  fileName <- find "fileName" error
  case lineNumber, fileName of
    Just line, Just file | file == current -> pure line
    _, _ -> do
      stack <- fromMaybe "" <$> find "stack" error
      pure case indexOf (Pattern (current <> ":")) stack of
        Just start | current /= "" ->
          case match (unsafeRegex "^:(\\d+)" noFlags) (String.drop (start + String.length current) stack) of
            Just groups | Just (Just digits) <- NonEmpty.index groups 1 -> fromMaybe 0 (Int.fromString digits)
            _ -> 0
        _ -> 0

report :: Thing -> Effect Unit
report error = do
  tag <- tagOf error
  name <- if isObject tag then find "name" error else pure Nothing
  text <- case name of
    Just found | found /= "" -> do
      message <- asText =<< get "message" error
      pure (found <> ": " <> fromMaybe message (stripPrefix (Pattern "Failed to execute 'importScripts' on 'WorkerGlobalScope': ") message))
    _ -> ("Uncaught " <> _) <$> (fresh >>= shown error 1)
  line <- lineOf error
  emit blank { kind = "error", text = text, line = line }

failed :: Thing -> Effect Unit
failed error = do
  place <- find "loc" error
  case place of
    Just found -> do
      line <- get "line" found
      message <- asText =<< get "message" error
      emit blank { kind = "error", text = "SyntaxError: " <> replace (unsafeRegex " \\(\\d+:\\d+\\)$" noFlags) "" message, line = line }
    Nothing -> report error

variadic :: (Array Thing -> Effect Unit) -> Thing
variadic handle = unsafePerformEffect do
  make "Proxy"
    [ thing (mkEffectFn1 \(_ :: Thing) -> pure unit)
    , thing { apply: mkEffectFn3 \(_ :: Thing) (_ :: Thing) parts -> handle parts }
    ]

strip :: Aff (Maybe (String -> Effect String))
strip = do
  liftEffect (post { "type": "loading" })
  result <- attempt do
    loaded <- importModule sucrase
    transform :: EffectFn2 String Thing Thing <- liftEffect (get "transform" loaded)
    pure \source -> runEffectFn2 transform source (thing { transforms: [ "typescript" ], disableESTransforms: true }) >>= get "code"
  case result of
    Right translate -> pure (Just translate)
    Left _ -> Nothing <$ liftEffect (post { "type": "broken" })

runCell :: (String -> Effect String) -> String -> Aff Unit
runCell translate source = do
  outcome <- liftEffect $ try do
    code <- translate source
    blob <- make "Blob" [ thing [ code ], thing { "type": "text/javascript" } ]
    url <- get "URL" page >>= call "createObjectURL" [ blob ]
    Ref.write url address
    loadScript url
  liftEffect case outcome of
    Left error -> failed (thing error)
    Right _ -> pure unit
  delay (Milliseconds 0.0)
  liftEffect do
    url <- Ref.read address
    unless (url == "") (get "URL" page >>= run "revokeObjectURL" [ thing url ])

main :: Effect Unit
main = do
  console <- get "console" page
  for_ [ "log", "info", "debug" ] \name -> set name (variadic (printLine "out")) console
  set "warn" (variadic (printLine "warn")) console
  set "error" (variadic (printLine "err")) console
  set "table" (variadic \parts -> table (at 0 parts)) console
  _ <- hear "error" false page \event -> do
    run "preventDefault" [] event
    error <- find "error" event
    message <- fromMaybe "" <$> find "message" event
    report (fromMaybe (thing { name: "Error", message }) error)
    flush
  _ <- hear "unhandledrejection" false page \event -> do
    run "preventDefault" [] event
    get "reason" event >>= report
    flush
  listen \message -> launchAff_ do
    translate <-
      if message.typescript then strip
      else pure (Just pure)
    for_ translate \chosen -> do
      liftEffect (post { "type": "running" })
      cells message.cells (runCell chosen)
      liftEffect (post { "type": "done" })
