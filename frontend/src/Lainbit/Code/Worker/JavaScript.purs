module Lainbit.Code.Worker.JavaScript (main) where

import Prelude

import Control.Monad.Except (runExcept)
import Control.Promise (Promise, toAffE)
import Data.Array as Array
import Data.Array.NonEmpty as NonEmpty
import Data.Either (Either(..), hush)
import Data.Foldable (for_)
import Data.Int as Int
import Data.Maybe (Maybe(..), fromMaybe)
import Data.Nullable (Nullable, toMaybe)
import Data.String (Pattern(..), contains, indexOf, joinWith, stripPrefix)
import Data.String as String
import Data.String.Regex (match, replace, test)
import Data.String.Regex.Flags (noFlags)
import Data.String.Regex.Unsafe (unsafeRegex)
import Effect (Effect)
import Effect.Aff (Aff, Milliseconds(..), attempt, delay, launchAff_)
import Effect.Class (liftEffect)
import Effect.Exception (try)
import Effect.Ref (Ref)
import Effect.Ref as Ref
import Effect.Unsafe (unsafePerformEffect)
import Foreign (Foreign, readInt, readString, tagOf, unsafeToForeign)
import Lainbit.Code.Worker (blank, cells, emit, flush, listen, loadScript, post, revokeUrl, rowLimit, textUrl)
import Unsafe.Reference (unsafeRefEq)

foreign import asText :: Foreign -> String

foreign import jsonText :: Foreign -> String

foreign import functionName :: Foreign -> String

foreign import listed :: Foreign -> Array Foreign

foreign import pairs :: Foreign -> Array { key :: Foreign, value :: Foreign }

foreign import sizeOf :: Foreign -> Int

foreign import isoDate :: Foreign -> Nullable String

foreign import constructorName :: Foreign -> Nullable String

foreign import entries :: Foreign -> Array { key :: String, value :: Foreign }

foreign import keys :: Foreign -> Array String

foreign import memberImpl :: String -> Foreign -> Nullable Foreign

foreign import hookConsole :: (String -> Array Foreign -> Effect Unit) -> (Foreign -> Effect Unit) -> Effect Unit

foreign import onFailures :: (Foreign -> Effect Unit) -> Effect Unit

foreign import sucraseImpl :: String -> Effect (Promise (String -> Effect String))

sucrase :: String
sucrase = "https://esm.sh/sucrase@3.35.1?bundle"

address :: Ref String
address = unsafePerformEffect (Ref.new "")

member :: String -> Foreign -> Maybe Foreign
member name = toMaybe <<< memberImpl name

textOf :: String -> Foreign -> Maybe String
textOf name value = member name value >>= hush <<< runExcept <<< readString

numberOf :: String -> Foreign -> Maybe Int
numberOf name value = member name value >>= hush <<< runExcept <<< readInt

isFunction :: String -> Boolean
isFunction = contains (Pattern "Function")

isPlain :: String -> Boolean
isPlain tag = Array.elem tag [ "Null", "Undefined", "Number", "Boolean", "Symbol", "String", "BigInt" ]

isObject :: String -> Boolean
isObject tag = not (isPlain tag || isFunction tag)

shown :: Foreign -> Int -> Array Foreign -> String
shown value depth seen = case tag of
  "String" -> if depth > 0 then jsonText value else asText value
  "BigInt" -> asText value <> "n"
  _
    | isFunction tag -> "[Function " <> (if functionName value == "" then "anonymous" else functionName value) <> "]"
    | isPlain tag -> asText value
    | Array.any (unsafeRefEq value) seen -> "[Circular]"
    | depth > 4 -> if tag == "Array" then "[Array]" else "[Object]"
    | otherwise -> describe
  where
  tag = tagOf value
  inner part = shown part (depth + 1) (Array.snoc seen value)
  wrap open parts close = if Array.null parts then open <> close else open <> " " <> joinWith ", " parts <> " " <> close
  describe = case tag of
    "Array" -> wrap "[" (map inner (listed value)) "]"
    "Map" -> wrap ("Map(" <> show (sizeOf value) <> ") {") (map (\pair -> inner pair.key <> " => " <> inner pair.value) (pairs value)) "}"
    "Set" -> wrap ("Set(" <> show (sizeOf value) <> ") {") (map inner (listed value)) "}"
    "Error" -> fromMaybe "" (textOf "name" value) <> ": " <> fromMaybe "" (textOf "message" value)
    "Date" -> fromMaybe "Invalid Date" (toMaybe (isoDate value))
    "RegExp" -> asText value
    _ ->
      let
        kind = case toMaybe (constructorName value) of
          Just name | name /= "" -> name <> " "
          _ -> ""
      in
        kind <> wrap "{" (map (\entry -> quoted entry.key <> ": " <> inner entry.value) (entries value)) "}"
  quoted name = if test identifier name then name else jsonText (unsafeToForeign name)
  identifier = unsafeRegex "^[A-Za-z_$][\\w$]*$" noFlags

printLine :: String -> Array Foreign -> Effect Unit
printLine kind parts = emit blank { kind = kind, text = joinWith " " (map (\part -> shown part 0 []) parts) <> "\n" }

cellText :: Foreign -> String
cellText value = case tagOf value of
  "Undefined" -> ""
  "String" -> asText value
  _ -> shown value 1 []

table :: Foreign -> Effect Unit
table data_
  | not (isObject (tagOf data_)) = printLine "out" [ data_ ]
  | otherwise = emit blank { kind = "table", columns = heads, rows = map rowOf (Array.take rowLimit objects), total = Array.length objects }
      where
      objects = map (\entry -> { entry, isRow: isObject (tagOf entry.value) }) (entries data_)
      columns = Array.foldl (\kept row -> if row.isRow then kept <> Array.filter (\name -> not (Array.elem name kept)) (Array.nub (keys row.entry.value)) else kept) [] objects
      plain = Array.any (not <<< _.isRow) objects
      heads = [ "(index)" ] <> columns <> (if plain then [ "Values" ] else [])
      rowOf row =
        [ row.entry.key ]
          <> map (\name -> if row.isRow then maybe "" cellText (member name row.entry.value) else "") columns
          <> (if plain then [ if row.isRow then "" else cellText row.entry.value ] else [])
      maybe fallback f = case _ of
        Just found -> f found
        Nothing -> fallback

lineOf :: Foreign -> Effect Int
lineOf error = do
  current <- Ref.read address
  case numberOf "lineNumber" error, textOf "fileName" error of
    Just line, Just file | file == current -> pure line
    _, _ -> do
      let stack = fromMaybe "" (textOf "stack" error)
      pure case indexOf (Pattern (current <> ":")) stack of
        Just start | current /= "" ->
          case match (unsafeRegex "^:(\\d+)" noFlags) (String.drop (start + String.length current) stack) of
            Just groups | Just (Just digits) <- NonEmpty.index groups 1 -> fromMaybe 0 (Int.fromString digits)
            _ -> 0
        _ -> 0

report :: Foreign -> Effect Unit
report error = do
  let
    name = if isObject (tagOf error) then member "name" error <#> asText else Nothing
    message = maybe "" asText (member "message" error)
    text = case name of
      Just found | found /= "" -> found <> ": " <> fromMaybe message (stripPrefix (Pattern "Failed to execute 'importScripts' on 'WorkerGlobalScope': ") message)
      _ -> "Uncaught " <> shown error 1 []
    maybe fallback f = case _ of
      Just found -> f found
      Nothing -> fallback
  line <- lineOf error
  emit blank { kind = "error", text = text, line = line }

failed :: Foreign -> Effect Unit
failed error = case member "loc" error >>= numberOf "line" of
  Just line -> do
    let message = fromMaybe "" (member "message" error <#> asText)
    emit blank { kind = "error", text = "SyntaxError: " <> replace (unsafeRegex " \\(\\d+:\\d+\\)$" noFlags) "" message, line = line }
  Nothing -> report error

strip :: Aff (Maybe (String -> Effect String))
strip = do
  liftEffect (post { "type": "loading" })
  result <- attempt (toAffE (sucraseImpl sucrase))
  case result of
    Right translate -> pure (Just translate)
    Left _ -> Nothing <$ liftEffect (post { "type": "broken" })

runCell :: (String -> Effect String) -> String -> Aff Unit
runCell translate source = do
  outcome <- liftEffect $ try do
    code <- translate source
    url <- textUrl "text/javascript" code
    Ref.write url address
    loadScript url
  liftEffect case outcome of
    Left error -> failed (unsafeToForeign error)
    Right _ -> pure unit
  delay (Milliseconds 0.0)
  liftEffect do
    url <- Ref.read address
    unless (url == "") (revokeUrl url)

main :: Effect Unit
main = do
  hookConsole printLine table
  onFailures \error -> report error *> flush
  listen \message -> launchAff_ do
    translate <-
      if message.typescript then strip
      else pure (Just pure)
    for_ translate \chosen -> do
      liftEffect (post { "type": "running" })
      cells message.cells (runCell chosen)
      liftEffect (post { "type": "done" })
