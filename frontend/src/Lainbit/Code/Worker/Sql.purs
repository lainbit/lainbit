module Lainbit.Code.Worker.Sql (main) where

import Prelude

import Control.Promise (Promise, toAffE)
import Data.Array as Array
import Data.Either (Either(..))
import Data.Maybe (Maybe(..))
import Data.Nullable (null)
import Data.Traversable (traverse)
import Effect (Effect, whileE)
import Effect.Aff (attempt, launchAff_, message)
import Effect.Class (liftEffect)
import Effect.Exception (try)
import Effect.Ref (Ref)
import Effect.Ref as Ref
import Effect.Uncurried (mkEffectFn1)
import Effect.Unsafe (unsafePerformEffect)
import Lainbit.Browser (Thing, call, construct, get, page, run, thing)
import Lainbit.Code.Worker (emit, blank, cells, listen, loadScript, post, rowLimit)

base :: String
base = "https://cdn.jsdelivr.net/npm/sql.js@1.17.0/dist/"

engine :: Ref (Maybe Thing)
engine = unsafePerformEffect (Ref.new Nothing)

main :: Effect Unit
main = listen \message -> launchAff_ do
  ready <- liftEffect (Ref.read engine)
  loaded <- case ready of
    Just found -> pure (Just found)
    Nothing -> do
      liftEffect (post { "type": "loading" })
      result <- attempt do
        liftEffect (loadScript (base <> "sql-wasm.js"))
        toAffE (call "initSqlJs" [ thing { locateFile: mkEffectFn1 \file -> pure (base <> file) :: Effect String } ] page :: Effect (Promise Thing))
      case result of
        Right found -> Just found <$ liftEffect (Ref.write (Just found) engine)
        Left _ -> Nothing <$ liftEffect (post { "type": "broken" })
  case loaded of
    Nothing -> pure unit
    Just sql -> do
      liftEffect (post { "type": "running" })
      database <- liftEffect (get "Database" sql >>= \kind -> construct kind [])
      cells message.cells \source -> liftEffect (runCell database source)
      liftEffect do
        run "close" [] database
        post { "type": "done" }

runCell :: Thing -> String -> Effect Unit
runCell database source = do
  before <- changes database
  result <- try do
    statements <- call "iterateStatements" [ thing source ] database
    tables <- Ref.new 0
    going <- Ref.new true
    whileE (Ref.read going) do
      step <- call "next" [] statements
      done <- get "done" step
      if done then Ref.write false going
      else get "value" step >>= table tables
    Ref.read tables
  case result of
    Left error -> emit blank { kind = "error", text = message error }
    Right tables -> do
      after <- changes database
      when (tables == 0 && after > before) (emit blank { kind = "changed", count = after - before })

table :: Ref Int -> Thing -> Effect Unit
table tables statement = do
  columns :: Array String <- call "getColumnNames" [] statement
  if Array.null columns then run "step" [] statement
  else do
    rows <- Ref.new []
    total <- Ref.new 0
    whileE (call "step" [] statement) do
      count <- Ref.modify (_ + 1) total
      when (count <= rowLimit) do
        values :: Array Thing <- call "get" [] statement
        texts <- traverse cellText values
        Ref.modify_ (flip Array.snoc texts) rows
    Ref.modify_ (_ + 1) tables
    found <- Ref.read rows
    counted <- Ref.read total
    emit blank { kind = "table", columns = columns, rows = found, total = counted }

cellText :: Thing -> Effect String
cellText value = do
  tag :: String <- get "Object" page >>= get "prototype" >>= get "toString" >>= call "call" [ value ]
  case tag of
    "[object Null]" -> pure "NULL"
    "[object Uint8Array]" -> (\size -> "BLOB(" <> show (size :: Int) <> ")") <$> get "length" value
    _ -> get "String" page >>= call "call" [ thing null, value ]

changes :: Thing -> Effect Int
changes database = do
  results :: Array Thing <- call "exec" [ thing "select total_changes()" ] database
  case Array.head results of
    Just first -> do
      values :: Array (Array Int) <- get "values" first
      pure case Array.head values >>= Array.head of
        Just count -> count
        Nothing -> 0
    Nothing -> pure 0
