module Lainbit.Code.Worker.Sql (main) where

import Prelude

import Control.Promise (Promise, toAffE)
import Data.Array as Array
import Data.Either (Either(..))
import Data.Maybe (Maybe(..))
import Effect (Effect, whileE)
import Effect.Aff (attempt, launchAff_, message)
import Effect.Class (liftEffect)
import Effect.Exception (try)
import Effect.Ref (Ref)
import Effect.Ref as Ref
import Effect.Unsafe (unsafePerformEffect)
import Lainbit.Code.Worker (blank, cells, emit, listen, post, rowLimit)

base :: String
base = "https://cdn.jsdelivr.net/npm/sql.js@1.17.0/dist/"

foreign import data Engine :: Type

foreign import data Database :: Type

foreign import data Statement :: Type

foreign import initImpl :: String -> Effect (Promise Engine)

foreign import open :: Engine -> Effect Database

foreign import close :: Database -> Effect Unit

foreign import changes :: Database -> Effect Int

foreign import eachStatement :: Database -> String -> (Statement -> Effect Unit) -> Effect Unit

foreign import columns :: Statement -> Effect (Array String)

foreign import step :: Statement -> Effect Boolean

foreign import rowTexts :: Statement -> Effect (Array String)

engine :: Ref (Maybe Engine)
engine = unsafePerformEffect (Ref.new Nothing)

main :: Effect Unit
main = listen \message -> launchAff_ do
  ready <- liftEffect (Ref.read engine)
  loaded <- case ready of
    Just found -> pure (Just found)
    Nothing -> do
      liftEffect (post { "type": "loading" })
      result <- attempt (toAffE (initImpl base))
      case result of
        Right found -> Just found <$ liftEffect (Ref.write (Just found) engine)
        Left _ -> Nothing <$ liftEffect (post { "type": "broken" })
  case loaded of
    Nothing -> pure unit
    Just sql -> do
      liftEffect (post { "type": "running" })
      database <- liftEffect (open sql)
      cells message.cells \source -> liftEffect (runCell database source)
      liftEffect do
        close database
        post { "type": "done" }

runCell :: Database -> String -> Effect Unit
runCell database source = do
  before <- changes database
  result <- try do
    tables <- Ref.new 0
    eachStatement database source (table tables)
    Ref.read tables
  case result of
    Left error -> emit blank { kind = "error", text = message error }
    Right tables -> do
      after <- changes database
      when (tables == 0 && after > before) (emit blank { kind = "changed", count = after - before })

table :: Ref Int -> Statement -> Effect Unit
table tables statement = do
  names <- columns statement
  if Array.null names then void (step statement)
  else do
    rows <- Ref.new []
    total <- Ref.new 0
    whileE (step statement) do
      count <- Ref.modify (_ + 1) total
      when (count <= rowLimit) do
        texts <- rowTexts statement
        Ref.modify_ (flip Array.snoc texts) rows
    Ref.modify_ (_ + 1) tables
    found <- Ref.read rows
    counted <- Ref.read total
    emit blank { kind = "table", columns = names, rows = found, total = counted }
