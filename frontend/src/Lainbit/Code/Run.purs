module Lainbit.Code.Run
  ( Language(..)
  , Tone(..)
  , Item(..)
  , Phase(..)
  , Events
  , Progress
  , runnable
  , problemLine
  , start
  , warm
  , stop
  , seconds
  , now
  ) where

import Prelude

import Data.Array as Array
import Data.Foldable (for_)
import Data.Map (Map)
import Data.Map as Map
import Data.Maybe (Maybe(..), isJust, maybe)
import Effect (Effect)
import Effect.Ref (Ref)
import Effect.Ref as Ref
import Effect.Timer (TimeoutId, clearTimeout, setTimeout)
import Effect.Unsafe (unsafePerformEffect)
import Foreign (unsafeFromForeign)
import Lainbit.Global as Global
import Web.Worker.MessageEvent as MessageEvent
import Web.Worker.Options (Credentials(..), WorkerType(..))
import Web.Worker.Worker (Worker)
import Web.Worker.Worker as Thread
import Lainbit.Code.Worker as Worker

data Language = JavaScript | TypeScript | Python | Sql | Lua | Haskell | Rust

derive instance Eq Language

data Tone = Plain | Warning | Problem

derive instance Eq Tone

data Item
  = Printed Tone String
  | Value String
  | Grid { columns :: Array String, rows :: Array (Array String), total :: Int }
  | Failure { text :: String, line :: Maybe Int }
  | Changed Int
  | Cut
  | Blocked

data Phase = Queued | Loading | Running | Ran | Skipped | Halted | TooSlow | Offline

derive instance Eq Phase

type Progress = { done :: Number, total :: Number, left :: Number, preparing :: Boolean }

type Events =
  { loading :: Effect Unit
  , progress :: Progress -> Effect Unit
  , start :: Int -> Effect Unit
  , output :: Int -> Array Item -> Effect Unit
  , finish :: Int -> Effect Unit
  , end :: Phase -> Effect Unit
  }

type Engine = { file :: String, keep :: Boolean, limit :: Int, typescript :: Boolean, module :: Boolean, warm :: Boolean }

type Live =
  { worker :: Worker
  , token :: Int
  , timer :: Maybe TimeoutId
  , ending :: Maybe (String -> Effect Unit)
  }

engine :: Language -> Engine
engine = case _ of
  JavaScript -> { file: "javascript", keep: false, limit: 5000, typescript: false, module: false, warm: false }
  TypeScript -> { file: "javascript", keep: false, limit: 5000, typescript: true, module: false, warm: false }
  Python -> { file: "python", keep: true, limit: 15000, typescript: false, module: true, warm: false }
  Sql -> { file: "sql", keep: true, limit: 5000, typescript: false, module: false, warm: false }
  Lua -> { file: "lua", keep: true, limit: 5000, typescript: false, module: false, warm: false }
  Haskell -> { file: "haskell", keep: true, limit: 10000, typescript: false, module: false, warm: true }
  Rust -> { file: "rust", keep: true, limit: 30000, typescript: false, module: true, warm: false }

lives :: Ref (Map String Live)
lives = unsafePerformEffect (Ref.new Map.empty)

spares :: Ref (Map String Worker)
spares = unsafePerformEffect (Ref.new Map.empty)

type Incoming =
  { "type" :: String
  , done :: Number
  , total :: Number
  , left :: Number
  , stage :: String
  , cell :: Int
  , items :: Array Worker.Item
  }

foreign import send :: forall r. Worker -> Record r -> Effect Unit

foreign import onFailure :: Worker -> Effect Unit -> Effect Unit

fresh :: Engine -> Effect Worker
fresh setup = Thread.new ("workers/" <> setup.file <> ".js") { name: "", "type": if setup.module then Module SameOrigin else Classic }

warm :: Language -> Effect Unit
warm language = when setup.warm do
  ready <- (||) <$> (Map.member name <$> Ref.read spares) <*> (Map.member name <$> Ref.read lives)
  unless ready do
    worker <- fresh setup
    Ref.modify_ (Map.insert name worker) spares
  where
  name = key language
  setup = engine language

tokens :: Ref Int
tokens = unsafePerformEffect (Ref.new 0)

runnable :: String -> Maybe Language
runnable = case _ of
  "javascript" -> Just JavaScript
  "typescript" -> Just TypeScript
  "python" -> Just Python
  "sql" -> Just Sql
  "lua" -> Just Lua
  "haskell" -> Just Haskell
  "rust" -> Just Rust
  _ -> Nothing

key :: Language -> String
key = case _ of
  JavaScript -> "javascript"
  TypeScript -> "typescript"
  Python -> "python"
  Sql -> "sql"
  Lua -> "lua"
  Haskell -> "haskell"
  Rust -> "rust"

start :: Language -> Array String -> Events -> Effect Unit
start language cells events = do
  end language "halted"
  token <- Ref.modify (_ + 1) tokens
  existing <- Map.lookup name <$> Ref.read lives
  worker <- case existing of
    Just found -> pure found.worker
    Nothing -> do
      spare <- Map.lookup name <$> Ref.read spares
      Ref.modify_ (Map.delete name) spares
      maybe (fresh setup) pure spare
  warm language
  Ref.modify_ (Map.insert name { worker, token, timer: Nothing, ending: Just (events.end <<< ending) }) lives
  let
    mine = do
      current <- Map.lookup name <$> Ref.read lives
      pure case current of
        Just found -> found.token == token && isJust found.ending
        Nothing -> false
    hearing event = mine >>= flip when do
      let message = unsafeFromForeign (MessageEvent.data_ event) :: Incoming
      case message."type" of
        "loading" -> events.loading
        "progress" -> events.progress { done: message.done, total: message.total, left: message.left, preparing: message.stage == "prepare" }
        "running" -> do
          timer <- setTimeout setup.limit (end language "slow")
          Ref.modify_ (Map.update (Just <<< _ { timer = Just timer }) name) lives
        "start" -> events.start message.cell
        "output" -> events.output message.cell (map item message.items)
        "finish" -> events.finish message.cell
        "done" -> end language "finished"
        "broken" -> end language "offline"
        _ -> pure unit
  Thread.onMessage hearing worker
  onFailure worker (end language "offline")
  send worker { cells, typescript: setup.typescript }
  where
  name = key language
  setup = engine language

end :: Language -> String -> Effect Unit
end language reason = do
  current <- Map.lookup name <$> Ref.read lives
  for_ current \found -> for_ found.ending \finishing -> do
    for_ found.timer clearTimeout
    if reason /= "finished" || not (engine language).keep then do
      Thread.terminate found.worker
      Ref.modify_ (Map.delete name) lives
      warm language
    else Ref.modify_ (Map.insert name found { timer = Nothing, ending = Nothing }) lives
    finishing reason
  where
  name = key language

stop :: Language -> Effect Unit
stop language = end language "halted"

now :: Effect Number
now = Global.now

seconds :: Language -> Int
seconds language = (engine language).limit / 1000

problemLine :: Array Item -> Maybe Int
problemLine items = case Array.find isFailure items of
  Just (Failure failure) -> failure.line
  _ -> Nothing
  where
  isFailure = case _ of
    Failure _ -> true
    _ -> false

ending :: String -> Phase
ending = case _ of
  "slow" -> TooSlow
  "offline" -> Offline
  "halted" -> Halted
  _ -> Ran

item :: Worker.Item -> Item
item raw = case raw.kind of
  "warn" -> Printed Warning raw.text
  "err" -> Printed Problem raw.text
  "value" -> Value raw.text
  "table" -> Grid { columns: raw.columns, rows: raw.rows, total: raw.total }
  "error" -> Failure { text: raw.text, line: if raw.line > 0 then Just raw.line else Nothing }
  "changed" -> Changed raw.count
  "cut" -> Cut
  "blocked" -> Blocked
  _ -> Printed Plain raw.text
