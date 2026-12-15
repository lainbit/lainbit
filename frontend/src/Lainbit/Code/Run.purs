module Lainbit.Code.Run
  ( Language(..)
  , Tone(..)
  , Item(..)
  , Phase(..)
  , Events
  , runnable
  , problemLine
  , start
  , stop
  , seconds
  ) where

import Prelude

import Data.Array as Array
import Data.Maybe (Maybe(..))
import Effect (Effect)
import Effect.Uncurried (EffectFn1, EffectFn3, runEffectFn1, runEffectFn3)

data Language = JavaScript | TypeScript | Python | Sql | Lua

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

data Phase = Queued | Loading | Running | Ran | Skipped | Halted | TooSlow | Offline

derive instance Eq Phase

type Events =
  { loading :: Effect Unit
  , start :: Int -> Effect Unit
  , output :: Int -> Array Item -> Effect Unit
  , finish :: Int -> Effect Unit
  , end :: Phase -> Effect Unit
  }

type RawItem =
  { kind :: String
  , text :: String
  , line :: Int
  , columns :: Array String
  , rows :: Array (Array String)
  , total :: Int
  , count :: Int
  }

type RawEvents =
  { loading :: Effect Unit
  , start :: Int -> Effect Unit
  , output :: Int -> Array RawItem -> Effect Unit
  , finish :: Int -> Effect Unit
  , end :: String -> Effect Unit
  }

foreign import startImpl :: EffectFn3 String (Array String) RawEvents Unit
foreign import stopImpl :: EffectFn1 String Unit
foreign import secondsImpl :: String -> Int

runnable :: String -> Maybe Language
runnable = case _ of
  "javascript" -> Just JavaScript
  "typescript" -> Just TypeScript
  "python" -> Just Python
  "sql" -> Just Sql
  "lua" -> Just Lua
  _ -> Nothing

key :: Language -> String
key = case _ of
  JavaScript -> "javascript"
  TypeScript -> "typescript"
  Python -> "python"
  Sql -> "sql"
  Lua -> "lua"

start :: Language -> Array String -> Events -> Effect Unit
start language cells events = runEffectFn3 startImpl (key language) cells
  { loading: events.loading
  , start: events.start
  , output: \cell raw -> events.output cell (map item raw)
  , finish: events.finish
  , end: events.end <<< ending
  }

stop :: Language -> Effect Unit
stop = runEffectFn1 stopImpl <<< key

seconds :: Language -> Int
seconds = secondsImpl <<< key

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

item :: RawItem -> Item
item raw = case raw.kind of
  "warn" -> Printed Warning raw.text
  "err" -> Printed Problem raw.text
  "value" -> Value raw.text
  "table" -> Grid { columns: raw.columns, rows: raw.rows, total: raw.total }
  "error" -> Failure { text: raw.text, line: if raw.line > 0 then Just raw.line else Nothing }
  "changed" -> Changed raw.count
  "cut" -> Cut
  _ -> Printed Plain raw.text
