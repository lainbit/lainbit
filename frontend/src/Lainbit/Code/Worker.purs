module Lainbit.Code.Worker
  ( Item
  , Message
  , blank
  , post
  , emit
  , flush
  , begin
  , finish
  , listen
  , cells
  , loadScript
  , importModule
  , rowLimit
  , now
  , Download
  , report
  , counted
  , stored
  , Store
  , openStore
  , isKept
  , objectUrl
  , textUrl
  , revokeUrl
  ) where

import Prelude

import Data.Array as Array
import Data.Foldable (for_)
import Data.Maybe (Maybe(..))
import Data.String as String
import Effect (Effect)
import Effect.Aff (Aff)
import Effect.Class (liftEffect)
import Effect.Ref (Ref)
import Effect.Ref as Ref
import Effect.Unsafe (unsafePerformEffect)
import Control.Promise (Promise, toAffE)
import Data.ArrayBuffer.Types (ArrayBuffer)
import Foreign (Foreign, unsafeFromForeign)
import Lainbit.Global as Global
import Web.Worker.DedicatedWorkerGlobalScope as Scope
import Web.Worker.GlobalScope as WorkerScope
import Web.Worker.MessageEvent as MessageEvent

type Item =
  { kind :: String
  , text :: String
  , line :: Int
  , columns :: Array String
  , rows :: Array (Array String)
  , total :: Int
  , count :: Int
  }

type Message = { cells :: Array String, typescript :: Boolean }

type State = { cell :: Int, items :: Array Item, size :: Int, flushedAt :: Number }

outputLimit :: Int
outputLimit = 20000

rowLimit :: Int
rowLimit = 200

blank :: Item
blank = { kind: "out", text: "", line: 0, columns: [], rows: [], total: 0, count: 0 }

state :: Ref State
state = unsafePerformEffect (Ref.new { cell: 0, items: [], size: 0, flushedAt: 0.0 })

foreign import post :: forall r. Record r -> Effect Unit

now :: Effect Number
now = Global.now

flush :: Effect Unit
flush = do
  moment <- now
  current <- Ref.modify (_ { flushedAt = moment }) state
  post { "type": "output", cell: current.cell, items: current.items }

emit :: Item -> Effect Unit
emit item = do
  current <- Ref.read state
  when (current.size <= outputLimit) do
    let
      size = current.size + String.length item.text + Array.length item.rows * 20
      merged = case Array.unsnoc current.items of
        Just { init, last } | item.kind == "out" && last.kind == "out" -> Array.snoc init (last { text = last.text <> item.text })
        _ -> Array.snoc current.items item
      items = if size > outputLimit then Array.snoc merged (blank { kind = "cut" }) else merged
    Ref.write current { items = items, size = size } state
    moment <- now
    when (moment - current.flushedAt > 120.0) flush

begin :: Int -> Effect Unit
begin cell = do
  Ref.modify_ (_ { cell = cell, items = [], size = 0 }) state
  post { "type": "start", cell }

finish :: Effect Boolean
finish = do
  flush
  current <- Ref.read state
  post { "type": "finish", cell: current.cell }
  pure (Array.any (\item -> item.kind == "error") current.items)

listen :: (Message -> Effect Unit) -> Effect Unit
listen handle = Scope.onMessage \event -> handle (unsafeFromForeign (MessageEvent.data_ event))

cells :: Array String -> (String -> Aff Unit) -> Aff Unit
cells sources each = go 0
  where
  go index = for_ (Array.index sources index) \source -> do
    liftEffect (begin index)
    each source
    failed <- liftEffect finish
    unless failed (go (index + 1))

foreign import importImpl :: String -> Effect (Promise Foreign)

foreign import data Store :: Type

foreign import openStoreImpl :: String -> Effect (Promise Store)

foreign import isKeptImpl :: Store -> String -> Effect (Promise Boolean)

foreign import storedImpl :: Store -> String -> (Number -> Effect Unit) -> Effect (Promise ArrayBuffer)

foreign import objectUrl :: String -> ArrayBuffer -> Effect String

foreign import textUrl :: String -> String -> Effect String

foreign import revokeUrl :: String -> Effect Unit

importModule :: String -> Aff Foreign
importModule = toAffE <<< importImpl

openStore :: String -> Aff Store
openStore = toAffE <<< openStoreImpl

isKept :: Store -> String -> Aff Boolean
isKept store = toAffE <<< isKeptImpl store

loadScript :: String -> Effect Unit
loadScript url = WorkerScope.importScripts [ url ]

type Download = { done :: Ref Number, total :: Number, started :: Number, said :: Ref Number }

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

counted :: Download -> Number -> Effect Unit
counted download size = do
  Ref.modify_ (_ + size) download.done
  report download false

stored :: Store -> Download -> String -> Aff ArrayBuffer
stored store download url = toAffE (storedImpl store url (counted download))
