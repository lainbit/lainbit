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
import Effect.Uncurried (EffectFn1, mkEffectFn1, mkEffectFn2, runEffectFn1)
import Effect.Unsafe (unsafePerformEffect)
import Control.Promise (Promise, toAffE)
import Control.Monad.Error.Class (throwError)
import Data.Nullable (Nullable, toMaybe)
import Effect.Exception (error)
import Lainbit.Browser (Thing, construct, call, get, make, page, run, set, the, thing)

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

post :: forall r. Record r -> Effect Unit
post message = run "postMessage" [ thing message ] page

now :: Effect Number
now = get "Date" page >>= call "now" []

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
listen handle = set "onmessage" (mkEffectFn1 \event -> get "data" event >>= handle <<< the) page

cells :: Array String -> (String -> Aff Unit) -> Aff Unit
cells sources each = go 0
  where
  go index = for_ (Array.index sources index) \source -> do
    liftEffect (begin index)
    each source
    failed <- liftEffect finish
    unless failed (go (index + 1))

importModule :: String -> Aff Thing
importModule url = do
  importer <- liftEffect do
    kind <- get "Function" page
    construct kind [ thing "url", thing "return import(url)" ]
  toAffE (runEffectFn1 (the importer :: EffectFn1 String (Promise Thing)) url)

loadScript :: String -> Effect Unit
loadScript url = run "importScripts" [ thing url ] page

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

stored :: Thing -> Download -> String -> Aff Thing
stored store download url = do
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
