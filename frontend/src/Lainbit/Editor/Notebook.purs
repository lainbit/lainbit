module Lainbit.Editor.Notebook
  ( Notebook
  , Cell
  , UseNotebook(..)
  , useNotebook
  , cellsUpTo
  ) where

import Prelude
import Prim hiding (Row)

import Data.Array as Array
import Data.Foldable (foldl, for_)
import Data.Map (Map)
import Data.Map as Map
import Data.Maybe (Maybe(..), maybe)
import Data.Newtype (class Newtype)
import Effect (Effect)
import Lainbit.Code.Output (Outcome)
import Lainbit.Code.Output as Output
import Lainbit.Code.Run as Run
import Lainbit.Code.Snippet (Snippet)
import Lainbit.Code.Snippet as Snippet
import Lainbit.Outline (Doc, RowId)
import React.Basic.Hooks (Hook, UseEffect, UseState, coerceHook, useEffect, useState, useState', (/\))
import React.Basic.Hooks as React

type Cell = { id :: RowId, snippet :: Snippet }

type Notebook =
  { outputs :: Map RowId Outcome
  , preview :: Array RowId
  , run :: Array Cell -> Effect Unit
  , runAll :: Doc -> Effect Unit
  , stop :: String -> Effect Unit
  , forget :: RowId -> Effect Unit
  , showPreview :: Array RowId -> Effect Unit
  , languages :: Doc -> Array String
  }

newtype UseNotebook hooks = UseNotebook (UseEffect String (UseState (Array RowId) (UseState (Map RowId Outcome) hooks)))

derive instance Newtype (UseNotebook hooks) _

useNotebook :: String -> Hook UseNotebook Notebook
useNotebook name = coerceHook React.do
  outputs /\ setOutputs <- useState (Map.empty :: Map RowId Outcome)
  preview /\ setPreview <- useState' ([] :: Array RowId)
  useEffect name do
    setOutputs (const Map.empty)
    setPreview []
    pure (pure unit)
  let
    run cells = for_ (Array.head cells >>= \cell -> Run.runnable cell.snippet.language) \language -> do
      let
        ids = map _.id cells
        each update = setOutputs \current -> foldl (\kept id -> Map.update update id kept) current ids
        shape index reshape = for_ (Array.index ids index) \id -> setOutputs (Map.update (Just <<< reshape) id)
      Run.start language (map _.snippet.code cells)
        { loading: each (Just <<< _ { phase = Run.Loading })
        , progress: \progress -> for_ (Array.last ids) \id -> setOutputs (Map.update (Just <<< _ { phase = Run.Loading, progress = Just progress }) id)
        , start: \index -> do
            moment <- Run.now
            each \outcome -> Just if outcome.phase == Run.Loading then outcome { phase = Run.Queued, progress = Nothing } else outcome
            shape index \outcome -> outcome { phase = Run.Running, items = [], started = if outcome.phase == Run.Running then outcome.started else moment, took = Nothing }
        , output: \index items -> shape index _ { items = items }
        , finish: \index -> do
            moment <- Run.now
            shape index \outcome -> outcome { phase = Run.Ran, took = Just (moment - outcome.started) }
        , end: \phase -> each (settle phase)
        }
      setOutputs \current -> foldl (\kept cell -> Map.insert cell.id (Output.queued cell.snippet.code) kept) current cells
  pure
    { outputs
    , preview
    , run
    , runAll: \doc -> for_ (languages doc) \language -> run (cellsOf language doc)
    , stop: \language -> for_ (Run.runnable language) Run.stop
    , forget: \id -> setOutputs (Map.delete id)
    , showPreview: setPreview
    , languages
    }

settle :: Run.Phase -> Outcome -> Maybe Outcome
settle phase outcome
  | outcome.phase == Run.Running = Just outcome { phase = phase }
  | outcome.phase == Run.Queued && phase == Run.Offline = Nothing
  | Array.elem outcome.phase [ Run.Queued, Run.Loading ] = Just outcome { phase = if phase == Run.Ran then Run.Skipped else phase }
  | otherwise = Just outcome

cellsOf :: String -> Doc -> Array Cell
cellsOf language doc = Array.filter (\cell -> cell.snippet.language == language) do
  row <- doc.rows
  maybe [] (\snippet -> [ { id: row.id, snippet } ]) (Snippet.fromText row.text)

cellsUpTo :: RowId -> String -> Doc -> Array Cell
cellsUpTo id language doc = maybe [] (\index -> Array.take (index + 1) notebook) (Array.findIndex (\cell -> cell.id == id) notebook)
  where
  notebook = cellsOf language doc

languages :: Doc -> Array String
languages doc = Array.nub (Array.mapMaybe runnable doc.rows)
  where
  runnable row = do
    snippet <- Snippet.fromText row.text
    snippet.language <$ Run.runnable snippet.language
