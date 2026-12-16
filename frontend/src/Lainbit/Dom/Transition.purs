module Lainbit.Dom.Transition (Transition, isSupported, start, skip, ready, finished) where

import Prelude

import Control.Promise (fromAff, toAffE)
import Data.Maybe (Maybe, isJust)
import Effect (Effect)
import Effect.Aff (Aff)
import Lainbit.Browser (Thing, call, find, get, page, run, thing)

newtype Transition = Transition Thing

currentDocument :: Effect Thing
currentDocument = get "document" page

isSupported :: Effect Boolean
isSupported = do
  starts :: Maybe Thing <- currentDocument >>= find "startViewTransition"
  pure (isJust starts)

start :: Aff Unit -> Effect Transition
start update = Transition <$> (currentDocument >>= call "startViewTransition" [ thing (fromAff update) ])

skip :: Transition -> Effect Unit
skip (Transition transition) = run "skipTransition" [] transition

ready :: Transition -> Aff Unit
ready (Transition transition) = void (toAffE (get "ready" transition) :: Aff Thing)

finished :: Transition -> Aff Unit
finished (Transition transition) = void (toAffE (get "finished" transition) :: Aff Thing)
