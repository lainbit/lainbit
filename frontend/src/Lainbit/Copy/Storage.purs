module Lainbit.Copy.Storage (contents, rollBack, keepsKey) where

import Prelude

import Data.Array as Array
import Data.Foldable (for_)
import Data.FoldableWithIndex (forWithIndex_)
import Data.Maybe (Maybe(..))
import Data.String (Pattern(..), stripPrefix)
import Data.Traversable (for)
import Data.Tuple (Tuple(..))
import Effect (Effect)
import Foreign.Object (Object)
import Foreign.Object as Object
import Lainbit.Browser (call, get, page, run, thing)
import Lainbit.Dom (store, stored)

contents :: Effect (Object String)
contents = do
  all <- get "localStorage" page
  size <- get "length" all
  keys <- for (positions size) \index -> call "key" [ thing index ] all
  pairs <- for (Array.filter isOurs keys) \key -> do
    value <- stored key
    pure (Tuple key <$> value)
  pure (Object.fromFoldable (Array.catMaybes pairs))
  where
  positions size = if size == 0 then [] else Array.range 0 (size - 1)
  isOurs key = stripPrefix (Pattern "lainbit.") key /= Nothing

rollBack :: Object String -> Effect Unit
rollBack before = do
  after <- contents
  all <- get "localStorage" page
  for_ (Object.keys after) \key ->
    unless (Object.member key before) (run "removeItem" [ thing key ] all)
  forWithIndex_ before \key text ->
    when (Object.lookup key after /= Just text) (store key text)

keepsKey :: String
keepsKey = "keeps"
