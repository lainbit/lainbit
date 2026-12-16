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
import Lainbit.Storage as Storage

contents :: Effect (Object String)
contents = do
  keys <- Storage.names
  pairs <- for (Array.filter isOurs keys) \key -> do
    value <- Storage.readText key
    pure (Tuple key <$> value)
  pure (Object.fromFoldable (Array.catMaybes pairs))
  where
  isOurs key = stripPrefix (Pattern "lainbit.") key /= Nothing

rollBack :: Object String -> Effect Unit
rollBack before = do
  after <- contents
  for_ (Object.keys after) \key ->
    unless (Object.member key before) (Storage.removeText key)
  forWithIndex_ before \key text ->
    when (Object.lookup key after /= Just text) (Storage.writeText key text)

keepsKey :: String
keepsKey = "keeps"
