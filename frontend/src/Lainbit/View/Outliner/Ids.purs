module Lainbit.View.Outliner.Ids
  ( blockId
  , outlineId
  ) where

import Prelude

import Lainbit.Outline (RowId)

blockId :: String -> RowId -> String
blockId name id = name <> "/" <> show id

outlineId :: String -> String
outlineId name = name <> "/outline"
