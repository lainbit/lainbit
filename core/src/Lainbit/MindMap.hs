module Lainbit.MindMap
  ( Node (..)
  , tag
  , isMap
  , titleOf
  , branches
  ) where

import Data.Text (Text)
import Data.Text qualified as T
import Lainbit.Document (Row (..))
import Lainbit.Format (body)

data Node = Node
  { key :: Int
  , text :: Text
  , kids :: [Node]
  }
  deriving stock (Show, Eq)

tag :: Text
tag = "#map"

isMap :: Text -> Bool
isMap = elem tag . T.splitOn " "

titleOf :: Text -> Text
titleOf = T.strip . T.replace tag "" . body

branches :: [Row] -> [Node]
branches = \case
  [] -> []
  row : rest ->
    let (inside, others) = span ((> row.indent) . (.indent)) rest
     in Node {key = row.rowId, text = body row.text, kids = branches inside} : branches others
