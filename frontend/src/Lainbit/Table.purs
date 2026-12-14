module Lainbit.Table
  ( Table
  , Cell
  , empty
  , fromText
  , toText
  , isLine
  , apart
  , cellAt
  , setCell
  , addRow
  , addColumn
  , dropRow
  , dropColumn
  , height
  , width
  ) where

import Prelude

import Control.Alternative (guard)
import Data.Array as Array
import Data.Foldable (foldl)
import Data.Maybe (Maybe(..), fromMaybe)
import Data.String (Pattern(..), Replacement(..), joinWith, replaceAll, split, trim)
import Data.String.CodeUnits (drop, dropRight, take, takeRight, toCharArray)
import Lainbit.Types (Block)

type Table = { head :: Array String, marks :: Array String, rows :: Array (Array String) }

type Cell = { row :: Int, column :: Int }

empty :: Table
empty = { head: [ "", "", "" ], marks: [ "---", "---", "---" ], rows: [ [ "", "", "" ], [ "", "", "" ] ] }

fromText :: String -> Maybe Table
fromText text = do
  let lines = split (Pattern "\n") text
  guard (Array.length lines > 1 && Array.all isLine lines)
  { head: top, tail } <- Array.uncons lines
  { head: second, tail: below } <- Array.uncons tail
  let
    head = cellsOf top
    marks = cellsOf second
  guard (Array.all isDivider marks)
  let
    rows = map cellsOf below
    size = foldl (\widest row -> max widest (Array.length row)) (Array.length head) rows
  pure { head: filledTo size "" head, marks: filledTo size "---" marks, rows: map (filledTo size "") rows }
  where
  isDivider cell = cell /= "" && Array.all (\letter -> letter == '-' || letter == ':') (toCharArray cell)
  filledTo size blank cells = Array.take size (cells <> Array.replicate (size - Array.length cells) blank)

toText :: Table -> String
toText { head, marks, rows } = joinWith "\n" (map line ([ map guarded head, marks ] <> map (map guarded) rows))
  where
  line cells = "| " <> joinWith " | " cells <> " |"
  guarded = replaceAll (Pattern "|") (Replacement "\\|") >>> replaceAll (Pattern "\n") (Replacement " ")

isLine :: String -> Boolean
isLine raw = take 1 line == "|" && takeRight 1 line == "|" && line /= "|"
  where
  line = trim raw

cellsOf :: String -> Array String
cellsOf raw = map trim (go "" (drop 1 (dropRight 1 (trim raw))))
  where
  go :: String -> String -> Array String
  go cell rest
    | rest == "" = [ cell ]
    | take 2 rest == "\\|" = go (cell <> "|") (drop 2 rest)
    | take 1 rest == "|" = Array.cons cell (go "" (drop 1 rest))
    | otherwise = go (cell <> take 1 rest) (drop 1 rest)

apart :: Block -> Array Block
apart block =
  if Array.all isLine lines && fromText block.text == Nothing then map (\line -> block { text = line }) lines
  else [ block ]
  where
  lines = split (Pattern "\n") block.text

height :: Table -> Int
height table = Array.length table.rows + 1

width :: Table -> Int
width table = Array.length table.head

cellAt :: Cell -> Table -> String
cellAt { row, column } table = fromMaybe "" do
  cells <- if row == 0 then Just table.head else Array.index table.rows (row - 1)
  Array.index cells column

setCell :: Cell -> String -> Table -> Table
setCell { row, column } text table =
  if row == 0 then table { head = put table.head }
  else table { rows = fromMaybe table.rows (Array.modifyAt (row - 1) put table.rows) }
  where
  put cells = fromMaybe cells (Array.updateAt column text cells)

addRow :: Int -> Table -> Table
addRow at table = table { rows = fromMaybe table.rows (Array.insertAt (clamp 0 (height table - 1) at) blank table.rows) }
  where
  blank = Array.replicate (width table) ""

addColumn :: Int -> Table -> Table
addColumn at table =
  { head: widened "" table.head, marks: widened "---" table.marks, rows: map (widened "") table.rows }
  where
  widened blank cells = fromMaybe cells (Array.insertAt at blank cells)

dropRow :: Int -> Table -> Maybe Table
dropRow row table
  | height table == 1 = Nothing
  | row == 0 = do
      { head, tail } <- Array.uncons table.rows
      pure (table { head = head, rows = tail })
  | otherwise = (\rows -> table { rows = rows }) <$> Array.deleteAt (row - 1) table.rows

dropColumn :: Int -> Table -> Maybe Table
dropColumn column table
  | width table == 1 = Nothing
  | otherwise = do
      let without cells = fromMaybe cells (Array.deleteAt column cells)
      pure { head: without table.head, marks: without table.marks, rows: map without table.rows }
