module Lainbit.Table
  ( Table (..)
  , Cell (..)
  , Change (..)
  , blank
  , fromText
  , toText
  , isTable
  , isLine
  , isBlank
  , cellAt
  , setCell
  , height
  , width
  , corner
  , within
  , below
  , reshape
  ) where

import Control.Monad (guard)
import Data.Maybe (fromMaybe, isJust, listToMaybe)
import Data.Text (Text)
import Data.Text qualified as T

data Table = Table
  { heading :: [Text]
  , marks :: [Text]
  , rows :: [[Text]]
  }
  deriving stock (Show, Eq)

data Cell = Cell
  { line :: Int
  , column :: Int
  }
  deriving stock (Show, Eq)

data Change
  = AddRow
  | AddColumn
  | DropRow
  | DropColumn
  | AppendRow
  | AppendColumn
  deriving stock (Show, Eq, Enum, Bounded)

blank :: Table
blank =
  Table
    { heading = ["", "", ""]
    , marks = [dashes, dashes, dashes]
    , rows = [["", "", ""], ["", "", ""]]
    }

dashes :: Text
dashes = "---"

fromText :: Text -> Maybe Table
fromText source = do
  top : second : others <- traverse cellsOf (T.splitOn "\n" source)
  guard (all isDivider second)
  let size = maximum (map length (top : others))
      filled rest cells = take size (cells <> repeat rest)
  pure Table {heading = filled "" top, marks = filled dashes second, rows = map (filled "") others}
  where
    isDivider cell = not (T.null cell) && T.all (`elem` ['-', ':']) cell

toText :: Table -> Text
toText table = T.intercalate "\n" (map written (guarded table.heading : table.marks : map guarded table.rows))
  where
    written cells = "| " <> T.intercalate " | " cells <> " |"
    guarded = map (T.replace "|" "\\|" . T.replace "\n" " ")

isTable :: Text -> Bool
isTable = isJust . fromText

isLine :: Text -> Bool
isLine = isJust . cellsOf

cellsOf :: Text -> Maybe [Text]
cellsOf raw = do
  inside <- T.stripPrefix "|" (T.strip raw) >>= T.stripSuffix "|"
  pure (map (T.strip . T.replace hidden "|") (T.splitOn "|" (T.replace "\\|" hidden inside)))
  where
    hidden = "\0"

height, width :: Table -> Int
height table = length table.rows + 1
width table = length table.heading

corner :: Table -> Cell
corner table = Cell {line = height table - 1, column = width table - 1}

within :: Table -> Cell -> Cell
within table cell = Cell {line = min cell.line final.line, column = min cell.column final.column}
  where
    final = corner table

linesOf :: Table -> [[Text]]
linesOf table = table.heading : table.rows

cellAt :: Cell -> Table -> Text
cellAt cell table = fromMaybe "" (at cell.line (linesOf table) >>= at cell.column)
  where
    at index = listToMaybe . drop index

setCell :: Cell -> Text -> Table -> Table
setCell cell new table
  | cell.line == 0 = table {heading = put table.heading}
  | otherwise = table {rows = adjusted (cell.line - 1) put table.rows}
  where
    put = adjusted cell.column (const new)

adjusted :: Int -> (a -> a) -> [a] -> [a]
adjusted index change = zipWith (\n x -> if n == index then change x else x) [0 ..]

isBlank :: Table -> Bool
isBlank = all (all T.null) . linesOf

below :: Cell -> Table -> (Table, Maybe Cell)
below cell table
  | cell.line + 1 < height table = (table, Just under)
  | cell.line > 1 && all T.null (table.rows !! (cell.line - 1)) =
      (table {rows = init table.rows}, Nothing)
  | otherwise = (addRow (height table - 1) table, Just under)
  where
    under = cell {line = cell.line + 1}

reshape :: Change -> Cell -> Table -> Maybe (Table, Cell)
reshape change cell table = case change of
  AddRow -> Just (addRow cell.line table, cell {line = cell.line + 1})
  AddColumn -> Just (addColumn (cell.column + 1) table, cell {column = cell.column + 1})
  AppendRow -> Just (addRow (height table - 1) table, Cell {line = height table, column = 0})
  AppendColumn -> Just (addColumn (width table) table, Cell {line = 0, column = width table})
  DropRow -> do
    smaller <- dropRow cell.line table
    pure (smaller, cell {line = min cell.line (height smaller - 1)})
  DropColumn -> do
    smaller <- dropColumn cell.column table
    pure (smaller, cell {column = min cell.column (width smaller - 1)})

addRow :: Int -> Table -> Table
addRow index table = table {rows = inserted index (map (const "") table.heading) table.rows}

addColumn :: Int -> Table -> Table
addColumn index table =
  Table
    { heading = inserted index "" table.heading
    , marks = inserted index dashes table.marks
    , rows = map (inserted index "") table.rows
    }

dropRow :: Int -> Table -> Maybe Table
dropRow index table = case (index, table.rows) of
  (_, []) -> Nothing
  (0, top : others) -> Just table {heading = top, rows = others}
  (_, rows) -> Just table {rows = without (index - 1) rows}

dropColumn :: Int -> Table -> Maybe Table
dropColumn index table
  | width table == 1 = Nothing
  | otherwise =
      Just
        Table
          { heading = without index table.heading
          , marks = without index table.marks
          , rows = map (without index) table.rows
          }

inserted :: Int -> a -> [a] -> [a]
inserted index new list = take index list <> (new : drop index list)

without :: Int -> [a] -> [a]
without index list = take index list <> drop (index + 1) list
