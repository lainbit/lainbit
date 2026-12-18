module Lainbit.Numbered
  ( numberOf
  , shownAt
  , renumber
  ) where

import Data.Char (isDigit)
import Data.List (find, mapAccumL)
import Data.Map.Strict qualified as Map
import Data.Maybe (catMaybes, fromMaybe, isNothing, mapMaybe)
import Data.Text (Text)
import Data.Text qualified as T
import Lainbit.Document (Row (..))
import Lainbit.Format (Kind (Number), kindOf, turnInto)
import Text.Read (readMaybe)

data Item = Item
  { key :: Int
  , list :: Int
  , first :: Int
  , number :: Int
  , expected :: Int
  }

data Open = Open
  { indent :: Int
  , list :: Int
  , first :: Int
  , next :: Int
  }

numberOf :: Text -> Maybe Int
numberOf source = case kindOf source of
  Number digits | T.all isDigit digits -> readMaybe (T.unpack digits)
  _ -> Nothing

shownAt :: Int -> Text -> Text
shownAt depth digits = case (depth `mod` 3, readMaybe (T.unpack digits)) of
  (1, Just number) | number > 0 && number <= 26 -> T.singleton (['a' ..] !! (number - 1)) <> "."
  (2, Just number) | number > 0 && number < 40 -> roman number <> "."
  _ -> digits <> "."

roman :: Int -> Text
roman number = maybe "" (\(value, sign) -> sign <> roman (number - value)) (find ((<= number) . fst) numerals)
  where
    numerals = [(10, "x"), (9, "ix"), (5, "v"), (4, "iv"), (1, "i")]

itemsOf :: [Row] -> [Item]
itemsOf = catMaybes . snd . mapAccumL step []
  where
    step :: [Open] -> Row -> ([Open], Maybe Item)
    step open row = case numberOf row.text of
      Nothing -> (outer, Nothing)
      Just number ->
        let list = fromMaybe (Open row.indent row.rowId number number) current
         in ( outer <> [list {next = list.next + 1}]
            , Just (Item row.rowId list.list list.first number list.next)
            )
      where
        outer = filter (\list -> list.indent < row.indent) open
        current = find (\list -> list.indent == row.indent) open

renumber :: [Row] -> [Row] -> [Row]
renumber before after
  | all (isNothing . numberOf . (.text)) after = after
  | otherwise = map rewrite after
  where
    known = Map.fromList [(item.key, item) | item <- itemsOf before]
    items = itemsOf after
    members = Map.fromListWith (<>) [(item.list, [item]) | item <- items]
    numbers = Map.fromList (mapMaybe numbered items)

    numbered :: Item -> Maybe (Int, Int)
    numbered item
      | null remembered || any (\old -> old.number /= old.expected) remembered = Nothing
      | otherwise = Just (item.key, minimum (map (.first) remembered) + item.expected - item.first)
      where
        remembered = mapMaybe (\member -> Map.lookup member.key known) (Map.findWithDefault [] item.list members)

    rewrite :: Row -> Row
    rewrite row = case Map.lookup row.rowId numbers of
      Just number
        | numberOf row.text /= Just number -> row {text = turnInto (Number (T.pack (show number))) row.text}
      _ -> row
