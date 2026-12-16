module Lainbit.Numbered (Numbered, read, write, shownAt, renumber) where

import Prelude

import Data.Array as Array
import Data.Foldable (foldl, minimum)
import Data.Int (fromString)
import Data.Map (Map)
import Data.Map as Map
import Data.Maybe (Maybe(..), fromMaybe, isNothing)
import Data.String (Pattern(..))
import Data.String.CodeUnits (drop, indexOf, length, take, toCharArray)
import Data.Tuple (Tuple(..))

type Numbered = { number :: Int, lead :: String }

type Line id row = { id :: id, indent :: Int, text :: String | row }

type Item id = { id :: id, list :: id, first :: Int, number :: Int, expected :: Int }

type Open id = { indent :: Int, list :: id, first :: Int, next :: Int }

read :: String -> Maybe Numbered
read text = do
  size <- indexOf (Pattern ". ") text
  let digits = take size text
  number <- if size > 0 && size < 4 && Array.all isDigit (toCharArray digits) then fromString digits else Nothing
  pure { number, lead: digits <> ". " }
  where
  isDigit letter = letter >= '0' && letter <= '9'

write :: Int -> String
write number = show number <> ". "

shownAt :: Int -> String -> String
shownAt depth text = case depth `mod` 3, fromString (take (length text - 1) text) of
  1, Just number | number > 0 && number <= 26 -> take 1 (drop (number - 1) "abcdefghijklmnopqrstuvwxyz") <> "."
  2, Just number | number > 0 && number < 40 -> roman number <> "."
  _, _ -> text

roman :: Int -> String
roman number = fromMaybe "" do
  { value, sign } <- Array.find (\numeral -> numeral.value <= number) numerals
  pure (sign <> roman (number - value))
  where
  numerals =
    [ { value: 10, sign: "x" }
    , { value: 9, sign: "ix" }
    , { value: 5, sign: "v" }
    , { value: 4, sign: "iv" }
    , { value: 1, sign: "i" }
    ]

itemsOf :: forall id row. Array (Line id row) -> Array (Item id)
itemsOf rows = (foldl step { open: [], items: [] } rows).items
  where
  step :: { open :: Array (Open id), items :: Array (Item id) } -> Line id row -> { open :: Array (Open id), items :: Array (Item id) }
  step { open, items } row =
    let
      outer = Array.filter (\list -> list.indent < row.indent) open
      current = Array.find (\list -> list.indent == row.indent) open
    in
      case read row.text of
        Nothing -> { open: outer, items }
        Just { number } ->
          let
            list = fromMaybe { indent: row.indent, list: row.id, first: number, next: number } current
          in
            { open: Array.snoc outer (list { next = list.next + 1 })
            , items: Array.snoc items { id: row.id, list: list.list, first: list.first, number, expected: list.next }
            }

renumber :: forall id row. Ord id => Array (Line id row) -> Array (Line id row) -> Array (Line id row)
renumber before after
  | Array.all (\row -> isNothing (read row.text)) after = after
  | otherwise = map rewrite after
      where
      known = Map.fromFoldable (map (\item -> Tuple item.id item) (itemsOf before))
      items = itemsOf after
      lists = foldl collect Map.empty items
      numbers = Map.fromFoldable (Array.mapMaybe numbered items)

      collect :: Map id (Array (Item id)) -> Item id -> Map id (Array (Item id))
      collect found item = Map.insertWith (<>) item.list [ item ] found

      numbered item = do
        members <- Map.lookup item.list lists
        let remembered = Array.mapMaybe (\member -> Map.lookup member.id known) members
        first <- minimum (map _.first remembered)
        if Array.all (\old -> old.number == old.expected) remembered then Just (Tuple item.id (first + item.expected - item.first))
        else Nothing

      rewrite row = fromMaybe row do
        number <- Map.lookup row.id numbers
        { lead } <- read row.text
        pure (row { text = write number <> drop (length lead) row.text })
