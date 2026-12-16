module Lainbit.Copy.Markdown (Heading, document) where

import Prelude

import Control.Alt ((<|>))
import Data.Array as Array
import Data.Array.NonEmpty as NonEmpty
import Data.Foldable (foldl)
import Data.Maybe (Maybe(..), fromMaybe, isJust, maybe)
import Data.Monoid (power)
import Data.String
  ( Pattern(..)
  , Replacement(..)
  , contains
  , drop
  , joinWith
  , length
  , replaceAll
  , split
  , stripPrefix
  , trim
  )
import Data.String.Regex (Regex)
import Data.String.Regex as Regex
import Data.String.Regex.Flags as Flags
import Data.String.Regex.Unsafe (unsafeRegex)
import Lainbit.Properties as Properties
import Lainbit.Types (Block)

type Heading = { title :: String, icon :: Maybe String }

data Piece = Gap | Item String | Text String

document :: (String -> String) -> Heading -> Array Block -> String
document retarget { title, icon } blocks = joined (Array.cons (Text heading) content)
  where
  content = pieces (map render (leveled (withoutProperties blocks)))
  heading = "# " <> maybe "" (_ <> " ") icon <> oneLine title
  render block = block { text = wiki retarget (highlighted block.text) }

oneLine :: String -> String
oneLine = replaceAll (Pattern "\n") (Replacement " ")

withoutProperties :: Array Block -> Array Block
withoutProperties blocks = map colorless case Array.uncons blocks of
  Just { head, tail } | isJust (Properties.fromText head.text) -> tail
  _ -> blocks
  where
  colorless block = block { text = (Properties.takeTrailing Properties.Color block.text).text }

leveled :: Array Block -> Array Block
leveled blocks = (foldl next { open: [], done: [] } blocks).done
  where
  next { open, done } block =
    let
      above = Array.filter (_ < block.indent) open
    in
      { open: Array.snoc above block.indent, done: Array.snoc done (block { indent = Array.length above }) }

pieces :: Array Block -> Array Piece
pieces blocks = (foldl next { base: 1, done: [] } blocks).done
  where
  next { base, done } block
    | block.indent == 0 = case markOf block.text of
        Just row -> { base: 0, done: Array.snoc done (Item (item 0 row)) }
        Nothing -> { base: 1, done: Array.snoc done (if isEmpty block.text then Gap else Text block.text) }
    | otherwise =
        let
          row = fromMaybe { mark: "- ", text: block.text } (markOf block.text)
        in
          { base, done: Array.snoc done (Item (item (block.indent - base) row)) }

isEmpty :: String -> Boolean
isEmpty text = trim text == ""

markOf :: String -> Maybe { mark :: String, text :: String }
markOf text = started "- " "- " <|> started "+ " "- " <|> started "TODO " "- [ ] " <|> started "DONE " "- [x] " <|> numbered
  where
  started lead mark = { mark, text: _ } <$> stripPrefix (Pattern lead) text
  numbered = do
    found <- Regex.match number text
    mark <- NonEmpty.head found
    pure { mark, text: drop (length mark) text }

item :: Int -> { mark :: String, text :: String } -> String
item depth { mark, text } = joinWith "\n" (Array.mapWithIndex line (split (Pattern "\n") text))
  where
  margin = power "    " depth
  hanging = margin <> if contains (Pattern "[") mark then "  " else power " " (length mark)
  line index content
    | index == 0 = trimmedEnd (margin <> mark <> content)
    | isEmpty content = ""
    | otherwise = hanging <> content

trimmedEnd :: String -> String
trimmedEnd = Regex.replace (unsafeRegex "[ \\t]+$" Flags.noFlags) ""

joined :: Array Piece -> String
joined all = (foldl next { text: "", before: Gap } all).text <> "\n"
  where
  next { text, before } piece = case piece of
    Gap -> { text, before: Gap }
    Text content -> { text: if text == "" then content else text <> "\n\n" <> content, before: piece }
    Item content -> { text: text <> (if isItem before then "\n" else "\n\n") <> content, before: piece }

  isItem = case _ of
    Item _ -> true
    _ -> false

highlighted :: String -> String
highlighted = Regex.replace' holes \whole inside -> case Array.head inside of
  Just (Just text) | isPlain text -> "==" <> trim text <> "=="
  _ -> whole
  where
  isPlain text = not (contains (Pattern "\n") text || contains (Pattern "==") text)

wiki :: (String -> String) -> String -> String
wiki retarget = Regex.replace' links \whole inside -> case Array.head inside of
  Just (Just name) | trim name /= "" -> "[[" <> retarget (trim name) <> "]]"
  _ -> whole

number :: Regex
number = unsafeRegex "^\\d{1,9}\\. " Flags.noFlags

holes :: Regex
holes = outsideCode "\\{\\{([\\s\\S]+?)\\}\\}"

links :: Regex
links = outsideCode "\\[\\[([\\s\\S]*?)\\]\\]"

outsideCode :: String -> Regex
outsideCode wanted = unsafeRegex (joinWith "|" [ codeBlock, code, mathBlock, math, wanted ]) Flags.global
  where
  codeBlock = "```[\\s\\S]*?```"
  code = "`[^`]*`"
  mathBlock = "\\$\\$[\\s\\S]*?\\$\\$"
  math = "\\$[^$]*\\$"
