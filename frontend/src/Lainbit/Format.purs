module Lainbit.Format
  ( Span
  , Result
  , tagged
  , isFormula
  , surround
  , pairOf
  , formula
  , link
  , task
  , card
  , afterQuestion
  , Kind(..)
  , kindOf
  , isSameKind
  , turnInto
  , prefix
  , body
  , continuing
  , autoformat
  ) where

import Prelude

import Control.Alt ((<|>))
import Data.Array as Array
import Data.Maybe (Maybe(..), fromMaybe, maybe)
import Data.String (Pattern(..), contains, stripPrefix, stripSuffix)
import Data.String.CodeUnits (drop, length, slice)
import Data.String.CodeUnits as String
import Lainbit.Moment as Moment
import Lainbit.Numbered as Numbered
import Lainbit.Outline (cycleTask)

type Span = { text :: String, start :: Int, end :: Int }

type Result = { text :: String, start :: Int, caret :: Int }

data Kind = Text | Bullet | Number String | Title | Subtitle | Heading | Quote | Task | Done | Moment String

derive instance Eq Kind

prefix :: Kind -> String
prefix = case _ of
  Text -> ""
  Bullet -> "- "
  Number lead -> lead
  Title -> "# "
  Subtitle -> "## "
  Heading -> "### "
  Quote -> "> "
  Task -> "TODO "
  Done -> "DONE "
  Moment lead -> lead

kindOf :: String -> Kind
kindOf text = fromMaybe Text (plain <|> numbered <|> moment)
  where
  plain = Array.find (\kind -> stripPrefix (Pattern (prefix kind)) text /= Nothing)
    [ Bullet, Title, Subtitle, Heading, Quote, Task, Done ]
  numbered = Number <<< _.lead <$> Numbered.read text
  moment = Moment <<< _.prefix <$> Moment.read text

isSameKind :: Kind -> Kind -> Boolean
isSameKind = case _, _ of
  Number _, Number _ -> true
  Moment _, Moment _ -> true
  one, other -> one == other

body :: String -> String
body text = fromMaybe text (stripPrefix (Pattern (prefix (kindOf text))) text)

turnInto :: Kind -> String -> String
turnInto kind text = prefix kind <> body text

continuing :: String -> Maybe { next :: String, own :: Int, isBare :: Boolean }
continuing text = case kind of
  Bullet -> following "- "
  Task -> following "TODO "
  Done -> following "TODO "
  Number lead -> following (maybe lead (\found -> Numbered.write (found.number + 1)) (Numbered.read lead))
  _ -> Nothing
  where
  kind = kindOf text
  following next = Just { next, own: length (prefix kind), isBare: body text == "" }

autoformat :: String -> String
autoformat text = fromMaybe text (Array.findMap translate marks)
  where
  translate mark = (mark.to <> _) <$> stripPrefix (Pattern mark.from) text

  marks =
    [ { from: "[] ", to: "TODO " }
    , { from: "[ ] ", to: "TODO " }
    , { from: "[x] ", to: "DONE " }
    , { from: "- [] ", to: "TODO " }
    , { from: "- [ ] ", to: "TODO " }
    , { from: "- [x] ", to: "DONE " }
    , { from: "* ", to: "- " }
    , { from: "1) ", to: "1. " }
    ]

tagged :: String -> String
tagged text = if contains (Pattern "#card") text then text else trimEnd text <> " #card"

isFormula :: Span -> Boolean
isFormula { text, start, end } = hasBefore && hasAfter
  where
  hasBefore = stripSuffix (Pattern "$") (String.take start text) /= Nothing
  hasAfter = stripPrefix (Pattern "$") (drop end text) /= Nothing

formula :: Span -> Result
formula at@{ text, start, end }
  | isFormula at =
      { text: String.take (start - 1) text <> slice start end text <> drop (end + 1) text
      , start: start - 1
      , caret: end - 1
      }
  | otherwise = surround "$" "$" at

trimEnd :: String -> String
trimEnd text = fromMaybe text (trimEnd <$> stripSuffix (Pattern " ") text)

surround :: String -> String -> Span -> Result
surround open close { text, start, end } =
  { text: String.take start text <> open <> slice start end text <> close <> drop end text
  , start: start + length open
  , caret: end + length open
  }

pairOf :: String -> Maybe { open :: String, close :: String }
pairOf key = Array.find (\pair -> pair.open == key)
  [ { open: "[", close: "]" }
  , { open: "(", close: ")" }
  , { open: "{", close: "}" }
  , { open: "\"", close: "\"" }
  , { open: "`", close: "`" }
  , { open: "$", close: "$" }
  , { open: "*", close: "*" }
  , { open: "~", close: "~" }
  , { open: "=", close: "=" }
  ]

link :: Span -> Result
link { text, start, end } =
  { text: String.take start text <> opening <> drop end text
  , start: start + length opening
  , caret: start + length opening
  }
  where
  opening = "[[" <> slice start end text

task :: Span -> Result
task { text, end } = { text: next, start: caret, caret }
  where
  next = cycleTask text
  caret = max 0 (end + length next - length text)

afterQuestion :: Span -> Boolean
afterQuestion { text, start, end } = case stripSuffix (Pattern " #card") text of
  Just question -> start == end && question /= "" && start >= length question
  Nothing -> false

card :: Span -> Result
card { text, end } = case stripSuffix (Pattern " #card") text of
  Just question -> { text: question, start: min end (length question), caret: min end (length question) }
  Nothing -> { text: text <> " #card", start: end, caret: end }
