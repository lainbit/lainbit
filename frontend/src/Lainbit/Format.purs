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
  , isItem
  , label
  , kindFor
  , turnInto
  , prefix
  , body
  , continuing
  , autoformat
  , typography
  ) where

import Prelude

import Control.Alt ((<|>))
import Control.Alternative (guard)
import Data.Array as Array
import Data.Foldable (lookup)
import Data.Maybe (Maybe(..), fromMaybe, maybe)
import Data.String (Pattern(..), contains, stripPrefix, stripSuffix)
import Data.String.CodeUnits (drop, length, slice)
import Data.String.CodeUnits as String
import Data.Tuple (Tuple(..))
import Lainbit.Moment as Moment
import Lainbit.Numbered as Numbered
import Lainbit.Outline (cycleTask)
import Lainbit.Words.Format (words)

type Span = { text :: String, start :: Int, end :: Int }

type Result = { text :: String, start :: Int, caret :: Int }

data Kind = Text | Bullet | Number String | Toggle | Title | Subtitle | Heading | Quote | Callout | Task | Done | Moment String

derive instance Eq Kind

prefix :: Kind -> String
prefix = case _ of
  Text -> ""
  Bullet -> "- "
  Number lead -> lead
  Toggle -> "+ "
  Title -> "# "
  Subtitle -> "## "
  Heading -> "### "
  Quote -> "> "
  Callout -> "> [!note] "
  Task -> "TODO "
  Done -> "DONE "
  Moment lead -> lead

kindOf :: String -> Kind
kindOf text = fromMaybe Text (plain <|> numbered <|> moment)
  where
  plain = Array.find (\kind -> stripPrefix (Pattern (prefix kind)) text /= Nothing)
    [ Bullet, Toggle, Title, Subtitle, Heading, Callout, Quote, Task, Done ]
  numbered = Number <<< _.lead <$> Numbered.read text
  moment = Moment <<< _.prefix <$> Moment.read text

isSameKind :: Kind -> Kind -> Boolean
isSameKind = case _, _ of
  Number _, Number _ -> true
  Moment _, Moment _ -> true
  one, other -> one == other

isItem :: Kind -> Boolean
isItem = case _ of
  Bullet -> true
  Number _ -> true
  Toggle -> true
  Task -> true
  Done -> true
  _ -> false

label :: Kind -> String
label = case _ of
  Text -> words.text
  Bullet -> words.bullet
  Number _ -> words.numbered
  Toggle -> words.toggle
  Title -> words.title
  Subtitle -> words.subtitle
  Heading -> words.heading
  Quote -> words.quote
  Callout -> words.callout
  Task -> words.task
  Done -> words.task
  Moment _ -> words.lesson

kindFor :: String -> Maybe Kind
kindFor code = lookup code
  [ Tuple "Digit0" Text
  , Tuple "Digit1" Title
  , Tuple "Digit2" Subtitle
  , Tuple "Digit3" Heading
  , Tuple "Digit4" Task
  , Tuple "Digit5" Bullet
  , Tuple "Digit6" (Number "1. ")
  , Tuple "Digit7" Toggle
  , Tuple "Digit8" Callout
  ]

body :: String -> String
body text = fromMaybe text (stripPrefix (Pattern (prefix (kindOf text))) text)

turnInto :: Kind -> String -> String
turnInto kind text = prefix kind <> body text

continuing :: String -> Maybe { next :: String, own :: Int, isBare :: Boolean }
continuing text = case kind of
  Bullet -> following "- "
  Toggle -> following "+ "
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
    , { from: "\" ", to: "> " }
    , { from: ">> ", to: "+ " }
    , { from: "! ", to: "> [!note] " }
    ]

typography :: { text :: String, caret :: Int } -> Maybe { text :: String, caret :: Int, without :: String }
typography { text, caret } = Array.findMap swap symbols
  where
  head = String.take caret text
  isPlain = even (count "`" head) && even (count "$" head)
  even n = n `mod` 2 == 0
  count mark = Array.length <<< Array.filter (_ == mark) <<< map String.singleton <<< String.toCharArray

  swap (Tuple from to) = do
    kept <- stripSuffix (Pattern from) head
    guard (isPlain && not (endsWithAny kept))
    pure { text: kept <> to <> drop caret text, caret: length kept + length to, without: kept <> drop caret text }

  endsWithAny kept = String.takeRight 1 kept == "-" || String.takeRight 1 kept == "<"

  symbols =
    [ Tuple "←>" "↔"
    , Tuple "≤>" "⇔"
    , Tuple "->" "→"
    , Tuple "<-" "←"
    , Tuple "=>" "⇒"
    , Tuple ">=" "≥"
    , Tuple "<=" "≤"
    , Tuple "!=" "≠"
    , Tuple "+-" "±"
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
task { text, start, end } = { text: next, start: moved start, caret: moved end }
  where
  next = cycleTask text
  moved at = max 0 (at + length next - length text)

afterQuestion :: Span -> Boolean
afterQuestion { text, start, end } = case stripSuffix (Pattern " #card") text of
  Just question -> start == end && question /= "" && start >= length question
  Nothing -> false

card :: Span -> Result
card { text, end } = case stripSuffix (Pattern " #card") text of
  Just question -> { text: question, start: min end (length question), caret: min end (length question) }
  Nothing -> { text: text <> " #card", start: end, caret: end }
