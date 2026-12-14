module Lainbit.Format
  ( Span
  , Result
  , bold
  , italic
  , strike
  , code
  , blank
  , Marks
  , marksAt
  , surround
  , pairOf
  , formula
  , link
  , task
  , card
  , afterQuestion
  , Kind(..)
  , kindOf
  , turnInto
  , prefix
  , body
  , continuing
  , autoformat
  ) where

import Prelude

import Data.Array as Array
import Data.Int (fromString)
import Data.Maybe (Maybe(..), fromMaybe, maybe)
import Data.String (Pattern(..), contains, stripPrefix, stripSuffix)
import Data.String.CodeUnits (drop, length, slice)
import Data.String.CodeUnits as String
import Lainbit.Moment as Moment
import Lainbit.Outline (cycleTask)

type Span = { text :: String, start :: Int, end :: Int }

type Result = { text :: String, start :: Int, caret :: Int }

data Kind = Text | Bullet | Title | Subtitle | Quote | Task | Done | Moment String

derive instance Eq Kind

prefix :: Kind -> String
prefix = case _ of
  Text -> ""
  Bullet -> "- "
  Title -> "# "
  Subtitle -> "## "
  Quote -> "> "
  Task -> "TODO "
  Done -> "DONE "
  Moment lead -> lead

kindOf :: String -> Kind
kindOf text = maybe plain (Moment <<< _.prefix) (Moment.read text)
  where
  plain = fromMaybe Text (Array.find (\kind -> stripPrefix (Pattern (prefix kind)) text /= Nothing) [ Bullet, Title, Subtitle, Quote, Task, Done ])

body :: String -> String
body text = fromMaybe text (stripPrefix (Pattern (prefix (kindOf text))) text)

turnInto :: Kind -> String -> String
turnInto kind text = prefix kind <> body text

continuing :: String -> Maybe { next :: String, own :: Int, isBare :: Boolean }
continuing text = case kindOf text of
  Bullet -> Just { next: "- ", own: 2, isBare: body text == "" }
  Task -> Just { next: "TODO ", own: 5, isBare: body text == "" }
  Done -> Just { next: "TODO ", own: 5, isBare: body text == "" }
  _ -> do
    at <- String.indexOf (Pattern ". ") text
    number <- fromString (String.take at text)
    pure { next: show (number + 1) <> ". ", own: at + 2, isBare: length text == at + 2 }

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
    ]

bold :: Span -> Result
bold = wrap "**"

italic :: Span -> Result
italic = wrap "*"

strike :: Span -> Result
strike = wrap "~~"

code :: Span -> Result
code = wrap "`"

blank :: Span -> Result
blank at
  | isWrapped "{{" "}}" at = unwrap 2 at
  | otherwise =
      let
        result = surround "{{" "}}" at
      in
        if contains (Pattern "#card") result.text then result else result { text = trimEnd result.text <> " #card" }

type Marks = { bold :: Boolean, italic :: Boolean, strike :: Boolean, code :: Boolean, formula :: Boolean, blank :: Boolean }

marksAt :: Span -> Marks
marksAt at =
  { bold: isWrapped "**" "**" at
  , italic: isWrapped "*" "*" at
  , strike: isWrapped "~~" "~~" at
  , code: isWrapped "`" "`" at
  , formula: isWrapped "$" "$" at
  , blank: isWrapped "{{" "}}" at
  }

isWrapped :: String -> String -> Span -> Boolean
isWrapped open close { text, start, end } = endsWith open && stripPrefix (Pattern close) (drop end text) /= Nothing && not isOnlyBold
  where
  endsWith ending = stripSuffix (Pattern ending) (String.take start text) /= Nothing
  isOnlyBold = open == "*" && endsWith "**" && not (endsWith "***")

unwrap :: Int -> Span -> Result
unwrap size { text, start, end } =
  { text: String.take (start - size) text <> slice start end text <> drop (end + size) text, start: start - size, caret: end - size }

formula :: Span -> Result
formula = wrap "$"

wrap :: String -> Span -> Result
wrap mark at@{ text, start, end } =
  if isWrapped mark mark at then unwrap size at
  else if holdsMarks then { text: String.take start text <> slice size (length inner - size) inner <> drop end text, start, caret: end - 2 * size }
  else surround mark mark at
  where
  size = length mark
  inner = slice start end text
  holdsMarks = mark /= "*" && length inner > 2 * size
    && stripPrefix (Pattern mark) inner /= Nothing
    && stripSuffix (Pattern mark) inner /= Nothing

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
