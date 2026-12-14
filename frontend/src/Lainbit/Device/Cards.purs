module Lainbit.Device.Cards
  ( Card
  , cardsIn
  , allCards
  , followEdits
  , moveCards
  ) where

import Prelude

import Control.Alternative (guard)
import Data.Array as Array
import Data.Foldable (foldl, sum)
import Data.Int (toNumber)
import Data.Int as Int
import Data.Map (Map)
import Data.Map as Map
import Data.Maybe (Maybe(..), fromMaybe, isJust, isNothing, maybe)
import Data.String (Pattern(..), Replacement(..), contains, joinWith, replaceAll, stripPrefix, stripSuffix, toLower, trim)
import Data.String.CodeUnits as CodeUnits
import Data.String.Regex (Regex)
import Data.String.Regex as Regex
import Data.String.Regex.Flags as Flags
import Data.String.Regex.Unsafe (unsafeRegex)
import Data.Tuple (Tuple(..))
import Foreign.Object (Object)
import Foreign.Object as Object
import Lainbit.Device.Page (Line, Page, keyOf, latestBy, normalize, withoutProperties)
import Lainbit.Types (Option)

type Face = { front :: String, back :: Array Line, options :: Maybe (Array Option) }

type Card = { cardId :: String, page :: String, front :: String, back :: Array Line, options :: Maybe (Array Option) }

allCards :: Array Page -> Array Card
allCards pages = latestBy _.cardId (pages >>= cardsIn)

cardsIn :: Page -> Array Card
cardsIn { name, lines } = Array.concat (Array.mapWithIndex cardsAt lines)
  where
  cardsAt index line = if contains (Pattern "#card") line.text && isCard line.text then map named (faces line (inside index line)) else []
  isCard text = Array.elem "#card" (Regex.split spaces text)
  inside index line = normalize (map clean (Array.takeWhile (\other -> not (other.indent <= line.indent)) (Array.drop (index + 1) lines)))
  clean line = line { text = withoutProperties line.text }
  named { front, back, options } = { cardId: keyOf name <> "::" <> front, page: name, front, back, options }

faces :: Line -> Array Line -> Array Face
faces line answer =
  if Array.any isHole parts then clozes parts answer
  else if Array.any (\{ text } -> trim text /= "") answer then [ quiz question answer ]
  else []
  where
  question = trim (replaceAll (Pattern "#card") (Replacement "") (withoutProperties line.text))
  parts = pieces question

data Piece = Plain String | Hole String

isHole :: Piece -> Boolean
isHole = case _ of
  Hole _ -> true
  Plain _ -> false

pieces :: String -> Array Piece
pieces text = Array.mapWithIndex piece (Regex.split guarded text)
  where
  piece index part = fromMaybe (Plain part) do
    guard (Int.odd index)
    Hole <$> (stripPrefix (Pattern "{{") part >>= stripSuffix (Pattern "}}"))

guarded :: Regex
guarded = unsafeRegex "(```[\\s\\S]*?```|`[^`]*`|\\$\\$[\\s\\S]*?\\$\\$|\\$[^$]*\\$|\\{\\{[\\s\\S]+?\\}\\})" Flags.noFlags

clozes :: Array Piece -> Array Line -> Array Face
clozes parts answer = map cloze holes
  where
  holes = Array.filter (\index -> maybe false isHole (Array.index parts index)) (Array.mapWithIndex const parts)

  cloze chosen =
    { front: fill chosen (const "{{?}}")
    , back: Array.cons { indent: 0.0, text: fill chosen (\inside -> "{{" <> inside <> "}}") } answer
    , options: Nothing
    }

  fill chosen mark = joinWith "" (Array.mapWithIndex (shown chosen mark) parts)

  shown chosen mark index = case _ of
    Plain text -> text
    Hole inside -> if index == chosen then mark inside else inside

quiz :: String -> Array Line -> Face
quiz front answer =
  if Array.length alternatives < 2 || Array.length (Array.filter _.right options) /= 1 then { front, back: answer, options: Nothing }
  else { front, back: normalize rest, options: Just options }
  where
  { yes: alternatives, no: rest } = Array.partition isAlternative answer
  options = map (\{ text } -> { text: CodeUnits.drop 5 text, right: isJust (stripPrefix (Pattern "DONE ") text) }) alternatives

isAlternative :: Line -> Boolean
isAlternative { indent, text } = indent == 0.0 && Regex.test task text

task :: Regex
task = unsafeRegex "^(TODO|DONE) ." Flags.noFlags

spaces :: Regex
spaces = unsafeRegex "\\s+" Flags.global

pairsOf :: String -> Map String Int
pairsOf text = Map.fromFoldableWith add (map (\index -> Tuple (CodeUnits.slice index (index + 2) letters) 1) starts)
  where
  letters = Regex.replace spaces " " (toLower text)
  starts = Array.filter (_ < CodeUnits.length letters - 1) (Array.range 0 (CodeUnits.length letters))

likeness :: String -> String -> Number
likeness a b
  | a == b = 1.0
  | otherwise = toNumber (2 * sum (Map.intersectionWith min left right)) / toNumber (max 1 (sum left + sum right))
      where
      left = pairsOf a
      right = pairsOf b

followEdits :: forall a. Array Card -> Array Card -> Object a -> Maybe (Object a)
followEdits before alive cards =
  if Array.null lost || Array.null unknown || Array.null matches then Nothing
  else Just (foldl follow cards matches)
  where
  ids = Object.fromFoldable (map (\card -> Tuple card.cardId unit) alive)
  lost = Array.filter (\id -> not (Object.member id ids)) (Object.keys cards)
  unknown = Array.filter (\card -> not (Object.member card.cardId cards)) alive
  answers = Map.fromFoldable (map (\card -> Tuple card.cardId (answerOf card)) before)
  answerOf { back, options } = { back, options }

  matches = Array.sortBy (\a b -> compare b.score a.score) (Array.filter (\match -> match.score >= sameQuestion) (unknown >>= scored))

  scored card = map score lost
    where
    prefix = keyOf card.page <> "::"
    answer = Just (answerOf card)
    score from = { from, to: card.cardId, score: if close >= sameAnswer && Map.lookup from answers == answer then 1.0 + close else close }
      where
      close
        | isJust (stripSuffix (Pattern ("::" <> card.front)) from) = 1.0
        | otherwise = maybe 0.0 (\old -> likeness old card.front) (stripPrefix (Pattern prefix) from)

  follow current { from, to } = case Object.lookup from current of
    Just card | isNothing (Object.lookup to current) -> Object.delete from (Object.insert to card current)
    _ -> current

moveCards :: forall a. String -> String -> Object a -> Object a
moveCards from to cards = Object.fromFoldable (map moved (Object.toUnfoldable cards :: Array _))
  where
  moved (Tuple id card) = Tuple (maybe id (\rest -> keyOf to <> "::" <> rest) (stripPrefix (Pattern (keyOf from <> "::")) id)) card

sameQuestion :: Number
sameQuestion = 0.75

sameAnswer :: Number
sameAnswer = 0.4
