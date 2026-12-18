module Lainbit.Flashcard
  ( Flashcard (..)
  , Option (..)
  , flashcards
  , flashcardsAt
  , hidden
  ) where

import Control.Monad (guard)
import Data.Aeson (ToJSON)
import Data.List (partition, sortOn, tails)
import Data.Maybe (listToMaybe, mapMaybe)
import Data.Text (Text)
import Data.Text qualified as T
import GHC.Generics (Generic)
import Lainbit.Format (Kind (Done, Task), body, kindOf)
import Lainbit.Outline (Block (..), normalize, withoutProperties)

data Flashcard = Flashcard
  { front :: Text
  , back :: [Block]
  , options :: Maybe [Option]
  }
  deriving stock (Show, Eq)

data Option = Option
  { text :: Text
  , right :: Bool
  }
  deriving stock (Show, Eq, Generic)
  deriving anyclass (ToJSON)

hidden :: Text
hidden = "{{?}}"

flashcards :: [Block] -> [Flashcard]
flashcards blocks = concat [flashcardsAt block below | block : below <- tails blocks]

flashcardsAt :: Block -> [Block] -> [Flashcard]
flashcardsAt block below
  | "#card" `notElem` T.words block.text = []
  | any isHole segments = clozes segments answer
  | all (T.null . T.strip . (.text)) answer = []
  | otherwise = [quiz question answer]
  where
    question = T.strip (T.replace "#card" "" (withoutProperties block.text))
    segments = segmentsOf question
    answer =
      normalize
        [ Block {indent = b.indent, text = withoutProperties b.text}
        | b <- takeWhile ((> block.indent) . (.indent)) below
        ]

data Segment = Plain Text | Hole Text

isHole :: Segment -> Bool
isHole = \case
  Hole _ -> True
  Plain _ -> False

segmentsOf :: Text -> [Segment]
segmentsOf source = case listToMaybe (sortOn position (mapMaybe enclosed delimiters)) of
  Nothing -> [Plain source]
  Just (before, segment, rest) -> Plain before : segment : segmentsOf rest
  where
    position (before, _, _) = T.length before
    enclosed (opening, closing, segment) = do
      let (before, found) = T.breakOn opening source
      (content, end) <- T.breakOn closing <$> T.stripPrefix opening found
      rest <- T.stripPrefix closing end
      guard (not (T.null content))
      pure (before, segment content, rest)
    delimiters = [verbatim "```", verbatim "`", verbatim "$$", verbatim "$", ("{{", "}}", Hole)]
    verbatim mark = (mark, mark, \content -> Plain (mark <> content <> mark))

clozes :: [Segment] -> [Block] -> [Flashcard]
clozes segments answer = [cloze index | (index, Hole _) <- numbered]
  where
    numbered = zip [0 :: Int ..] segments
    cloze chosen =
      Flashcard
        { front = filled chosen (const hidden)
        , back = Block {indent = 0, text = filled chosen (\inside -> "{{" <> inside <> "}}")} : answer
        , options = Nothing
        }
    filled chosen shown = foldMap (segmentText chosen shown) numbered
    segmentText chosen shown (index, segment) = case segment of
      Plain text -> text
      Hole inside
        | index == chosen -> shown inside
        | otherwise -> inside

quiz :: Text -> [Block] -> Flashcard
quiz front answer
  | length options >= 2 && length (filter (.right) options) == 1 =
      Flashcard {front, back = normalize others, options = Just options}
  | otherwise = Flashcard {front, back = answer, options = Nothing}
  where
    (alternatives, others) = partition isAlternative answer
    options = [Option {text = body b.text, right = kindOf b.text == Done} | b <- alternatives]

isAlternative :: Block -> Bool
isAlternative block = block.indent == 0 && kindOf block.text `elem` [Task, Done] && not (T.null (body block.text))
