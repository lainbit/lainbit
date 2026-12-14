module Lainbit.Format
  ( Kind (..)
  , prefix
  , kindOf
  , body
  , turnInto
  , flipTask
  , cycleTask
  , autoformat
  , Continuation (..)
  , continuing
  , afterQuestion
  , Style (..)
  , style
  , Frame (..)
  , frame
  , codeFrame
  , isCode
  , codeBlock
  ) where

import Data.Char (isDigit)
import Data.List (find)
import Data.Maybe (fromMaybe, isJust)
import Data.Text (Text)
import Data.Text qualified as T
import Text.Read (readMaybe)

data Kind = Paragraph | Bullet | Title | Subtitle | Quote | Task | Done
  deriving stock (Show, Eq, Enum, Bounded)

prefix :: Kind -> Text
prefix = \case
  Paragraph -> ""
  Bullet -> "- "
  Title -> "# "
  Subtitle -> "## "
  Quote -> "> "
  Task -> "TODO "
  Done -> "DONE "

kindOf :: Text -> Kind
kindOf source = fromMaybe Paragraph (find matches [Bullet ..])
  where
    matches kind = prefix kind `T.isPrefixOf` source

body :: Text -> Text
body source = T.drop (T.length (prefix (kindOf source))) source

turnInto :: Kind -> Text -> Text
turnInto kind source = prefix kind <> body source

flipTask :: Text -> Text
flipTask source = turnInto (if kindOf source == Done then Task else Done) source

cycleTask :: Text -> Text
cycleTask source = case kindOf source of
  Task -> turnInto Done source
  Done -> body source
  _ -> prefix Task <> source

autoformat :: Text -> Text
autoformat source
  | Just rest <- T.stripPrefix "[] " source = prefix Task <> rest
  | Just rest <- T.stripPrefix "[ ] " source = prefix Task <> rest
  | otherwise = source

data Continuation = Continuation
  { next :: Text
  , isBare :: Bool
  }
  deriving stock (Show, Eq)

continuing :: Text -> Maybe Continuation
continuing source = case kindOf source of
  Bullet -> Just (Continuation (prefix Bullet) bare)
  Task -> Just (Continuation (prefix Task) bare)
  Done -> Just (Continuation (prefix Task) bare)
  _ -> numbered
  where
    bare = T.null (body source)

    numbered = do
      let (digits, rest) = T.breakOn ". " source
      number <- if T.all isDigit digits then readMaybe (T.unpack digits) else Nothing
      item <- T.stripPrefix ". " rest
      pure (Continuation (T.pack (show (number + 1 :: Integer)) <> ". ") (T.null item))

afterQuestion :: Text -> Int -> Int -> Bool
afterQuestion source start end = case T.stripSuffix cardTag source of
  Just question -> start == end && not (T.null question) && start >= T.length question
  Nothing -> False

cardTag :: Text
cardTag = " #card"

data Style = Bold | Formula | PageLink | Checkbox | Card
  deriving stock (Show, Eq, Enum, Bounded)

style :: Style -> Text -> Int -> Int -> (Text, Int)
style chosen source start end = case chosen of
  Bold -> wrap "**"
  Formula -> wrap "$"
  PageLink ->
    let opening = "[[" <> selected
     in (T.take start source <> opening <> T.drop end source, start + T.length opening)
  Checkbox ->
    let changed = cycleTask source
     in (changed, max 0 (end + T.length changed - T.length source))
  Card -> case T.stripSuffix cardTag source of
    Just question -> (question, min end (T.length question))
    Nothing -> (source <> cardTag, end)
  where
    selected = T.take (end - start) (T.drop start source)

    wrap mark =
      ( T.take start source <> mark <> selected <> mark <> T.drop end source
      , if start == end then start + T.length mark else end + 2 * T.length mark
      )

data Frame = Frame
  { opening :: Text
  , value :: Text
  , closing :: Text
  }
  deriving stock (Show, Eq)

frame :: Text -> Frame
frame source = fromMaybe (Frame (prefix (kindOf source)) (body source) "") (codeFrame source)

codeFrame :: Text -> Maybe Frame
codeFrame source = do
  inner <- T.stripSuffix fence =<< T.stripPrefix fence source
  let (language, rest) = T.breakOn "\n" inner
  code <- T.stripPrefix "\n" rest
  pure
    (Frame (fence <> T.strip language <> "\n") (fromMaybe code (T.stripSuffix "\n" code)) ("\n" <> fence))

isCode :: Text -> Bool
isCode = isJust . codeFrame

codeBlock :: Text -> Text
codeBlock language = fence <> language <> "\n\n" <> fence

fence :: Text
fence = "```"
