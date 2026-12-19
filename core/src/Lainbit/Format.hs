module Lainbit.Format
  ( Kind (..)
  , prefix
  , kindOf
  , isItem
  , isSameKind
  , body
  , turnInto
  , flipTask
  , cycleTask
  , autoformat
  , Continuation (..)
  , continuing
  , afterQuestion
  , tagged
  , Style (..)
  , style
  , Frame (..)
  , frame
  , codeFrame
  , isCode
  , isWidget
  , codeBlock
  ) where

import Control.Applicative ((<|>))
import Control.Monad (guard)
import Data.Char (isDigit)
import Data.List (find)
import Data.Maybe (fromMaybe, isJust, listToMaybe, mapMaybe)
import Data.Text (Text)
import Data.Text qualified as T
import Lainbit.Moment qualified as Moment
import Lainbit.Picture qualified as Picture
import Text.Read (readMaybe)

data Kind
  = Paragraph
  | Bullet
  | Number Text
  | Toggle
  | Title
  | Subtitle
  | Heading
  | Quote
  | Callout
  | Task
  | Done
  | Timed Text
  deriving stock (Show, Eq)

prefix :: Kind -> Text
prefix = \case
  Paragraph -> ""
  Bullet -> "- "
  Number digits -> digits <> ". "
  Toggle -> "+ "
  Title -> "# "
  Subtitle -> "## "
  Heading -> "### "
  Quote -> "> "
  Callout -> "> [!note] "
  Task -> "TODO "
  Done -> "DONE "
  Timed marker -> marker

kindOf :: Text -> Kind
kindOf source =
  fromMaybe
    Paragraph
    ( find matches [Bullet, Toggle, Title, Subtitle, Heading, Callout, Quote, Task, Done]
        <|> numbered
        <|> timed
    )
  where
    matches kind = prefix kind `T.isPrefixOf` source
    numbered = do
      let (digits, rest) = T.span isDigit source
      guard (not (T.null digits) && T.length digits < 4 && ". " `T.isPrefixOf` rest)
      pure (Number digits)
    timed = Timed . fst <$> Moment.leading source

isItem :: Kind -> Bool
isItem = \case
  Bullet -> True
  Number _ -> True
  Toggle -> True
  Task -> True
  Done -> True
  _ -> False

isSameKind :: Kind -> Kind -> Bool
isSameKind (Number _) (Number _) = True
isSameKind (Timed _) (Timed _) = True
isSameKind one other = one == other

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
autoformat source = fromMaybe source (listToMaybe (mapMaybe translate shorthands))
  where
    translate (typed, kind) = (prefix kind <>) <$> T.stripPrefix typed source
    shorthands =
      [ ("[] ", Task)
      , ("[ ] ", Task)
      , ("[x] ", Done)
      , ("- [] ", Task)
      , ("- [ ] ", Task)
      , ("- [x] ", Done)
      , ("* ", Bullet)
      , ("1) ", Number "1")
      , ("\" ", Quote)
      , (">> ", Toggle)
      , ("! ", Callout)
      ]

data Continuation = Continuation
  { next :: Text
  , isBare :: Bool
  }
  deriving stock (Show, Eq)

continuing :: Text -> Maybe Continuation
continuing source = case kindOf source of
  Bullet -> following Bullet
  Toggle -> following Toggle
  Task -> following Task
  Done -> following Task
  Number digits ->
    following (Number (maybe digits (T.pack . show . (+ 1)) (readMaybe (T.unpack digits) :: Maybe Int)))
  _ -> Nothing
  where
    following kind = Just (Continuation (prefix kind) (T.null (body source)))

afterQuestion :: Text -> Int -> Int -> Bool
afterQuestion source start end = case T.stripSuffix cardTag source of
  Just question -> start == end && not (T.null question) && start >= T.length question
  Nothing -> False

cardTag :: Text
cardTag = " #card"

tagged :: Text -> Text
tagged source
  | "#card" `T.isInfixOf` source = source
  | otherwise = T.stripEnd source <> cardTag

data Style = Bold | Formula | PageLink | Checkbox | Card | Blank
  deriving stock (Show, Eq, Enum, Bounded)

style :: Style -> Text -> Int -> Int -> (Text, Int)
style chosen source start end = case chosen of
  Bold -> wrap "**" "**"
  Formula -> wrap "$" "$"
  Blank -> let (text, caret) = wrap "{{" "}}" in (tagged text, caret)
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

    wrap before after =
      ( T.take start source <> before <> selected <> after <> T.drop end source
      , if start == end then start + T.length before else end + T.length before + T.length after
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

isWidget :: Text -> Bool
isWidget source = isCode source || isJust (Picture.fromText source)

codeBlock :: Text -> Text
codeBlock language = fence <> language <> "\n\n" <> fence

fence :: Text
fence = "```"
