module Lainbit.Outline
  ( Block (..)
  , parse
  , render
  , normalize
  , pageLinks
  , renameLinks
  , pageProperties
  , withoutProperties
  , Flashcard (..)
  , flashcards
  ) where

import Data.Aeson (FromJSON, ToJSON)
import Data.List (foldl', mapAccumL)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe, isNothing)
import Data.Text (Text)
import Data.Text qualified as T
import GHC.Generics (Generic)
import Lainbit.Properties (Properties)
import Lainbit.Properties qualified as Properties

data Block = Block
  { indent :: Int
  , text :: Text
  }
  deriving stock (Show, Eq, Generic)
  deriving anyclass (ToJSON, FromJSON)

normalize :: [Block] -> [Block]
normalize = snd . mapAccumL step []
  where
    step :: [Int] -> Block -> ([Int], Block)
    step open b =
      let ancestors = dropWhile (>= b.indent) open
       in (b.indent : ancestors, Block {indent = length ancestors, text = b.text})

render :: [Block] -> Text
render = T.concat . map renderBlock
  where
    renderBlock b =
      let pad = T.replicate (2 * b.indent) " "
       in case T.splitOn "\n" b.text of
            [] -> pad <> "- \n"
            firstLine : rest ->
              T.concat $
                (pad <> "- " <> firstLine <> "\n")
                  : [pad <> "  " <> escape l <> "\n" | l <- rest]

parse :: Text -> [Block]
parse source = normalize (finish (foldl' step ([], Nothing) sourceLines))
  where
    clean = T.filter (/= '\r') source
    sourceLines
      | T.null clean = []
      | otherwise = T.splitOn "\n" (fromMaybe clean (T.stripSuffix "\n" clean))

    step (done, open) line =
      case (bullet line, open) of
        (Just (level, content), _) -> (close open done, Just (level, [content]))
        (Nothing, Just (level, ls)) ->
          (done, Just (level, unescape (dropColumns (2 * level + 2) line) : ls))
        (Nothing, Nothing)
          | T.null (T.strip line) -> (done, Nothing)
          | otherwise -> (done, Just (0, [T.strip line]))

    finish (done, open) = reverse (close open done)

    close Nothing done = done
    close (Just (level, ls)) done =
      Block {indent = level, text = T.intercalate "\n" (reverse ls)} : done

bullet :: Text -> Maybe (Int, Text)
bullet line
  | body == "-" = Just (level, "")
  | otherwise = (level,) <$> T.stripPrefix "- " body
  where
    (leading, body) = T.span isIndent line
    level = T.foldl' (\n c -> n + columns c) 0 leading `div` 2

isIndent :: Char -> Bool
isIndent c = c == ' ' || c == '\t'

columns :: Char -> Int
columns c = if c == '\t' then 2 else 1

dropColumns :: Int -> Text -> Text
dropColumns n line
  | n <= 0 = line
  | otherwise = case T.uncons line of
      Just (c, rest) | isIndent c -> dropColumns (n - columns c) rest
      _ -> line

escape :: Text -> Text
escape line
  | looksLikeBullet body = leading <> "\\" <> body
  | otherwise = line
  where
    (leading, body) = T.span isIndent line

unescape :: Text -> Text
unescape line = case T.stripPrefix "\\" body of
  Just rest | looksLikeBullet rest -> leading <> rest
  _ -> line
  where
    (leading, body) = T.span isIndent line

looksLikeBullet :: Text -> Bool
looksLikeBullet body = rest == "-" || "- " `T.isPrefixOf` rest
  where
    rest = T.dropWhile (== '\\') body

pageLinks :: Text -> [Text]
pageLinks source =
  case T.breakOn "[[" source of
    (_, "") -> []
    (_, found) ->
      case T.breakOn "]]" (T.drop 2 found) of
        (_, "") -> []
        (name, rest) -> [T.strip name | not (T.null (T.strip name))] <> pageLinks (T.drop 2 rest)

renameLinks :: (Text -> Bool) -> Text -> Text -> Text
renameLinks matches new source =
  case T.breakOn "[[" source of
    (_, "") -> source
    (before, found) ->
      case T.breakOn "]]" (T.drop 2 found) of
        (_, "") -> source
        (name, rest) ->
          let target = if matches name then new else name
           in before <> "[[" <> target <> "]]" <> renameLinks matches new (T.drop 2 rest)

pageProperties :: [Block] -> Properties
pageProperties = \case
  b : _ -> fromMaybe Map.empty (Properties.fromText b.text)
  [] -> Map.empty

withoutProperties :: Text -> Text
withoutProperties = T.intercalate "\n" . filter (isNothing . Properties.property) . T.splitOn "\n"

data Flashcard = Flashcard
  { front :: Text
  , back :: [Block]
  }
  deriving stock (Show, Eq)

flashcards :: [Block] -> [Flashcard]
flashcards [] = []
flashcards (b : rest)
  | isCard && not (null children) =
      Flashcard {front = question, back = normalize children} : flashcards rest
  | otherwise = flashcards rest
  where
    isCard = "#card" `elem` T.words b.text
    question = T.strip (T.replace "#card" "" (withoutProperties b.text))
    children =
      [ Block {indent = c.indent - b.indent - 1, text = withoutProperties c.text}
      | c <- takeWhile (\c -> c.indent > b.indent) rest
      ]
