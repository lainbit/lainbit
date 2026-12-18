module Lainbit.Rich
  ( Mark (..)
  , Piece (..)
  , pieces
  , plain
  ) where

import Control.Monad (guard)
import Data.Char (isAlpha, isDigit, isSpace)
import Data.List (sortOn)
import Data.Maybe (isJust, listToMaybe, mapMaybe)
import Data.Text (Text)
import Data.Text qualified as T

data Mark = Bold | Italic | Strike | Highlight | Blank | Web Text | Page | Code | Fence | Math
  deriving stock (Show, Eq)

data Piece = Piece
  { at :: Int
  , content :: Text
  , marks :: [Mark]
  }
  deriving stock (Show, Eq)

data Found = Found
  { start :: Int
  , size :: Int
  , inside :: Int -> [Mark] -> [Piece]
  }

pieces :: Text -> [Piece]
pieces = piecesFrom 0 []

plain :: Text -> Text
plain = foldMap content' . pieces
  where
    content' piece
      | Math `elem` piece.marks = T.filter (/= '\\') piece.content
      | otherwise = piece.content

piecesFrom :: Int -> [Mark] -> Text -> [Piece]
piecesFrom base marks source
  | T.null source = []
  | otherwise = case firstFound source of
      Nothing -> written base marks source
      Just found ->
        written base marks (T.take found.start source)
          <> found.inside base marks
          <> piecesFrom (base + found.start + found.size) marks (T.drop (found.start + found.size) source)

written :: Int -> [Mark] -> Text -> [Piece]
written base marks source
  | T.null source = []
  | otherwise = case listToMaybe (mapMaybe address ["https://", "http://"]) of
      Just (before, url)
        | not (any isWeb marks) ->
            leading before
              <> (Piece (base + T.length before) url (marks <> [Web url]) : following (T.length before + T.length url))
      _ -> [Piece base source marks]
  where
    leading before = [Piece base before marks | not (T.null before)]
    following size = written (base + size) marks (T.drop size source)
    address scheme = do
      let (before, rest) = T.breakOn scheme source
      guard (not (T.null rest) && maybe True ((== ' ') . snd) (T.unsnoc before))
      pure (before, T.takeWhile (not . isSpace) rest)

isWeb :: Mark -> Bool
isWeb = \case
  Web _ -> True
  _ -> False

firstFound :: Text -> Maybe Found
firstFound source = listToMaybe (sortOn (.start) (mapMaybe ($ source) finders))

finders :: [Text -> Maybe Found]
finders =
  [ leaf Fence "```" "```" (\_ _ -> True) withoutLanguage
  , leaf Code "`" "`" (\_ _ -> True) whole
  , leaf Math "$$" "$$" (\_ _ -> True) whole
  , leaf Math "$" "$" hugs whole
  , paired Bold "**" (closingStars 2) opensBold
  , paired Italic "*" (closingStars 1) opensItalic
  , paired Strike "~~" (closingPair "~~") opens
  , paired Highlight "==" (closingPair "==") opens
  , leaf
      Page
      "[["
      "]]"
      (\_ name -> not (T.null (T.strip name)) && not ("[[" `T.isInfixOf` name) && not (hasBreak name))
      trimmed
  , paired Blank "{{" (indexOf "}}") (\_ inner -> not ("{{" `T.isInfixOf` inner))
  , webLink
  ]

type Trim = Text -> (Int, Text)

whole, withoutLanguage, trimmed :: Trim
whole inner = (0, inner)
withoutLanguage inner = case T.breakOn "\n" inner of
  (language, rest) | Just code <- T.stripPrefix "\n" rest -> (T.length language + 1, code)
  _ -> (0, inner)
trimmed inner = (T.length (T.takeWhile isSpace inner), T.strip inner)

type Accepts = Maybe Char -> Text -> Bool

leaf :: Mark -> Text -> Text -> Accepts -> Trim -> Text -> Maybe Found
leaf mark open close accepts trim source = do
  (start, inner) <- search open (indexOf close) accepts source
  let (skipped, content) = trim inner
      inside base marks = [Piece (base + start + T.length open + skipped) content (marks <> [mark])]
  pure Found {start, size = T.length open + T.length inner + T.length close, inside}

paired :: Mark -> Text -> (Text -> Maybe Int) -> Accepts -> Text -> Maybe Found
paired mark open close accepts source = do
  (start, inner) <- search open close accepts source
  let inside base marks = piecesFrom (base + start + T.length open) (marks <> [mark]) inner
  pure Found {start, size = 2 * T.length open + T.length inner, inside}

webLink :: Text -> Maybe Found
webLink source = do
  middle <- indexOf "](http" source
  let (before, label) = T.breakOnEnd "[" (T.take middle source)
      url = T.takeWhile (/= ')') (T.drop (middle + 2) source)
      start = T.length before - 1
      end = middle + 2 + T.length url
      inside base marks = piecesFrom (base + start + 1) (marks <> [Web url]) label
  guard
    (not (T.null before) && not (T.null label) && end < T.length source && not (T.any (== ' ') url))
  pure Found {start, size = end + 1 - start, inside}

search :: Text -> (Text -> Maybe Int) -> Accepts -> Text -> Maybe (Int, Text)
search open close accepts source = from 0
  where
    from begin = do
      start <- (begin +) <$> indexOf open (T.drop begin source)
      let rest = T.drop (start + T.length open) source
          found = do
            end <- close rest
            let inner = T.take end rest
            guard (end > 0 && accepts (letterAt (start - 1) source) inner)
            pure (start, inner)
      if isJust found then found else from (start + T.length open)

closingPair :: Text -> Text -> Maybe Int
closingPair mark rest = do
  end <- indexOf mark rest
  guard (canClose end (T.length mark) rest)
  pure end

closingStars :: Int -> Text -> Maybe Int
closingStars wanted rest = next 0 False
  where
    other = 3 - wanted
    starsFrom begin = T.length (T.takeWhile (== '*') (T.drop begin rest))
    startsInner = starsFrom 0 == other
    next begin isInner = do
      end <- (begin +) <$> indexOf "*" (T.drop begin rest)
      let size = starsFrom end
          nests = wanted == 2 || isInner || canOpen end size rest
      case () of
        _
          | size == other -> next (end + size) (isInner /= nests)
          | size == wanted ->
              if isInner && startsInner || not (canClose end size rest) then Nothing else Just end
          | otherwise -> Just (if isInner then end + other else end)

canClose :: Int -> Int -> Text -> Bool
canClose end size rest = not (holds isSpace (letterAt (end - 1) rest)) || not (holds isWord (letterAt (end + size) rest))

canOpen :: Int -> Int -> Text -> Bool
canOpen end size rest = holds (not . isSpace) (letterAt (end + size) rest)

opens, opensBold, opensItalic, hugs :: Accepts
opens previous inner =
  not (startsWith isSpace inner)
    && not (hasBreak inner)
    && (not (holds isWord previous) || splitsWord)
  where
    splitsWord = holds isAlpha previous && T.length inner > 1 && startsWith isAlpha inner
opensBold _ inner = not (startsWith isSpace inner)
opensItalic previous inner =
  previous /= Just '*'
    && (not ("*" `T.isPrefixOf` inner) || "**" `T.isPrefixOf` inner)
    && opens previous inner
hugs previous inner = not (holds isWord previous) && T.strip inner == inner && not (hasBreak inner)

holds :: (Char -> Bool) -> Maybe Char -> Bool
holds = maybe False

startsWith :: (Char -> Bool) -> Text -> Bool
startsWith is = holds is . letterAt 0

letterAt :: Int -> Text -> Maybe Char
letterAt index source
  | index < 0 = Nothing
  | otherwise = fst <$> T.uncons (T.drop index source)

indexOf :: Text -> Text -> Maybe Int
indexOf needle source = case T.breakOn needle source of
  (before, rest) | not (T.null rest) -> Just (T.length before)
  _ -> Nothing

isWord :: Char -> Bool
isWord letter = isAlpha letter || isDigit letter

hasBreak :: Text -> Bool
hasBreak = T.any (== '\n')
