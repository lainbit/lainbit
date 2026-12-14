module Lainbit.Wrap
  ( Measure
  , Piece (..)
  , Row (..)
  , wrap
  , rowOf
  , edgeOf
  , offsetAt
  , vertical
  ) where

import Control.Monad (foldM)
import Data.Char (isSpace)
import Data.List (findIndex)
import Data.Maybe (fromMaybe, listToMaybe)
import Data.Text (Text)
import Data.Text qualified as T

type Measure m a = a -> Text -> m Float

data Piece a = Piece
  { mark :: a
  , text :: Text
  , from :: Int
  , left :: Float
  , width :: Float
  }
  deriving stock (Show, Eq)

data Row a = Row
  { start :: Int
  , stop :: Int
  , pieces :: [Piece a]
  }
  deriving stock (Show, Eq)

data Chunk a = Word a Text Int | Break Int

data Building a = Building
  { above :: [(Int, [Piece a])]
  , begin :: Int
  , current :: [Piece a]
  , edge :: Float
  }

wrap :: Monad m => Measure m a -> Float -> [(a, Text)] -> m [Row a]
wrap measure limit runs = finish <$> foldM place (Building [] 0 [] 0) (chunks 0 runs)
  where
    total = sum (map (T.length . snd) runs)

    finish (Building closed begin current _) =
      let rows = reverse ((begin, reverse current) : closed)
          stops = map (subtract 1 . fst) (drop 1 rows) <> [total]
       in [Row first end found | ((first, found), end) <- zip rows stops]

    place built = \case
      Break at -> pure (opened (at + 1) built)
      Word mark source at -> do
        let solid = T.dropWhileEnd isSpace source
        solidWidth <- measure mark solid
        fullWidth <- if T.length solid == T.length source then pure solidWidth else measure mark source
        let piece = (mark, source, at, fullWidth)
        if built.edge + solidWidth <= limit
          then pure (added piece built)
          else
            if solidWidth <= limit
              then pure (added piece (opened at built))
              else broken (if null built.current then built else opened at built) mark source at

    broken built mark source at = do
      fitting <- longest measure mark limit (T.dropWhileEnd isSpace source)
      let (piece, rest) = T.splitAt (max 1 fitting) source
          next = at + T.length piece
      pieceWidth <- measure mark piece
      let filled = added (mark, piece, at, pieceWidth) built
      if T.null rest then pure filled else place (opened next filled) (Word mark rest next)

opened :: Int -> Building a -> Building a
opened at built = Building ((built.begin, reverse built.current) : built.above) at [] 0

added :: (a, Text, Int, Float) -> Building a -> Building a
added (mark, source, at, width) built =
  Building
    built.above
    built.begin
    (Piece mark source at built.edge width : built.current)
    (built.edge + width)

chunks :: Int -> [(a, Text)] -> [Chunk a]
chunks _ [] = []
chunks at ((mark, source) : rest) = go at source <> chunks (at + T.length source) rest
  where
    go offset remaining = case T.uncons remaining of
      Nothing -> []
      Just ('\n', more) -> Break offset : go (offset + 1) more
      Just _ ->
        let (solid, afterSolid) = T.break isSpace remaining
            spaces = T.takeWhile (\c -> isSpace c && c /= '\n') afterSolid
            word = solid <> spaces
         in Word mark word offset : go (offset + T.length word) (T.drop (T.length word) remaining)

longest :: Monad m => Measure m a -> a -> Float -> Text -> m Int
longest measure mark limit source = search 0 (T.length source)
  where
    search low high
      | low >= high = pure low
      | otherwise = do
          let middle = (low + high + 1) `div` 2
          width <- measure mark (T.take middle source)
          if width <= limit then search middle high else search low (middle - 1)

rowOf :: [Row a] -> Int -> Int
rowOf rows offset = fromMaybe (max 0 (length rows - 1)) (findIndex ((>= offset) . (.stop)) rows)

edgeOf :: Monad m => Measure m a -> Row a -> Int -> m Float
edgeOf measure row offset = case listToMaybe (reverse (filter ((<= offset) . (.from)) row.pieces)) of
  Nothing -> pure 0
  Just piece
    | offset >= piece.from + T.length piece.text -> pure (piece.left + piece.width)
    | otherwise -> (piece.left +) <$> measure piece.mark (T.take (offset - piece.from) piece.text)

offsetAt :: Monad m => Measure m a -> Row a -> Float -> m Int
offsetAt measure row x = case listToMaybe (reverse (filter ((<= x) . (.left)) row.pieces)) of
  Nothing -> pure row.start
  Just piece -> do
    let inside = x - piece.left
    before <- longest measure piece.mark inside piece.text
    low <- measure piece.mark (T.take before piece.text)
    high <- measure piece.mark (T.take (before + 1) piece.text)
    let nearest = if high - inside < inside - low then before + 1 else before
    pure (min row.stop (piece.from + min (T.length piece.text) nearest))

vertical :: Monad m => Measure m a -> [Row a] -> Int -> Float -> Int -> m (Maybe Int)
vertical measure rows delta x offset
  | index < 0 = pure Nothing
  | otherwise = traverse (\row -> offsetAt measure row x) (listToMaybe (drop index rows))
  where
    index = rowOf rows offset + delta
