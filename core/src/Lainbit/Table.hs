module Lainbit.Table
  ( Table (..)
  , fromText
  ) where

import Control.Monad (guard)
import Data.Text (Text)
import Data.Text qualified as T

data Table = Table
  { heading :: [Text]
  , rows :: [[Text]]
  }
  deriving stock (Show, Eq)

fromText :: Text -> Maybe Table
fromText source = do
  top : marks : below <- traverse cellsOf (T.splitOn "\n" source)
  guard (all isDivider marks)
  let size = maximum (map length (top : below))
      filled cells = take size (cells <> repeat "")
  pure Table {heading = filled top, rows = map filled below}
  where
    isDivider cell = not (T.null cell) && T.all (`elem` ['-', ':']) cell

cellsOf :: Text -> Maybe [Text]
cellsOf raw = do
  inside <- T.stripPrefix "|" (T.strip raw) >>= T.stripSuffix "|"
  pure (map (T.strip . T.replace hidden "|") (T.splitOn "|" (T.replace "\\|" hidden inside)))
  where
    hidden = "\0"
