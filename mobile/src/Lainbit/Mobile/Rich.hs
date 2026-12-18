module Lainbit.Mobile.Rich
  ( runs
  , frontRuns
  , formula
  , shownOf
  , Touch (..)
  , touched
  ) where

import Data.Char (isAlpha)
import Data.Function (on)
import Data.Text (Text)
import Data.Text qualified as T
import Lainbit.Formula (readable)
import Lainbit.Mobile.Look
import Lainbit.Mobile.Tokens
import Lainbit.Notes (PageName)
import Lainbit.Rich (Mark (..), pieces)
import Lainbit.Rich qualified as Rich
import Native.View hiding (Bold)

data Touch = At Int | On PageName | Out Text
  deriving stock (Show, Eq)

touched :: Text -> Int -> Touch
touched source = go (pieces source)
  where
    go found offset = case found of
      [] -> At (T.length source)
      piece : rest
        | offset >= taken -> go rest (offset - taken)
        | otherwise -> reached piece offset
        where
          taken = T.length (shownOf piece)
    reached :: Rich.Piece -> Int -> Touch
    reached piece offset
      | Page `elem` piece.marks = On piece.content
      | url : _ <- [url | Web url <- piece.marks] = Out url
      | Math `elem` piece.marks = At (piece.at + T.length piece.content)
      | otherwise = At (piece.at + offset)

shownOf :: Rich.Piece -> Text
shownOf piece
  | Math `elem` piece.marks = readable piece.content
  | otherwise = piece.content

runs :: Text -> Color -> Text -> [Run]
runs = runsWith (backed (faded accent 0.26))

frontRuns :: Color -> Text -> [Run]
frontRuns = runsWith (\answer -> (backed green.tone answer) {color = Just darkInk}) "display"

runsWith :: (Run -> Run) -> Text -> Color -> Text -> [Run]
runsWith answered family links = concatMap run . pieces
  where
    run piece
      | Math `elem` piece.marks = formula piece.content
      | otherwise = [plainRun piece]
    plainRun piece = foldl' marked (bare (shownOf piece)) piece.marks
    marked :: Run -> Mark -> Run
    marked drawn = \case
      Bold -> drawn {typeface = Just (family, if family == "display" then 800 else 650)}
      Italic -> drawn {slanted = True}
      Strike -> drawn {crossed = True}
      Highlight -> backed (faded yellow.tone 0.34) drawn
      Blank
        | drawn.content == "?" -> backed (faded foreground 0.12) drawn {content = "   ?   "}
        | otherwise -> answered drawn
      Web _ -> drawn {color = Just (legible links)}
      Page -> drawn {color = Just (legible links)}
      Code -> code drawn
      Fence -> code drawn
      Math -> drawn
    code drawn = backed raised drawn {typeface = Just ("mono", 400), scale = 0.9}

formula :: Text -> [Run]
formula = map run . T.groupBy ((==) `on` isAlpha) . readable
  where
    run content = (bare content) {typeface = Just (familyOf content, 400), scale = 1.21}
    familyOf content
      | T.any isAlpha content = "math-letters"
      | otherwise = "math"
