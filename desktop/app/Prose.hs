module Prose
  ( Ink (..)
  , face
  , inkOf
  , codeInk
  , small
  , proseRuns
  , composed
  , measure
  , fitted
  , lineHeight
  , drawRows
  ) where

import Control.Monad (forM_)
import Data.Text (Text)
import Data.Text qualified as T
import Lainbit.Entry (Entry (..))
import Lainbit.Format (Kind (..))
import Lainbit.Markup (Token (..))
import Lainbit.Notes (PageName)
import Lainbit.Wrap (Measure, Piece (..), Row (..))
import Look qualified
import NanoUI
  ( AlignX (AlignStart)
  , AlignY (AlignMiddle)
  , CanvasM
  , Color
  , Composition (..)
  , FontStyle (..)
  , FontVariant (..)
  , FontWeight (..)
  , NanoUI
  , Rect (Rect)
  , TextDecoration (..)
  , TextEllipsis (EllipsisEnd)
  , TextFont (..)
  , V2 (V2)
  , drawRoundedRect
  , drawTextWith
  , lineWidthUi
  , resolveFontUi
  , truncateTextWithUi
  , withAlpha
  )

data Ink = Ink
  { font :: TextFont
  , color :: Color
  , ground :: Maybe Color
  , target :: Maybe PageName
  }
  deriving stock (Show, Eq)

face :: Float -> FontWeight -> Color -> Ink
face size weight = plain size weight DecorationNone

inkOf :: Kind -> Ink
inkOf = \case
  Title -> plain 30 WeightBold DecorationNone Look.text
  Subtitle -> plain 23 WeightSemiBold DecorationNone Look.text
  Heading -> plain 20 WeightSemiBold DecorationNone Look.text
  Quote -> plain 18 WeightNormal DecorationNone Look.muted
  Done -> plain 18 WeightNormal DecorationStrikethrough Look.muted
  _ -> plain 18 WeightNormal DecorationNone Look.text

plain :: Float -> FontWeight -> TextDecoration -> Color -> Ink
plain size weight decoration color =
  Ink (TextFont size FontRegular weight FontStyleNormal decoration False) color Nothing Nothing

codeInk :: Ink
codeInk = mono 15 (inkOf Paragraph)

small :: TextFont
small = TextFont 13 FontMono WeightNormal FontStyleNormal DecorationNone False

mono :: Float -> Ink -> Ink
mono size base =
  Ink
    (TextFont size FontMono WeightNormal FontStyleNormal DecorationNone False)
    base.color
    Nothing
    Nothing

lineHeight :: Ink -> Float
lineHeight base = fromIntegral (round (size * stretch) :: Int)
  where
    size = base.font.textFontSize
    stretch
      | size >= 36 = 1.08
      | size >= 19 = 1.35
      | otherwise = 1.55

proseRuns :: Color -> Ink -> [Token] -> [(Ink, Text)]
proseRuns tone base = map $ \case
  Plain source -> (base, source)
  Strong source -> (reweighted WeightBold, source)
  InlineCode source -> (snippet, source)
  CodeBlock source -> (snippet, source)
  Math source -> (formula, source)
  MathBlock source -> (formula, source)
  PageLink name -> (Ink base.font tone Nothing (Just name), name)
  where
    size = base.font.textFontSize
    snippet = Ink (mono (size * 0.88) base).font base.color (Just (withAlpha Look.text 0.09)) Nothing
    formula = Ink (mono (size * 0.94) base).font tone Nothing Nothing
    reweighted weight =
      Ink
        (TextFont size FontRegular weight FontStyleNormal base.font.textFontDecoration False)
        base.color
        Nothing
        Nothing

composed :: Ink -> Entry -> Maybe Composition -> ([(Ink, Text)], Int)
composed base entry preedit = case preedit of
  Just pending
    | not (T.null pending.compositionText) ->
        ( [(base, before), (underlined, pending.compositionText), (base, after)]
        , entry.caret + pending.compositionCursor
        )
  _ -> ([(base, entry.text)], entry.caret)
  where
    (before, after) = T.splitAt entry.caret entry.text
    font = base.font
    underlined =
      Ink
        ( TextFont
            font.textFontSize
            font.textFontVariant
            font.textFontWeight
            font.textFontStyle
            DecorationUnderline
            False
        )
        base.color
        Nothing
        Nothing

measure :: Measure NanoUI Ink
measure with source
  | T.null source = pure 0
  | otherwise = do
      metrics <-
        resolveFontUi font.textFontSize font.textFontWeight font.textFontStyle font.textFontVariant
      lineWidthUi metrics source
  where
    font = with.font

fitted :: Ink -> Float -> Text -> NanoUI Text
fitted with width source = do
  metrics <-
    resolveFontUi font.textFontSize font.textFontWeight font.textFontStyle font.textFontVariant
  truncateTextWithUi EllipsisEnd metrics width source
  where
    font = with.font

drawRows :: V2 -> Float -> [Row Ink] -> CanvasM ()
drawRows (V2 x y) height rows =
  forM_ (zip [0 :: Int ..] rows) $ \(index, row) -> do
    let top = y + fromIntegral index * height
        middle = top + height / 2
    forM_ row.pieces $ \piece -> do
      forM_ piece.mark.ground $
        drawRoundedRect (Rect (x + piece.left - 3) (top + 3) (piece.width + 6) (height - 6)) 5
      drawTextWith
        piece.mark.font
        (V2 (x + piece.left) middle)
        AlignStart
        AlignMiddle
        piece.text
        piece.mark.color
