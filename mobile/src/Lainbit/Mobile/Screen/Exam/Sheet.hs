module Lainbit.Mobile.Screen.Exam.Sheet
  ( Sheeted (..)
  , sheetOf
  , passages
  , written
  , optionBody
  , placeOf
  , white
  ) where

import Data.Char (isAlphaNum)
import Data.Maybe (isNothing, maybeToList)
import Data.Text (Text)
import Data.Text qualified as T
import Lainbit.Mobile.Choices
import Lainbit.Mobile.Look hiding (Piece (..))
import Lainbit.Mobile.Rich (runs)
import Lainbit.Mobile.Tokens
import Lainbit.Questions
import Native.Runtime (Window (..))
import Native.View

data Sheeted msg = Sheeted
  { window :: Window
  , hue :: Tone
  , question :: Question
  , isFresh :: Bool
  , markOf :: Int -> Mark
  , pick :: Maybe (Int -> msg)
  , below :: [View msg]
  }

sheetOf :: Sheeted msg -> View msg
sheetOf sheet =
  column
    [keyed ("question-" <> question.code), gap 14]
    ( label
        ([keyed "origin", ink (legible hue.tone)] <> body 700 14 <> [reveal | sheet.isFresh])
        (originOf question)
        : passages room hue "support" question.support
          <> [written hue "statement" (body 600 17 <> [leading 27.2]) question.statement]
          <> passages room hue "below" question.below
          <> [column [keyed "options", gap 8, margin 4 0 0 0] (zipWith option [0 ..] question.options)]
          <> sheet.below
    )
  where
    question = sheet.question
    hue = sheet.hue
    room = sheet.window.across - 40
    option index one =
      choiceRow
        (letterOf index)
        mark
        (($ index) <$> sheet.pick)
        (label ([keyed "name", place Middle Middle, ink letterInk] <> body 700 16) (letterOf index))
        (optionBody (room - 80) hue mark one)
      where
        mark = sheet.markOf index
        letterInk = if isBold mark then white else choiceInk mark

written :: Tone -> Text -> [Attr msg] -> Text -> View msg
written hue name style content = rich ([keyed name, ink foreground] <> style) (runs "body" hue.tone content)

passages :: Double -> Tone -> Text -> [Piece] -> [View msg]
passages room hue name = zipWith (passage . ((name <> "-") <>) . number) [0 ..]
  where
    passage key = \case
      Passage content -> written hue key (body 400 17 <> [leading 27.2]) content
      Heading content -> written hue key (body 700 17 <> [leading 27.2]) content
      Credit content -> label ([keyed key, wide, ink muted, rightward] <> body 400 13 <> [leading 18.9]) content
      Drawing figure -> drawn key room 6 12 [place Middle Start, margin 2 0 2 0] figure

optionBody :: Double -> Tone -> Mark -> Option -> View msg
optionBody room hue mark one =
  column
    [keyed "body", grow, gap 8]
    ( [ rich
          ([keyed "text", ink (choiceInk mark)] <> body 500 16 <> [leading 22.4])
          (runs "body" hue.tone one.content)
      | T.any isAlphaNum one.content || isNothing one.figure
      ]
        <> [drawn "figure" room 4 8 [] figure | figure <- maybeToList one.figure]
    )

originOf :: Question -> Text
originOf question =
  placeOf question
    <> (if question.exam == minBound then ", caderno " else ", prova ")
    <> question.booklet

placeOf :: Question -> Text
placeOf question =
  sourceName question
    <> " "
    <> number question.year
    <> ", questão "
    <> number question.number
    <> foldMap (\case English -> ", inglês"; Spanish -> ", espanhol") question.language

white :: Color
white = rgb 0xffffff

drawn :: Text -> Double -> Double -> Double -> [Attr msg] -> Figure -> View msg
drawn name room inset rounding attrs figure =
  sketch
    ( [ keyed name
      , width (across + 2 * inset)
      , height (across * natural.down / natural.across + 2 * inset)
      , pad inset
      , corner rounding
      , fill white
      , contain
      ]
        <> attrs
    )
    ("questions/" <> figure.image)
  where
    natural =
      Window
        { across = fromIntegral (max 1 figure.width) * 2 / 3
        , down = fromIntegral figure.height * 2 / 3
        }
    across = min natural.across (room - 2 * inset)
