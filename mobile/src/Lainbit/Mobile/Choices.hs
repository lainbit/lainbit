module Lainbit.Mobile.Choices
  ( Mark (..)
  , choiceRow
  , choiceInk
  , choiceGround
  , isBold
  ) where

import Data.Maybe (maybeToList)
import Data.Text (Text)
import Lainbit.Mobile.Look
import Lainbit.Mobile.Tokens
import Native.View

data Mark = Untried | Marked | Correct | Mistaken | Dimmed
  deriving stock (Show, Eq)

choiceRow :: Text -> Mark -> Maybe msg -> View msg -> View msg -> View msg
choiceRow key mark pick badge content =
  row
    ( [ keyed key
      , padding 12 18 12 12
      , corner radius.bar
      , gap 14
      , fill (choiceGround mark)
      ]
        <> map onTap (maybeToList pick)
    )
    [ stack
        [ keyed "letter"
        , width 36
        , height 36
        , corner radius.control
        , fill (if isBold mark then darkInk else raised)
        ]
        [badge]
    , content
    ]

choiceGround :: Mark -> Color
choiceGround = \case
  Correct -> green.tone
  Mistaken -> danger
  Marked -> blue.tone
  _ -> panel

isBold :: Mark -> Bool
isBold = (`elem` [Marked, Correct, Mistaken])

choiceInk :: Mark -> Color
choiceInk = \case
  Untried -> foreground
  Dimmed -> muted
  _ -> darkInk
