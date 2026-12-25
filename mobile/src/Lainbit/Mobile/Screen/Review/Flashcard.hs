module Lainbit.Mobile.Screen.Review.Flashcard
  ( flashcard
  , source
  , visiting
  , filledFront
  ) where

import Data.Maybe (listToMaybe)
import Data.Text (Text)
import Data.Text qualified as T
import Lainbit.Flashcard (hidden)
import Lainbit.Mobile.Look
import Lainbit.Mobile.Model
import Lainbit.Mobile.Session (Prompt (..), pageOf)
import Lainbit.Mobile.Tokens
import Lainbit.Notes (Card (..))
import Lainbit.Outline (Block (..))
import Native.View

filledFront :: Card -> Maybe Block
filledFront card
  | hidden `T.isInfixOf` card.front = listToMaybe card.back
  | otherwise = Nothing

flashcard :: Tone -> Maybe Text -> Bool -> [View Msg] -> View Msg
flashcard hue picture compact content =
  stack
    [keyed "flashcard", wide, corner 30, fill hue.ground]
    ( [ stack
          [keyed "land", wide, height strip]
          [ image
              [ keyed "scene"
              , wide
              , tall
              , land 420 146
              ]
              ("scenery/" <> hue.scene <> "-small.webp")
          , column
              [ keyed "fade"
              , wide
              , height (strip * 0.28)
              , place Start End
              , fade (clear hue.ground) hue.ground
              ]
              []
          ]
      ]
        <> [ image
               ( [ keyed "art"
                 , contain
                 , place End Start
                 ]
                   <> artBox
               )
               shown
           | Just shown <- [picture]
           ]
        <> [column [keyed "floor", width 1, height 360] [] | not compact]
        <> [column ([keyed "words", wide, place Start End] <> room) content]
    )
  where
    (strip, artBox, room)
      | compact = (120, [width 116, height 96, margin 12 24 0 0], [padding 118 22 22 22])
      | otherwise = (210, [width 190, height 164, margin 20 24 0 0], [padding 216 24 26 24])

source :: Prompt -> Text -> View Msg
source prompt name =
  row
    ( [ keyed "source"
      , hug
      , padding 5 12 5 9
      , corner radius.card
      , gap 6
      , fill (faded paper 0.12)
      ]
        <> visiting prompt
    )
    [ icon "page" 16 (faded paper 0.85) [keyed "icon"]
    , label ([keyed "name", ink (faded paper 0.85), single] <> captionText) name
    ]

visiting :: Prompt -> [Attr Msg]
visiting = \case
  Locate _ -> [onTap (Go (Vestibular Anatomy))]
  prompt -> [onTap (Open (pageOf prompt))]
