module Lainbit.Mobile.Screen.Review
  ( review
  ) where

import Data.List (nub)
import Data.Maybe (isJust)
import Data.Text qualified as T
import Lainbit.Format qualified as Format
import Lainbit.Mobile.Look
import Lainbit.Mobile.Model
import Lainbit.Mobile.Pieces (lookOf, plainly)
import Lainbit.Mobile.Rich (frontRuns)
import Lainbit.Mobile.Screen.Review.Answer (answer)
import Lainbit.Mobile.Screen.Review.Deck (deckChoice)
import Lainbit.Mobile.Screen.Review.Finished (finished, undoButton)
import Lainbit.Mobile.Screen.Review.Flashcard
import Lainbit.Mobile.Screen.Review.Options (optionList)
import Lainbit.Mobile.Session
import Lainbit.Mobile.Tokens
import Lainbit.Notes (Card (..))
import Lainbit.Outline (Block (..))
import Native.View

review :: Model -> View Msg
review model =
  column
    [keyed "review", padding 8 20 0 20]
    (maybe (finished model) (asking model) (facing model.session))

asking :: Model -> Card -> [View Msg]
asking model card =
  [progressBar model.session]
    <> [ row
           [keyed "tools", height 40, margin (-14) 0 14 0]
           ( [deckChoice model | choosable]
               <> [column [keyed "space", grow] []]
               <> [undoButton muted | undoable]
           )
       | choosable || undoable
       ]
    <> [ flashcard
           hue
           picture
           (shown || isJust card.options)
           [ source card
           , rich
               ( [ keyed "front"
                 , balance
                 , ink paper
                 , margin 10 0 0 0
                 ]
                   <> if T.length (plainly front) > 90 then small else large
               )
               (frontRuns hue.tone front)
           ]
       ]
    <> [optionList model.session hue.tone options | Just options <- [card.options]]
    <> [if shown then answer model card else maybe showAnswer (const floorSpace) card.options]
  where
    choosable = isJust model.session.only || length (nub (map (.page) model.session.queue)) > 1
    undoable = not (null model.session.past)
    shown = model.session.revealed
    (hue, picture) = lookOf model card.page
    front = Format.body (if shown then maybe card.front (.text) (filledFront card) else card.front)
    floorSpace = column [keyed "end", height 112] []
    large = [leading 30.8, tracking (-0.025)] <> display 700 28
    small = [leading 27.5, tracking (-0.01)] <> display 700 22
    showAnswer =
      button
        ( [ keyed "show"
          , margin 16 0 112 0
          , pad 18
          , corner 22
          , fill accent
          , ink darkInk
          , onTap ShowAnswer
          ]
            <> body 600 18
        )
        "Mostrar resposta"

progressBar :: Session -> View Msg
progressBar session =
  row
    [keyed ("progress-" <> number (length session.past)), gap 14, margin 0 0 28 0, reveal]
    [ row
        [keyed "track", grow, height 10, corner 5, fill raised]
        [ column [keyed "done", stretch portion, height 10, corner 5, fill accent] []
        , column [keyed "left", stretch (1 - portion), height 10] []
        ]
    , label
        ( [ keyed "count"
          , ink muted
          , single
          ]
            <> captionText
        )
        (number (min total (done + 1)) <> " de " <> number total)
    ]
  where
    done = remembered session
    total = done + length (selected session)
    portion = fromIntegral done / fromIntegral (max 1 total)
