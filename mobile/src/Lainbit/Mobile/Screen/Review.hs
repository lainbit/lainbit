module Lainbit.Mobile.Screen.Review
  ( review
  ) where

import Data.List (nub)
import Data.Maybe (isJust)
import Data.Text qualified as T
import Lainbit.Calendar (titleOf)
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
import Lainbit.Organs (Spot (nudge, question))
import Lainbit.Outline (Block (..))
import Lainbit.Roadmap (Topic (..))
import Native.View

review :: Model -> View Msg
review model =
  column
    [keyed "review", padding 8 20 0 20]
    (maybe (finished model) (asking model) (facing model.session))

asking :: Model -> Prompt -> [View Msg]
asking model prompt =
  [progressBar model.session]
    <> [ row
           [keyed "tools", height 40, margin (-14) 0 14 0]
           ( [deckChoice model | choosable]
               <> [column [keyed "space", grow] []]
               <> [undoButton muted | undoable]
           )
       | choosable || undoable
       ]
    <> [flashcard hue picture (shown || isJust options) (asked hue shown prompt)]
    <> [optionList model.session hue.tone found | Just found <- [options]]
    <> [if shown then answer model prompt else maybe showAnswer (const floorSpace) options]
  where
    choosable = isJust model.session.only || length (nub (map pageOf model.session.queue)) > 1
    undoable = not (null model.session.past)
    shown = model.session.revealed
    options = optionsOf prompt
    (hue, picture) = case prompt of
      Locate _ -> (lime, Just "art/Biology.webp")
      _ -> lookOf model (pageOf prompt)
    floorSpace = column [keyed "end", height 112] []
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
        ( case prompt of
            Flash _ -> "Mostrar resposta"
            Recollect _ -> "Já tentei, conferir"
            Locate _ -> "Mostrar resposta"
        )

asked :: Tone -> Bool -> Prompt -> [View Msg]
asked hue shown prompt = case prompt of
  Flash card ->
    let front = Format.body (if shown then maybe card.front (.text) (filledFront card) else card.front)
        isLong = T.length (plainly front) > 90
     in [ source prompt (titleOf card.page)
        , rich
            ([keyed "front", balance, ink paper, margin 10 0 0 0] <> if isLong then small else large)
            (frontRuns hue.tone front)
        ]
  Recollect topic ->
    [ source prompt "Assunto terminado"
    , label ([keyed "front", balance, ink paper, margin 10 0 0 0] <> large) topic.title
    , label
        ([keyed "aloud", ink paper] <> body 400 18 <> [leading 27.9])
        "Explique cada ponto em voz alta, sem olhar."
    , column
        [keyed "goals", margin 18 0 0 0, padding 0 0 0 20, gap 6]
        [label ([keyed goal, ink paper] <> body 600 18 <> [leading 25.2]) goal | goal <- topic.goals]
    ]
  Locate spot ->
    [ source prompt "Corpo humano"
    , label ([keyed "front", balance, ink paper, margin 10 0 0 0] <> large) spot.question
    ]
      <> [ label ([keyed "aloud", ink paper] <> body 400 18 <> [leading 27.9]) nudge
         | Just nudge <- [spot.nudge]
         ]
  where
    large = [leading 30.8, tracking (-0.025)] <> display 700 28
    small = [leading 27.5, tracking (-0.01)] <> display 700 22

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
