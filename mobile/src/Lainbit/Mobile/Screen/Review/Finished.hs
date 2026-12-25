module Lainbit.Mobile.Screen.Review.Finished
  ( finished
  , undoButton
  ) where

import Data.Function (on)
import Data.List (nubBy)
import Data.Map.Strict qualified as Map
import Data.Time.Calendar (addDays)
import Lainbit.Calendar (titleOf)
import Lainbit.Curriculum (curriculum)
import Lainbit.Exam qualified as Exam
import Lainbit.Format qualified as Format
import Lainbit.Mobile.Look
import Lainbit.Mobile.Model
import Lainbit.Mobile.Rich (runs)
import Lainbit.Mobile.Screen.Copies (reviewReminder)
import Lainbit.Mobile.Screen.Review.Flashcard
import Lainbit.Mobile.Screen.Review.Grade (GradeLook (..), gradeLook)
import Lainbit.Mobile.Session
import Lainbit.Mobile.Tokens
import Lainbit.Notes (Card (..), allCards)
import Lainbit.Progress (Progress (..))
import Lainbit.Roadmap (Topic (..))
import Lainbit.Srs (CardState (..), Grade (..))
import Lainbit.Study qualified as Study
import Native.View

undoButton :: Color -> View Msg
undoButton color =
  row
    [keyed "undo", hug, padding 8 10 8 10, gap 8, onTap Undo]
    [ icon "undo" 20 color [keyed "icon"]
    , label ([keyed "text", ink color] <> controlText) "Desfazer"
    ]

finished :: Model -> [View Msg]
finished model =
  flashcard green (Just picture) idle (heading : if idle then resting else [score, tally, actions])
    : [missedList forgotten | not (null forgotten)]
      <> [reviewReminder model]
      <> [column [keyed "end", height 112] []]
  where
    past = model.session.past
    idle = null past
    picture = if idle then "art/sleep.webp" else "art/flame.webp"
    heading =
      label
        ( [ keyed "heading"
          , balance
          , ink paper
          , leading 35.7
          , tracking (-0.025)
          , margin 0 0 14 0
          ]
            <> display 700 34
        )
        title
    title
      | others > 0 = "Esta parte acabou"
      | idle = "Nada para revisar hoje"
      | otherwise = "Revisão de hoje concluída"
    others = length model.session.queue
    resting =
      if waiting > 0
        then [sentence "Os cartões novos de hoje acabaram, mas tem mais esperando.", actions]
        else []
    waiting = (Study.planFor model.today model.progress model.pages).waiting
    sentence = label ([keyed "sentence", ink paper] <> body 400 18)
    score =
      sentence
        ( "Você lembrou "
            <> number (remembered model.session)
            <> " de "
            <> number (length past)
            <> "."
            <> returning
        )
    returning = case length (filter returns (allCards model.pages)) + length (filter comesBack curriculum) of
      0 -> " Amanhã nenhum volta."
      1 -> " Amanhã volta 1."
      amount -> " Amanhã voltam " <> number amount <> "."
    returns card = fmap (.due) (Map.lookup card.cardId model.progress.cards) == Just (addDays 1 model.today)
    comesBack topic = Exam.waitFor model.today topic.slug model.exam == Just 1
    tally =
      column
        [ keyed "tally"
        , hug
        , gap 12
        , margin 12 0 0 0
        ]
        [ count grade total
        | grade <- [minBound .. maxBound]
        , let total = length (filter ((== grade) . (.grade)) past)
        , total > 0
        ]
    count grade total =
      let look = gradeLook grade
       in row
            [keyed look.name, padding 6 14 6 8, corner radius.block, gap 7, fill look.color]
            [ icon look.bear 28 darkInk [keyed "face"]
            , label ([keyed "total", ink darkInk] <> body 650 15) (number total)
            , label ([keyed "name", ink darkInk] <> asideText) look.name
            ]
    actions =
      flow
        [keyed "actions", margin 20 (-8) (-8) 0, gap 8]
        ([rest | others > 0] <> [learnMore | others == 0, waiting > 0] <> [undoButton paper | not idle])
    rest = prominent "rest" (Focus Nothing) ("Continuar com o resto (" <> number others <> ")")
    learnMore = prominent "more" LearnMore ("Aprender mais " <> number (min Study.moreAtOnce waiting))
    prominent name msg =
      button
        ( [ keyed name
          , padding 11 20 11 20
          , corner radius.card
          , fill accent
          , ink darkInk
          , onTap msg
          ]
            <> body 600 16
        )
    forgotten = nubBy ((==) `on` promptKey) [a.prompt | a <- past, a.grade == Again]

missedList :: [Prompt] -> View Msg
missedList prompts =
  column
    [keyed "missed", margin 44 0 0 0, gap 8]
    ( label
        ( [ keyed "heading"
          , ink foreground
          , margin 0 0 8 0
          ]
            <> headingText
        )
        "Vale reler"
        : map reread prompts
    )
  where
    reread prompt =
      column
        ( [ keyed (promptKey prompt)
          , padding 16 20 16 20
          , corner radius.bar
          , gap 8
          , fill panel
          ]
            <> visiting (pageOf prompt)
        )
        [ rich
            ([keyed "front", ink foreground] <> copyText)
            (runs "body" accent (Format.body (frontOf prompt)))
        , row
            [keyed "page", gap 6]
            ( label ([keyed "name", ink muted] <> controlText) (titleOf (pageOf prompt))
                : [icon "arrow" 16 muted [keyed "arrow"]]
            )
        ]
    frontOf = \case
      Flash card -> card.front
      Recollect topic -> topic.title
