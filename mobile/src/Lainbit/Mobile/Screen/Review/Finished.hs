module Lainbit.Mobile.Screen.Review.Finished
  ( finished
  , undoButton
  ) where

import Data.Function (on)
import Data.List (nubBy)
import Data.Map.Strict qualified as Map
import Data.Time.Calendar (addDays)
import Lainbit.Body (Region (name))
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
      <> [recipes (null (allCards model.pages)) | idle, null model.session.queue, waiting == 0]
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
            <> visiting prompt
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
      Locate region -> "Onde fica: " <> region.name

recipes :: Bool -> View Msg
recipes isFirst =
  column
    [keyed "recipes", margin 44 0 0 0, gap 12]
    [ label
        ([keyed "heading", ink foreground, margin 0 0 4 0] <> headingText)
        (if isFirst then "Crie seu primeiro cartão" else "Crie mais cartões")
    , recipe
        yellow
        "card"
        "Pergunta"
        "/cartão"
        "A resposta vai dentro, na linha de baixo."
        [said "O que é um gene?"]
    , recipe
        green
        "blank"
        "Lacuna"
        "/lacuna"
        "Depois selecione a palavra e toque em Lacuna."
        [ said "A"
        , label
            ( [ keyed "hole"
              , hug
              , padding 2 12 2 12
              , corner radius.tag
              , fill (faded green.tone 0.4)
              , ink foreground
              ]
                <> display 700 19
            )
            "?"
        , said "respira"
        ]
    , recipe
        pink
        "check"
        "Questão"
        "/questão"
        "Alternativas, com uma certa."
        [ stack
            (circle 28 <> [keyed "right", fill pink.tone])
            [icon "check-bold" 16 darkInk [keyed "check", place Middle Middle]]
        , said "Caatinga"
        ]
    , row
        [ keyed "journal"
        , hug
        , margin 8 0 0 0
        , padding 11 18 11 16
        , gap 8
        , corner radius.card
        , fill raised
        , onTap (Tab Journal)
        ]
        [ icon "pencil" 18 foreground [keyed "pencil"]
        , label ([keyed "text", ink foreground] <> actionText) "Escrever no diário"
        ]
    ]
  where
    said content = label ([keyed content, hug, ink foreground] <> display 700 19 <> [leading 24.7]) content
    recipe hue shape name command how example =
      column
        [keyed name, padding 12 12 18 12, corner 24, fill panel]
        [ stack
            [keyed "example", height 92, corner radius.card, fill (mix hue.tone bg 0.22)]
            [row [keyed "inside", hug, place Middle Middle, gap 10] example]
        , row
            [keyed "name", margin 16 8 6 8, gap 8]
            [ icon shape 20 hue.tone [keyed "icon"]
            , label ([keyed "title", ink foreground] <> display 700 19) name
            ]
        , rich
            ([keyed "how", margin 0 8 0 8, ink muted] <> body 400 16 <> [leading 24])
            [ bare "Digite "
            , (bare command) {color = Just foreground, typeface = Just ("mono", 400)}
            , bare (". " <> how)
            ]
        ]
