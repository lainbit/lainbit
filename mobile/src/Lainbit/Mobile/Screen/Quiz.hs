module Lainbit.Mobile.Screen.Quiz
  ( Quiz (..)
  , quiz
  , softly
  ) where

import Data.Map.Strict qualified as Map
import Data.Maybe (listToMaybe, mapMaybe, maybeToList)
import Data.Text (Text)
import Data.Text qualified as T
import Lainbit.Mobile.Choices
import Lainbit.Mobile.Look hiding (Piece (..))
import Lainbit.Mobile.Model
import Lainbit.Mobile.Practice (Practice (..))
import Lainbit.Mobile.Screen.Exam.Sheet
import Lainbit.Mobile.Tokens
import Lainbit.Questions
import Lainbit.Roadmap (Topic (..))
import Lainbit.Study qualified as Study
import Native.Runtime (Window (..))
import Native.View

data Quiz = Quiz
  { hue :: Tone
  , question :: Question
  , title :: Maybe Text
  , origin :: Text
  , picked :: Maybe Int
  , isTurning :: Bool
  , reply :: Int -> Msg
  , next :: Msg
  , card :: Msg
  , skipping :: View Msg
  }

quiz :: Model -> Quiz -> View Msg
quiz model asked =
  column
    [keyed ("question-" <> question.code), margin 24 0 0 0, gap 28]
    [ column
        ( [keyed "reading", margin 0 (-8) 0 (-8), pad 20, corner 22, fill panel, gap 16]
            <> [reveal | asked.isTurning]
        )
        ( [ column
              [keyed "words", gap 4]
              ( [ label ([keyed "topic", ink foreground] <> display 600 18 <> [leading 21.6]) title
                | title <- maybeToList asked.title
                ]
                  <> [label ([keyed "origin", ink muted] <> body 400 14 <> [leading 19.6]) asked.origin]
              )
          , column [keyed "line", wide, height 1, margin (-2) 0 0 0, fill line] []
          ]
            <> [ column [keyed "support", gap 12] (passages cardRoom hue "support" question.support)
               | not (null question.support)
               ]
            <> (if isLong then [] else statement cardRoom (body 500 18 <> [leading 28.8]))
        )
    , column
        [keyed "answer", gap 18]
        ( (if isLong then statement room (body 600 18 <> [leading 27]) else [])
            <> [ if isJudgement question
                   then row [keyed "options", gap 10] (zipWith judged [0 ..] question.options)
                   else column [keyed "options", gap 10] (zipWith option [0 ..] question.options)
               , maybe asked.skipping (verdict model asked) asked.picked
               ]
        )
    ]
  where
    question = asked.question
    hue = asked.hue
    room = model.window.across - 2 * gutter
    cardRoom = room - 24
    isLong = any isDrawing question.support || sum (map lengthOf question.support) > 420
    isDrawing = \case
      Drawing _ -> True
      _ -> False
    lengthOf = \case
      Passage text -> T.length text
      Heading text -> T.length text
      Credit text -> T.length text
      Drawing _ -> 0
    statement across style =
      written hue "statement" style question.statement
        : [ column [keyed "below", gap 12] (passages across hue "below" question.below)
          | not (null question.below)
          ]
    option index one =
      row
        ( [ keyed (letterOf index)
          , least 62
          , padding 12 18 12 13
          , corner radius.bar
          , gap 14
          , fill (choiceGround mark)
          ]
            <> [onTap (asked.reply index) | mark == Untried]
        )
        [badge 36 16 index mark, optionBody (room - 81) hue mark one]
      where
        mark = markOf index
    judged index one =
      column
        ( [ keyed (letterOf index)
          , grow
          , padding 24 12 20 12
          , corner 24
          , gap 12
          , fill (choiceGround mark)
          ]
            <> [onTap (asked.reply index) | mark == Untried]
        )
        [ stack [keyed "top", wide] [centering (badge 52 22 index mark)]
        , label
            ([keyed "text", wide, centered, ink (choiceInk mark)] <> display 600 20 <> [leading 28])
            one.content
        ]
      where
        mark = markOf index
    centering view = view {props = view.props <> [Place Middle Middle]}
    badge side points index mark =
      stack
        ([keyed "letter", fill ground] <> circle side)
        [ label
            ([keyed "name", hug, place Middle Middle, ink front] <> body 700 points)
            (shownLetter question index)
        ]
      where
        (ground, front) = case mark of
          Untried -> (hue.tone, darkInk)
          Dimmed -> (raised, muted)
          _ -> (darkInk, white)
    markOf index = case asked.picked of
      Nothing -> Untried
      Just chosen
        | isRight question index -> Correct
        | chosen == index -> Mistaken
        | otherwise -> Dimmed

softly :: Text -> Text -> Msg -> View Msg
softly key content msg =
  label
    ( [ keyed key
      , hug
      , padding 10 18 10 18
      , corner radius.card
      , fill panel
      , ink foreground
      , onTap msg
      ]
        <> body 500 15
    )
    content

verdict :: Model -> Quiz -> Int -> View Msg
verdict model asked chosen =
  stack
    [keyed "verdict", margin (-9) 0 0 0]
    [ column
        [keyed "board", wide, margin 9 0 0 0, padding 14 16 14 14, corner 24, fill ground, gap 12]
        [ row
            [keyed "top", least 49, padding 0 0 0 86, gap 14]
            [ column
                [keyed "words", grow, gap 4]
                [ label
                    ([keyed "said", ink darkInk] <> display 600 20 <> [leading 24])
                    (if right then "Acertou!" else "Não foi dessa vez")
                , label
                    ([keyed "key", ink darkInk] <> body 500 14 <> [leading 19.6])
                    ("Gabarito oficial " <> answerLabel question)
                ]
            , button
                ( [ keyed "next"
                  , hug
                  , padding 11 20 11 20
                  , corner radius.card
                  , fill darkInk
                  , ink white
                  , onTap asked.next
                  ]
                    <> body 600 17
                    <> [leading 27.2]
                )
                "Próxima"
            ]
        , column
            [keyed "more"]
            [ column [keyed "line", wide, height 1, fill (faded darkInk 0.18)] []
            , flow
                [keyed "actions", margin 10 (-18) (-8) 4]
                (map spaced (carding <> study <> source))
            ]
        ]
    , image [keyed "bit", width 72, height 75, margin 0 0 0 14, contain] (drawing "bit")
    ]
  where
    question = asked.question
    right = isRight question chosen
    ground = if right then green.tone else danger
    spaced item = item {props = item.props <> [Margin 0 18 8 0]}
    action key content msg =
      label ([keyed key, hug, ink darkInk, onTap msg] <> body 600 15 <> [leading 24]) content
    carding
      | right || hasDrawnOptions question = []
      | maybe False (.carded) (Map.lookup question.code model.practice.answers) =
          [label ([keyed "carded", hug, ink darkInk] <> body 600 15 <> [leading 24]) "Já virou cartão"]
      | otherwise = [action "card" "Virar cartão" asked.card]
    study =
      [ action "study" "Estudar" (Go (Discipline topic.slug))
      | topic <- maybeToList (listToMaybe (mapMaybe Study.topicAt question.topics))
      ]
    source = [action "source" "Ver na prova" (Visit address) | address <- maybeToList question.source]
