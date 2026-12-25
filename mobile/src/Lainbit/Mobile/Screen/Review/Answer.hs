module Lainbit.Mobile.Screen.Review.Answer
  ( answer
  ) where

import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe, isNothing)
import Data.Time.Calendar (diffDays)
import Lainbit.Body (Region (..))
import Lainbit.Exam qualified as Exam
import Lainbit.Mobile.Exploring (Exploring (..))
import Lainbit.Mobile.Lessons (itemPage)
import Lainbit.Mobile.Look
import Lainbit.Mobile.Model
import Lainbit.Mobile.Pieces (lookOf)
import Lainbit.Mobile.Rich (runs)
import Lainbit.Mobile.Screen.Review.Flashcard (filledFront)
import Lainbit.Mobile.Screen.Review.Grade (GradeLook (..), gradeLook, wait)
import Lainbit.Mobile.Session
import Lainbit.Mobile.Tokens
import Lainbit.Mobile.Writing (isWritten, reading)
import Lainbit.Mobile.Writing.Figure (sheet)
import Lainbit.Mobile.Writing.Voice (playback)
import Lainbit.Notes (Card (..))
import Lainbit.Outline (Block (..))
import Lainbit.Picture qualified as Picture
import Lainbit.Progress (Progress (..))
import Lainbit.Roadmap (Topic (..))
import Lainbit.Sound qualified as Sound
import Lainbit.Srs (CardState (..), Grade (..))
import Lainbit.Srs qualified as Srs
import Native.View

bottomRoom :: Double
bottomRoom = 112

stubbornAfter :: Int
stubbornAfter = 4

answer :: Model -> Prompt -> View Msg
answer model prompt =
  column
    [ keyed ("answer-" <> number (length model.session.past))
    , padding 16 0 bottomRoom 0
    , reveal
    ]
    [ if null told
        then grades 0
        else column [keyed "back", pad 20, corner radius.sheet, fill panel] (told <> [grades 20])
    ]
  where
    (told, waitAfter) = case prompt of
      Flash card -> (solved model card, cardWait model card)
      Recollect topic -> (recollected model topic, topicWait model topic)
      Locate region -> (located region, regionWait model region)
    grades above
      | missed model.session = askAgain above
      | otherwise =
          row
            [keyed "grades", gap 6, margin above 0 0 0]
            [ gradeButton grade (waitAfter grade)
            | grade <- [minBound .. maxBound]
            , grade /= Again || isNothing (optionsOf prompt)
            ]

cardWait :: Model -> Card -> Grade -> Int
cardWait model card grade = fromIntegral (diffDays (Srs.review model.today grade state).due model.today)
  where
    state = Map.lookup card.cardId model.progress.cards

topicWait :: Model -> Topic -> Grade -> Int
topicWait model topic grade =
  fromMaybe
    1
    (Exam.waitFor model.today topic.slug (Exam.recall grade model.today topic.slug model.exam))

regionWait :: Model -> Region -> Grade -> Int
regionWait model region grade = fromIntegral (diffDays (Srs.review model.today grade state).due model.today)
  where
    state = Map.lookup region.key model.exploring.book

located :: Region -> [View Msg]
located region =
  [ label ([keyed "place", ink foreground] <> body 400 20 <> [leading 32]) region.place
  , label
      ( [keyed "figure", hug, margin 12 0 0 0, ink (legible lime.tone), onTap (Locating region.key)]
          <> actionText
      )
      "Ver na figura"
  ]

solved :: Model -> Card -> [View Msg]
solved model card =
  [column [keyed "lines"] (map written told) | not (null told)]
    <> [stubborn lapses | lapses >= stubbornAfter]
  where
    told = maybe id (const (drop 1)) (filledFront card) card.back
    lapses = maybe 0 (.lapses) (Map.lookup card.cardId model.progress.cards)
    links = (fst (lookOf model card.page)).tone
    written block
      | Just sound <- Sound.fromText block.text =
          playback model sound [padding 8 0 8 (fromIntegral block.indent * 26)]
      | Just picture <- Picture.fromText block.text =
          sheet model picture [padding 10 0 10 (fromIntegral block.indent * 26)]
      | otherwise = worded block
    worded block =
      rich
        ( [ ink foreground
          , padding 7 0 7 (fromIntegral block.indent * 26)
          ]
            <> body 400 20
            <> [leading 32]
        )
        (runs "body" links block.text)

recollected :: Model -> Topic -> [View Msg]
recollected model topic
  | null pages =
      [ prose
          [keyed "without-notes"]
          4.8
          [ Words ([ink muted] <> plainText) "Você ainda não tem notas deste assunto."
          , Words
              ([ink (legible (toneOf topic.track).tone), onTap (Go (Discipline topic.slug))] <> plainText)
              "Conferir nas aulas"
          ]
      , label
          ([keyed "notebook", ink muted, margin 12 0 0 0] <> copyText)
          "Escreveu no caderno? Anexe uma foto da folha nas notas do assunto com /foto e ela aparece aqui na próxima vez."
      ]
  | otherwise =
      [column [keyed "notes", margin 0 (-gutter) 0 (hanging - gutter), gap 12] (concat pages)]
  where
    plainText = body 400 19 <> [leading 30.4]
    inset = within (2 * gutter + hanging) model
    hanging = 12
    pages =
      [[reading inset topic.title] | isWritten model topic.title]
        <> [ [ label
                 ([keyed ("heading-" <> goal), ink foreground, margin 8 gutter 0 gutter] <> headingText)
                 goal
             , reading inset page
             ]
           | goal <- topic.goals
           , let page = itemPage topic goal
           , isWritten model page
           ]

stubborn :: Int -> View msg
stubborn times =
  label
    ([keyed "stubborn", ink muted, margin 20 0 0 0] <> copyText)
    ("Você já esqueceu este " <> number times <> " vezes. Reescrever mais curto costuma resolver.")

askAgain :: Double -> View Msg
askAgain above =
  row
    [ keyed "again"
    , margin above 0 0 0
    , pad 18
    , corner radius.card
    , gap 10
    , fill danger
    , centered
    , onTap (Answer Again)
    ]
    [ icon "back" 22 darkInk [keyed "icon"]
    , label ([keyed "name", ink darkInk, single] <> gradeText) "Ver de novo daqui a pouco"
    ]

gradeButton :: Grade -> Int -> View Msg
gradeButton grade days =
  column
    [ keyed look.name
    , grow
    , padding 12 2 12 2
    , corner radius.card
    , gap 2
    , fill look.color
    , onTap (Answer grade)
    ]
    [ icon look.bear 38 darkInk [keyed "face", place Middle Start, margin 0 0 4 0]
    , label ([keyed "name", centered, ink darkInk, single] <> gradeText) look.name
    , label
        ([keyed "wait", centered, ink darkInk, alpha 0.78, single] <> body 500 14 <> [leading 22.4])
        (wait days)
    ]
  where
    look = gradeLook grade

gradeText :: [Attr msg]
gradeText = actionText <> [leading 25.6]
