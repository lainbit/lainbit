module Lainbit.Mobile.Screen.Careers
  ( careersOf
  , teacherMenu
  ) where

import Control.Applicative ((<|>))
import Data.List (find)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe, maybeToList)
import Data.Set qualified as Set
import Data.Text (Text)
import Lainbit.Drills (Deal (About), careerAnswers)
import Lainbit.Mobile.Drilling (Drilling (..))
import Lainbit.Mobile.Lessons
import Lainbit.Mobile.Look
import Lainbit.Mobile.Menu
import Lainbit.Mobile.Model
import Lainbit.Mobile.Pieces hiding (lookOf)
import Lainbit.Mobile.Practice (Practice (..))
import Lainbit.Mobile.Screen.Drills.Subjects
import Lainbit.Mobile.Tokens
import Lainbit.Questions (Score (..), scores)
import Lainbit.Roadmap (Status (..), Topic (..), Track (..), trackName)
import Lainbit.Study qualified as Study
import Native.Runtime (Window (..))
import Native.View

careersOf :: Model -> Track -> View Msg
careersOf model track =
  column
    [keyed "careers", padding 0 0 120 0]
    [ cover hue (Just (art track)) 30 142 [] [headline hue title, lead hue text]
    , column
        [keyed "sheet", margin 0 gutter 0 gutter]
        ( [ column [keyed "tabs", margin 0 0 44 0] [gridOf 4 8 8 (map tab careers)]
          , part
              "Disciplinas"
              [teacherTrigger model track | not (null (Study.teachersOf track))]
              ( [column [keyed "next", margin 0 0 14 0] [featured model topic] | topic <- maybeToList next]
                  <> [topicRow model topic | topic <- topics, Just topic.slug /= fmap (.slug) next]
              )
          ]
            <> [part "A base que cai junto" [] (map (topicRow model) (Study.topicsOf Core)) | track /= Core]
        )
    ]
  where
    hue = toneOf track
    (title, text) = openingOf track
    topics = Study.topicsOf track
    next = having (== Learning) <|> having (== Available) <|> having (/= Learned)
    having fits = find (fits . statusOf model) topics
    tab one =
      column
        [ keyed (trackKey one)
        , grow
        , padding 12 4 13 4
        , gap 8
        , corner radius.bar
        , fill (if one == track then (toneOf one).tone else panel)
        , onTap (Tab (Careers one))
        ]
        [ image [keyed "art", wide, height 48, contain] (art one)
        , label
            ( [keyed "name", wide, centered, single, ink (if one == track then darkInk else foreground)]
                <> body 600 (if model.window.across < 390 then 13.5 else 15)
                <> [leading 18.75]
            )
            (trackName one)
        ]

part :: Text -> [View Msg] -> [View Msg] -> View Msg
part title tools content =
  column
    [keyed title, margin 0 0 48 0, gap 2]
    ( row
        [keyed "header", margin 0 0 14 0, gap 12]
        (label ([keyed "heading", grow, ink foreground] <> headingText) title : tools)
        : content
    )

teacherTrigger :: Model -> Track -> View Msg
teacherTrigger model track =
  trigger
    "teacher"
    muted
    []
    (fromMaybe anyTeacher (Map.lookup (trackKey track) model.teachers))
    (Choose . CareerMenu (ByTeacher track))

anyTeacher :: Text
anyTeacher = "Qualquer professor"

teacherMenu :: Model -> Track -> Contact -> [View Msg]
teacherMenu model track at =
  menu
    model
    End
    300
    at
    [ Entry
        { key = maybe "any" ("teacher-" <>) teacher
        , name = fromMaybe anyTeacher teacher
        , count = Nothing
        , chosen = teacher == Map.lookup (trackKey track) model.teachers
        , msg = Prefer track teacher
        }
    | teacher <- Nothing : map Just (Study.teachersOf track)
    ]

featured :: Model -> Topic -> View Msg
featured model topic =
  column
    [ keyed topic.slug
    , pad 10
    , gap 4
    , corner 28
    , fill panel
    , onTap (Go (Discipline topic.slug))
    ]
    [ staged [wide, height 150, corner 20] look (124, 112) 16
    , column
        [keyed "words", padding 12 8 12 8]
        [ label
            ([keyed "title", ink foreground] <> display 700 24 <> [leading 28.8, tracking (-0.025)])
            topic.title
        , label
            ([keyed "summary", ink foreground, margin 8 0 0 0] <> body 400 16 <> [leading 24])
            topic.summary
        , column [keyed "state", margin 14 0 0 0] [facts model look.hue topic]
        , flow
            [keyed "actions", margin 18 (-20) (-8) 0]
            ( label
                ( [ keyed "study"
                  , hug
                  , margin 0 20 8 0
                  , padding 11 26 11 26
                  , corner radius.card
                  , fill look.hue.tone
                  , ink darkInk
                  , onTap (Go (Discipline topic.slug))
                  ]
                    <> actionText
                )
                (if statusOf model topic == Learning then "Continuar" else "Estudar")
                : drillLink [margin 0 20 8 0, padding 11 0 11 0] model topic
            )
        ]
    ]
  where
    look = lookOf topic.slug

topicRow :: Model -> Topic -> View Msg
topicRow model topic =
  row
    [keyed topic.slug, padding 8 14 8 8, gap 14, onTap (Go (Discipline topic.slug))]
    [ staged [width 84, height 88, corner radius.card] look (70, 58) 9
    , column
        [keyed "words", grow]
        ( [ label ([keyed "title", ink foreground] <> display 600 17 <> [leading 20.4]) topic.title
          , label
              ([keyed "facts", ink muted, numeric, margin 6 0 0 0] <> body 400 15 <> [leading 21])
              (factOf model topic)
          ]
            <> drillLink [padding 4 0 4 0] model topic
        )
    ]
  where
    look = lookOf topic.slug

drillLink :: [Attr Msg] -> Model -> Topic -> [View Msg]
drillLink attrs model topic =
  [ label
      ( [keyed "drill", hug, single, ink muted, numeric, onTap (Go (Drills (Just (About topic.slug))))]
          <> attrs
          <> body 500 15
      )
      (several total "questão" "questões")
  | total <- maybeToList (Map.lookup topic.slug model.drilling.totals)
  ]

facts :: Model -> Tone -> Topic -> View Msg
facts model hue topic =
  row
    [keyed "facts", gap 12]
    ( [ stack
          [keyed "bar", width 96, height 7, corner 4, fill line]
          [column [keyed "done", width (96 * share), height 7, corner 4, fill hue.tone] []]
      | share > 0
      ]
        <> [ label
               ([keyed "words", grow, ink muted, numeric] <> body 400 15 <> [leading 21])
               (factOf model topic)
           ]
    )
  where
    share
      | statusOf model topic == Learned = 1
      | otherwise =
          fromIntegral (doneOf model topic) / fromIntegral (max 1 (length topic.goals)) :: Double

doneOf :: Model -> Topic -> Int
doneOf model topic = Set.size (Study.goalsDone model.progress topic)

factOf :: Model -> Topic -> Text
factOf model topic = state <> foldMap hits (find ((== topic.slug) . (.slug)) marks)
  where
    marks = scores (careerAnswers model.practice.answers)
    hits score = ", acertou " <> number score.right <> " de " <> number score.total
    state
      | statusOf model topic == Learned = "Concluída"
      | doneOf model topic == 0 = several (length topic.goals) "assunto" "assuntos"
      | otherwise = number (doneOf model topic) <> " de " <> number (length topic.goals) <> " assuntos"

openingOf :: Track -> (Text, Text)
openingOf = \case
  Courts -> ("Tribunais", "Para concursos como TJ, TRT e TRF.")
  Police -> ("Carreira policial", "Para concursos como PF, PRF e Polícia Civil.")
  Revenue -> ("Carreira fiscal", "Para concursos como Receita Federal, Sefaz e ISS.")
  Banking -> ("Carreira bancária", "Para concursos como Banco do Brasil e Caixa.")
  SocialSecurity -> ("INSS", "Para a prova de técnico do INSS.")
  Education -> ("Carreira da educação", "Para concursos de professor, pedagogo e coordenador pedagógico.")
  _ -> ("Comece pela base", "O que cai em quase todo edital, seja qual for a carreira.")
