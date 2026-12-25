module Lainbit.Mobile.Screen.Discipline
  ( discipline
  ) where

import Data.Map.Strict qualified as Map
import Data.Maybe (maybeToList)
import Data.Text (Text)
import Data.Text qualified as T
import Lainbit.Books (booksOf)
import Lainbit.Drills (Deal (About))
import Lainbit.Editor (Msg (WriteAtEnd))
import Lainbit.Mobile.Drilling (Drilling (..))
import Lainbit.Mobile.Lessons
import Lainbit.Mobile.Look
import Lainbit.Mobile.Model hiding (Msg)
import Lainbit.Mobile.Model qualified as Model
import Lainbit.Mobile.Pieces
import Lainbit.Mobile.Practice (Practice (..))
import Lainbit.Mobile.Screen.Finish (returning)
import Lainbit.Mobile.Screen.Note (beneath)
import Lainbit.Mobile.Screen.Parts (Place (..), jotTool, partList, spokenOn)
import Lainbit.Mobile.Syllabus (Step (HideTip), Syllabus (..))
import Lainbit.Mobile.Tokens
import Lainbit.Mobile.Writing (outline)
import Lainbit.Progress (Mark (..))
import Lainbit.Questions (topicsOn)
import Lainbit.Roadmap
  ( Book (..)
  , Course (..)
  , Resource (..)
  , Status (..)
  , Topic (..)
  , Track (Core)
  , trackCourse
  , trackName
  )
import Lainbit.Study qualified as Study
import Lainbit.Training (Focus (OnTopic))
import Native.View

discipline :: Model -> Topic -> View Model.Msg
discipline model topic =
  column
    [keyed "topic", padding 0 0 120 0]
    [ banner model topic
    , column
        [keyed "topic-body", padding 0 gutter 0 gutter, gap 64]
        ( [tip | model.syllabus.hasTip]
            <> [partList OnPage model topic, notes model topic]
            <> [practice count | Just count <- [Map.lookup topic.slug asked]]
            <> [reading topic | not (T.null topic.project && null (booksOf topic.slug) && null topic.resources)]
            <> [neighbours "Antes deste" earlier | not (null earlier)]
            <> [neighbours "Depois deste" later | not (null later)]
            <> [restart | statusOf model topic == Learning]
        )
    ]
  where
    hue = toneOf topic.track
    (earlier, later) = (Study.before topic, Study.after topic)
    isPublic = trackCourse topic.track == CivilService
    asked = if isPublic then model.drilling.totals else topicsOn model.practice.shelves
    rehearsing
      | isPublic = Go (Drills (Just (About topic.slug)))
      | otherwise = Practise (OnTopic topic.slug)
    practice count =
      section
        "Questões deste tópico"
        22
        [ label
            ([keyed "practice", ink (legible hue.tone), onTap rehearsing] <> copyText)
            ( if count == 1
                then "Responder 1 questão de prova anterior"
                else "Responder " <> thousands count <> " questões de provas anteriores"
            )
        ]
    restart =
      label
        ([keyed "restart", hug, ink muted, padding 8 0 8 0, onTap (Restart topic)] <> captionText)
        "Recomeçar"

banner :: Model -> Topic -> View Model.Msg
banner model topic =
  cover
    hue
    (Just (art topic.track))
    84
    150
    [trailTo hue.front path]
    ( [ label
          ( [keyed "headline", balance, ink hue.front, leading 41.44, tracking (-0.015)]
              <> display 800 37
          )
          topic.title
      , label
          ([keyed "lead", ink hue.front, margin 14 0 0 0] <> body 500 16 <> [leading 25.6])
          topic.summary
      , flow [keyed "actions", margin 24 (-24) (-4) 0] buttons
      ]
        <> [shown | status == Learned, shown <- returning model topic]
    )
  where
    hue = toneOf topic.track
    path = case trackCourse topic.track of
      Enem -> [("Matérias", Tab (Vestibular Subjects))]
      CivilService -> [("Concursos", Tab (Careers Core)), (trackName topic.track, Go (Careers topic.track))]
      Computing -> [("Computação", Tab Course), (trackName topic.track, Go (Areas (Just topic.track)))]
    lessons = lessonsIn model topic
    seen = length (filter (watched model) lessons)
    status = statusOf model topic
    buttons = case nextLesson model topic of
      Just (_, lesson) ->
        [ pressed
            "watch"
            (attend topic lesson)
            [ icon "play" 20 letters [keyed "play"]
            , label ([keyed "text", ink letters] <> strong) "Assistir"
            , label
                ([keyed "count", ink letters] <> body 600 14.17)
                (number seen <> "/" <> number (length lessons))
            ]
        , whisper settling (MarkAs settled topic)
        ]
      Nothing
        | status `elem` [Learning, Learned] -> [worded settling (MarkAs settled topic)]
        | otherwise ->
            [ worded "Começar a estudar" (MarkAs Studying topic)
            , whisper settling (MarkAs settled topic)
            ]
    (settling, settled) = case status of
      Learned -> ("Voltar a estudar", Studying)
      Learning -> ("Marcar como aprendido", Done)
      _ -> ("Já sei isso", Done)
    (ground, letters) = bannerInk hue
    strong = body 600 17
    apart = margin 0 24 4 0
    pressed name msg =
      row [keyed name, hug, apart, padding 14 26 14 26, corner radius.card, fill ground, gap 8, onTap msg]
    worded content msg = pressed content msg [label ([keyed "text", ink letters] <> strong) content]
    whisper content msg =
      button
        ([keyed content, apart, padding 14.75 0 14.75 0, ink hue.front, onTap msg] <> actionText)
        content

tip :: View Model.Msg
tip =
  row
    [keyed "tip", margin 0 0 (-28) 0, gap 10]
    [ image [keyed "friend", width 38, height 38, contain] (drawing "bit")
    , label
        ([keyed "text", grow, ink muted] <> body 400 15 <> [leading 20.25])
        "Toque em um item para anotar nele. Vale texto, foto do caderno ou áudio."
    , stack
        [keyed "hide", width 38, height 38, margin 0 (-12) 0 0, onTap (Browsing HideTip)]
        [icon "close" 15 muted [keyed "close", place Middle Middle]]
    ]

notes :: Model -> Topic -> View Model.Msg
notes model topic =
  column
    [keyed "notes", margin 0 (-gutter) 0 (-gutter)]
    ( [ row
          [keyed "header", margin 0 gutter 16 gutter, gap 12]
          [ label ([keyed "heading", ink foreground] <> headingText) "Suas notas"
          , row
              [keyed "tools", hug, gap 2]
              [ jotTool False "pencil" "Escrever" (Write topic.title [WriteAtEnd])
              , jotTool False "camera" "Foto do caderno" (Snap topic.title Nothing)
              , jotTool False "microphone" "Gravar áudio" (Dictate topic.title Nothing (spokenOn model.today))
              ]
          ]
      , outline model topic.title (Just 56)
      ]
        <> beneath model (map (itemPage topic) topic.goals) topic.title
    )

reading :: Topic -> View Model.Msg
reading topic =
  column
    [keyed "reading", gap 28]
    ( [ section "Projeto" 12 [label ([keyed "project", ink foreground] <> copyText) topic.project]
      | not (T.null topic.project)
      ]
        <> [ section "Livros" 12 [column [keyed "books", gap 10, margin 0 0 8 0] (map volume books)]
           | not (null books)
           ]
        <> [ section "Para ler" 12 [column [keyed "links"] (map link topic.resources)]
           | not (null topic.resources)
           ]
    )
  where
    hue = toneOf topic.track
    books = booksOf topic.slug
    link resource =
      label
        ( [keyed resource.url, ink (legible hue.tone), padding 4 0 4 0, onTap (Visit resource.url)]
            <> actionText
        )
        resource.title

volume :: Book -> View Model.Msg
volume book =
  row
    [keyed book.title, padding 12 14 12 14, corner radius.card, fill panel, gap 14]
    ( [ column
          [keyed "spine", width 10, height 44, corner 3, fade accent (mix accent (rgb 0x000000) 0.55)]
          []
      , column
          [keyed "text", grow, gap 3, onTap (Visit book.url)]
          [ label ([keyed "title", ink foreground] <> body 700 16 <> [leading 20.8]) book.title
          , label ([keyed "author", ink muted] <> body 400 13) book.author
          ]
      ]
        <> [ button
               ( [ keyed "free"
                 , padding 4 10 4 10
                 , corner 14
                 , fill raised
                 , ink foreground
                 , onTap (Visit address)
                 ]
                   <> body 700 13
               )
               "Ler grátis"
           | address <- maybeToList book.free
           ]
    )

neighbours :: Text -> [Topic] -> View Model.Msg
neighbours title topics = section title 22 [column [keyed "neighbours", gap 8] (map neighbour topics)]
  where
    neighbour other =
      row
        [keyed other.slug, gap 16, onTap (Go (Discipline other.slug))]
        [ thumb [corner radius.bar] (toneOf other.track) other.track 84 68
        , label ([keyed "title", grow, ink foreground] <> body 700 17) other.title
        ]

section :: Text -> Double -> [View Model.Msg] -> View Model.Msg
section title between content =
  column
    [keyed title, gap between]
    (label ([keyed "heading", balance, ink foreground] <> headingText) title : content)
