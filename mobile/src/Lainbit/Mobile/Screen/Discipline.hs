module Lainbit.Mobile.Screen.Discipline
  ( discipline
  ) where

import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Data.Text qualified as T
import Lainbit.Curriculum (stageOf)
import Lainbit.Editor (Msg (WriteAtEnd))
import Lainbit.Mobile.Lessons
import Lainbit.Mobile.Look
import Lainbit.Mobile.Model hiding (Msg)
import Lainbit.Mobile.Model qualified as Model
import Lainbit.Mobile.Pieces
import Lainbit.Mobile.Practice (Practice (..))
import Lainbit.Mobile.Tokens
import Lainbit.Mobile.Writing (outline)
import Lainbit.Progress (Mark (..))
import Lainbit.Questions (topicsOn)
import Lainbit.Roadmap
  ( Course (Enem)
  , Lesson (..)
  , Resource (..)
  , Status (..)
  , Topic (..)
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
    [ cover
        hue
        (Just (art topic.track))
        50
        142
        [ if forExam
            then crumbs hue.front [("Matérias", Tab (Vestibular Subjects))] "Assunto"
            else crumbs hue.front [("Computação", Tab Course)] "Disciplina"
        ]
        ( [ kicker
          , headline hue topic.title
          , lead hue topic.summary
          ]
            <> [courseLink | length lessons >= 5, not forExam]
            <> [actions buttons]
        )
    , column
        [keyed "topic-body", padding 0 20 0 20, gap 64]
        ( [partList 36 model topic]
            <> [notes]
            <> [ section
                   "Projeto"
                   [ label
                       ( [ keyed "project"
                         , ink foreground
                         ]
                           <> copyText
                       )
                       topic.project
                   ]
               | not (T.null topic.project)
               ]
            <> [ section
                   "Questões deste tópico"
                   [ label
                       ( [ keyed "practice"
                         , ink (legible hue.tone)
                         , padding 4 0 4 0
                         , onTap (Practise (OnTopic topic.slug))
                         ]
                           <> actionText
                       )
                       ( if count == 1
                           then "Responder 1 questão de prova anterior"
                           else "Responder " <> number count <> " questões de provas anteriores"
                       )
                   ]
               | Just count <- [Map.lookup topic.slug (topicsOn model.practice.shelves)]
               ]
            <> [section "Para ler" (map reading topic.resources) | not (null topic.resources)]
            <> [section "Antes deste" (map neighbour (Study.before topic)) | not (null (Study.before topic))]
            <> [section "Depois deste" (map neighbour (Study.after topic)) | not (null (Study.after topic))]
        )
    ]
  where
    forExam = trackCourse topic.track == Enem
    hue = toneOf topic.track
    status = statusOf model topic
    lessons = lessonsIn model topic
    seen = length (filter (watched model) lessons)
    link name content msg =
      column
        [keyed name, hug, onTap msg]
        [ label ([keyed "text", ink hue.front] <> actionText) content
        , column [keyed "line", wide, height 2, fill hue.front, margin (-2) 0 0 0] []
        ]
    kicker =
      row
        [keyed "kicker", margin 14 0 0 0, gap 14]
        [ if forExam
            then link "course" "ENEM" (Tab (Vestibular Subjects))
            else case stageOf topic.slug of
              Just n -> link "semester" (number n <> "º semestre") (Tab Course)
              Nothing -> label ([keyed "semester", ink hue.front] <> actionText) "Optativa"
        , link
            "track"
            (trackName topic.track)
            (Go (if forExam then Vestibular Subjects else Areas (Just topic.track)))
        ]
    teachers = Set.toList (Set.fromList (map (\l -> l.teacher) lessons))
    courseLink =
      label
        ( [ keyed "course"
          , hug
          , ink hue.front
          , limit 244
          , margin 10 0 0 0
          , alpha 0.85
          ]
            <> actionText
            <> [leading 23.2]
        )
        ( number (length lessons)
            <> " aulas"
            <> lectureTime (sum (map (\l -> l.minutes) lessons))
            <> (case teachers of [t] -> " com " <> t; _ -> "")
        )
    watch = case nextLesson model topic of
      Just (_, lesson) ->
        [ primary
            hue
            "watch"
            True
            "Assistir"
            (Just (number seen <> "/" <> number (length lessons)))
            (Visit lesson.url)
        ]
      Nothing -> []
    main' content msg
      | null watch = primary hue content False content Nothing msg
      | otherwise = plain content msg
    buttons =
      watch
        <> case status of
          Learned -> [main' "Voltar a estudar" (MarkAs Studying topic)]
          Learning ->
            [ main' "Marcar como aprendido" (MarkAs Done topic)
            , quiet hue "Recomeçar" (Restart topic)
            ]
          _ ->
            [ main' "Começar a estudar" (MarkAs Studying topic)
            , quiet hue "Já sei isso" (MarkAs Done topic)
            ]
        <> [quiet hue "Anotar" (Write topic.title [WriteAtEnd])]
    notes =
      column
        [keyed "notes", margin 0 (-20) 0 (-20)]
        [ label ([keyed "heading", ink foreground, margin 0 20 12 20] <> headingText) "Suas notas"
        , outline model topic.title (Just 56)
        ]
    section title content =
      column
        [keyed title, gap 12]
        (label ([keyed "heading", balance, ink foreground] <> headingText) title : content)
    reading resource =
      label
        ( [ keyed resource.url
          , ink (legible hue.tone)
          , padding 4 0 4 0
          , onTap (Visit resource.url)
          ]
            <> actionText
        )
        resource.title
    neighbour other =
      row
        [keyed other.slug, gap 14, onTap (Go (Discipline other.slug))]
        [ thumb [corner radius.bar] (toneOf other.track) other.track 84 68
        , label ([keyed "title", grow, ink foreground] <> body 650 17 <> [leading 22]) other.title
        ]
