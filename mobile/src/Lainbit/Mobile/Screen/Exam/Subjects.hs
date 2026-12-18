module Lainbit.Mobile.Screen.Exam.Subjects
  ( subjectList
  ) where

import Data.Maybe (maybeToList)
import Data.Text (Text)
import Lainbit.Exam (Weight (..))
import Lainbit.Exam qualified as Exam
import Lainbit.Mobile.Lessons (trackKey)
import Lainbit.Mobile.Look
import Lainbit.Mobile.Menu (trigger)
import Lainbit.Mobile.Model
import Lainbit.Mobile.Pieces
import Lainbit.Mobile.Screen.Exam.Desk
import Lainbit.Mobile.Tokens
import Lainbit.Roadmap (Topic (..), Track, trackName)
import Native.View

subjectList :: Model -> View Msg
subjectList model =
  column
    [keyed "exam-subjects", padding 0 0 120 0]
    [ opening
        yellow
        (drawing "Portuguese")
        Nothing
        "Matérias"
        "Marque o que você já sabe e o plano pula."
        []
    , strip Subjects
    , column [keyed "courses", margin 0 20 0 20, gap 30] (map (subject model) (Exam.tracksIn model.exam))
    ]

subject :: Model -> Track -> View Msg
subject model track =
  column
    [keyed (trackKey track)]
    ( row
        [keyed "head", gap 14]
        [ scenery [corner 14, alpha shown, onTap unfold] hue (art track) 68 56
        , column
            [keyed "words", grow, gap 8]
            [ row
                [keyed "name", gap 6, onTap unfold]
                [ label
                    ([keyed "title", ink foreground, leading 25.2, tracking (-0.015)] <> display 700 21)
                    (trackName track)
                , icon (if isOpen then "chevron-down" else "chevron-right") 16 muted [keyed "chevron"]
                ]
            , flow
                [keyed "bears", gap 6, alpha shown, margin 0 (-6) (-6) 0, onTap unfold]
                (map (topicBear model hue) topics)
            ]
        , trigger
            "focus"
            muted
            [place Start Start, margin 0 (-8) 0 0]
            (weightName weight)
            (Choose . ExamMenu (Importance track))
        ]
        : [column [keyed "topics", margin 16 0 6 0, gap 4] (map (topicLine model hue) topics) | isOpen]
    )
  where
    hue = toneOf track
    topics = Exam.topicsIn model.exam track
    weight = Exam.weightOf model.exam track
    shown = if weight == Excluded then 0.35 else 1
    isOpen = model.unfolded == Just (trackKey track)
    unfold = Unfold (trackKey track)

weightName :: Weight -> Text
weightName = \case
  Priority -> "Priorizar"
  Normal -> "Normal"
  Excluded -> "Fora do plano"

topicBear :: Model -> Tone -> Topic -> View Msg
topicBear model hue topic
  | Exam.isFinished model.progress topic = drawn "bear" hue.tone 1
  | Exam.isStarted model.progress topic = drawn "bear" hue.tone 0.5
  | Exam.isOpen model.progress model.exam topic = drawn "box" hue.tone 1
  | otherwise = drawn "box" line 1
  where
    drawn shape color strength = mask shape 22 color [keyed topic.slug, alpha strength]

topicLine :: Model -> Tone -> Topic -> View Msg
topicLine model hue topic =
  row
    [keyed topic.slug, gap 12, padding 7 0 7 0]
    ( [ mask
          (if finished then "box-done" else "box")
          26
          (if finished then hue.tone else rim)
          [keyed "check", onTap (Know topic)]
      , label
          ( [keyed "title", grow, ink foreground, onTap (Go (Discipline topic.slug))]
              <> copyText
              <> [leading 20.8]
          )
          topic.title
      ]
        <> [label ([keyed "note", ink muted, single] <> body 400 14) note | note <- notes]
    )
  where
    finished = Exam.isFinished model.progress topic
    notes
      | finished = maybeToList (waitOf model.today topic.slug model.exam)
      | Exam.isStarted model.progress topic = ["estudando"]
      | otherwise = []
