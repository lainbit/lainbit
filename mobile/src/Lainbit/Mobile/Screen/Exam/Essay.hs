module Lainbit.Mobile.Screen.Exam.Essay
  ( composing
  , gradeMenu
  ) where

import Data.List (find)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe, isJust, maybeToList)
import Data.Text (Text)
import Data.Text qualified as T
import Lainbit.Essay
import Lainbit.Exam (Board (..), Plan (..))
import Lainbit.Mobile.Drafting
import Lainbit.Mobile.Look
import Lainbit.Mobile.Menu
import Lainbit.Mobile.Model
import Lainbit.Mobile.Pieces
import Lainbit.Mobile.Screen.Exam.Desk (counted)
import Lainbit.Mobile.Screen.Exam.Timer (timer)
import Lainbit.Mobile.Tokens
import Native.View

composing :: Model -> Int -> View Msg
composing model wanted = case find ((== wanted) . (.number)) model.exam.essays of
  Nothing ->
    label
      ( [keyed "lost", margin 40 20 0 20, ink (legible accent), onTap (Tab (Vestibular Essays))]
          <> copyText
      )
      "Essa redação não existe mais. Ver as outras"
  Just essay ->
    column
      [keyed "exam-essay", padding 0 0 120 0]
      [ heading essay
      , column
          [keyed "sheet", margin 0 20 0 20]
          ( [timer [margin 0 0 24 0] clock | clock <- maybeToList model.clock]
              <> zipWith (stopRow model.drafting essay) [0 ..] (steps essay.theme.board)
              <> [textRow model.drafting essay]
              <> [marking essay | essay.theme.board == Inep, isJust essay.finished]
              <> [removal model.drafting essay]
          )
      ]

heading :: Essay -> View Msg
heading essay =
  cover
    coral
    (Just (drawing "Writing"))
    30
    142
    []
    ( [ label ([keyed "source", ink coral.front, margin 0 0 8 0] <> body 600 17 <> [leading 20.4]) source
      | source <- maybeToList essay.theme.source
      ]
        <> [ label
               ([keyed "theme", ink coral.front, tracking (-0.025)] <> display 800 24 <> [leading 26.4])
               essay.theme.title
           ]
        <> [ actions
               [ primary
                   coral
                   "hour"
                   False
                   "Marcar 1 hora"
                   Nothing
                   (StartClock "Redação" (Composing essay.number) 60)
               ]
           | not isDone
           ]
    )
  where
    isDone = isJust essay.finished

currentStop :: Drafting -> Essay -> Int
currentStop drafting essay = fromMaybe usual drafting.stop
  where
    final = finalStop essay
    usual = if isJust essay.finished then final else fromMaybe final (firstEmpty essay)

stopRow :: Drafting -> Essay -> Int -> Step -> View Msg
stopRow drafting essay index step =
  row
    [keyed (number index), gap 11]
    [ column
        [keyed "track", width 29, tall]
        [ dot answered
        , column
            [ keyed "line"
            , width 5
            , grow
            , margin 0 0 0 12
            , fill (if answered then coral.tone else mix coral.tone bg 0.38)
            ]
            []
        ]
    , column
        [keyed "words", grow, padding 0 0 26 0]
        ( title (isHere || answered) step.question (TurnTo index)
            : if isHere then asking else [said | answered]
        )
    ]
  where
    isHere = currentStop drafting essay == index
    answered = isAnswered essay index
    answer = answerAt index essay
    said =
      label
        ([keyed "said", ink muted, onTap (TurnTo index)] <> body 400 16 <> [leading 23.2])
        answer
    asking =
      [ label ([keyed "hint", ink muted, margin 2 0 12 0] <> copyText) step.hint
      , sheet "answer" 92 "" (Edit essay.number . Reply index) answer
      ]
        <> [tool "next" panel foreground "Próxima" (TurnTo (index + 1)) [margin 12 0 0 0] | answered]

dot :: Bool -> View Msg
dot isFull =
  stack
    ( [keyed "dot", stroke 4 coral.tone, fill (if isFull then coral.tone else bg)]
        <> circle 29
    )
    [icon "check-heavy" 16 darkInk [keyed "check", place Middle Middle] | isFull]

title :: Bool -> Text -> Msg -> View Msg
title isBright content msg =
  label
    ( [keyed "title", ink (if isBright then foreground else muted), tracking (-0.015), onTap msg]
        <> display 700 20
        <> [leading 29]
    )
    content

sheet :: Text -> Double -> Text -> (Text -> Msg) -> Text -> View Msg
sheet key lowest placeholder toMsg =
  field
    ( [ keyed key
      , wide
      , least lowest
      , corner radius.card
      , padding 14 18 14 18
      , fill panel
      , ink foreground
      , tint accent
      , hint placeholder
      , onType (const . toMsg)
      ]
        <> body 400 17
        <> [leading 27.2]
    )

tool :: Text -> Color -> Color -> Text -> Msg -> [Attr Msg] -> View Msg
tool key ground front content msg attrs =
  button
    ( [keyed key, hug, padding 11 18 11 18, corner radius.card, fill ground, ink front, onTap msg]
        <> actionText
        <> attrs
    )
    content

textRow :: Drafting -> Essay -> View Msg
textRow drafting essay =
  column
    [keyed "text", padding 0 0 26 0]
    [ row
        [keyed "top", gap 11, margin 0 0 12 0]
        [ dot isDone
        , title (isDone || currentStop drafting essay >= final) "Agora o texto" (TurnTo final)
        ]
    , sheet
        "essay"
        300
        "Escreva aqui, ou no papel como na prova e marque como pronta."
        (Edit essay.number . Rewrite)
        essay.text
    , flow
        [keyed "tools", gap 10, margin 12 0 0 0]
        ( [ if isDone
              then tool "reopen" panel foreground "Voltar para rascunho" (Edit essay.number Reopen) []
              else tool "finish" accent darkInk "Terminei" (Edit essay.number Finish) []
          ]
            <> [ tool
                   "copy"
                   panel
                   foreground
                   (if drafting.isCopied then "Copiada" else "Copiar para enviar")
                   (CopyEssay essay.number)
                   []
               | not (T.null essay.text)
               ]
            <> [ label
                   ([keyed "count", ink muted, padding 11 4 11 4] <> copyText)
                   (counted total "palavra" "palavras")
               | total > 0
               ]
        )
    ]
  where
    isDone = isJust essay.finished
    final = finalStop essay
    total = wordsIn essay

marking :: Essay -> View Msg
marking essay =
  column
    [keyed "marking", margin 14 0 0 0]
    ( label
        ([keyed "heading", ink foreground, margin 0 0 8 0] <> headingText)
        (maybe "A nota" (("Nota " <>) . number) (gradeOf essay))
        : label
          ([keyed "advice", ink muted, margin 0 0 10 0] <> copyText)
          "Peça para alguém corrigir e anote cada competência."
        : map skillRow [minBound .. maxBound]
    )
  where
    skillRow skill =
      row
        [keyed (skillCode skill), height 46, gap 14]
        [ label ([keyed "code", width 28, ink (legible coral.tone)] <> body 700 16) (skillCode skill)
        , label ([keyed "name", grow, ink foreground] <> copyText) (skillName skill)
        , trigger
            "mark"
            foreground
            [margin 0 (-8) 0 0]
            (maybe "Sem nota" number (Map.lookup skill essay.marks))
            (Choose . ExamMenu (Grading essay.number skill))
        ]

skillCode :: Skill -> Text
skillCode skill = "C" <> number (fromEnum skill + 1)

gradeMenu :: Model -> Int -> Skill -> Contact -> [View Msg]
gradeMenu model essayNumber skill at =
  menu
    model
    End
    160
    at
    [ Entry
        { key = number level
        , name = number level
        , count = Nothing
        , chosen = given == Just level
        , msg = Edit essayNumber (Grade skill level)
        }
    | level <- levels
    ]
  where
    given = find ((== essayNumber) . (.number)) model.exam.essays >>= Map.lookup skill . (.marks)

removal :: Drafting -> Essay -> View Msg
removal drafting essay =
  row
    [keyed "removal", hug, margin 24 0 0 0, padding 10 0 10 0, gap 8, onTap msg]
    [ icon "trash" 18 front [keyed "trash"]
    , label ([keyed "text", ink front] <> controlText) content
    ]
  where
    (content, front, msg)
      | drafting.isRemoving = ("Apagar de vez", danger, DiscardEssay essay.number)
      | otherwise = ("Apagar esta redação", muted, AskRemoval)
