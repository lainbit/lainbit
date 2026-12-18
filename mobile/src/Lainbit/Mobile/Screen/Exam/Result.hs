module Lainbit.Mobile.Screen.Exam.Result
  ( result
  ) where

import Data.List (find)
import Data.Map.Strict qualified as Map
import Data.Maybe (maybeToList)
import Data.Text (Text)
import Lainbit.Calendar (dateOf)
import Lainbit.Exam (Board (..), Plan (..))
import Lainbit.Mobile.Choices
import Lainbit.Mobile.Look
import Lainbit.Mobile.Model
import Lainbit.Mobile.Rehearsal
import Lainbit.Mobile.Rich (runs)
import Lainbit.Mobile.Screen.Exam.AnswerCard (Cell (..), answerCard)
import Lainbit.Mobile.Screen.Exam.Desk
import Lainbit.Mobile.Screen.Exam.Sheet
import Lainbit.Mobile.Tokens
import Lainbit.Mock
import Lainbit.Paper
import Lainbit.Questions (Question (..), isRight, letterOf)
import Lainbit.Scale (Items, highest, lowest)
import Native.Runtime (Window (..))
import Native.View

result :: Model -> Int -> View Msg
result model wanted = case find ((== wanted) . (.number)) model.exam.mocks of
  Just mock | Just taken <- mock.taken -> graded model mock taken
  _ ->
    label ([keyed "lost", margin 40 20 0 20, ink (legible accent), onTap back] <> copyText) backWords

back :: Msg
back = Tab (Vestibular Mocks)

backWords :: Text
backWords = "Voltar aos simulados"

graded :: Model -> Mock -> Taken -> View Msg
graded model mock taken =
  column
    [keyed "exam-result", padding 0 0 120 0]
    [ opening blue (drawing "SchoolMath") Nothing mock.name summary []
    , strip Mocks
    , column
        [keyed "sheet", margin 0 20 0 20, gap 40]
        ( [ column
              [keyed "scores", gap 20]
              ( column [keyed "areas", gap 14] (map (areaCard mock items) mock.parts)
                  : [note | mock.board == Inep]
              )
          ]
            <> [review model taken sheet.questions | Just sheet <- [found], not (null sheet.questions)]
            <> [label ([keyed "back", ink (legible accent), onTap back] <> actionText) backWords]
        )
    ]
  where
    found = find (isAbout mock.board taken) model.rehearsal.sheet
    items = found >>= (.items)
    summary =
      dateOf mock.day
        <> ". "
        <> number (hitsOf mock)
        <> " de "
        <> number (totalOf mock)
        <> " certas"
        <> foldMap ((", média " <>) . number) (meanOf mock)
        <> "."
    note =
      label ([keyed "note", ink muted] <> body 400 14) $
        if Map.null mock.scores
          then "Ainda não temos os parâmetros da TRI deste ano, então mostramos só os acertos."
          else
            "Nota estimada pela TRI com os parâmetros oficiais das questões, publicados pelo Inep. A nota real pode variar alguns pontos."

areaCard :: Mock -> Maybe Items -> Part -> View Msg
areaCard mock items part =
  column
    [keyed name, padding 18 18 20 18, corner 22, fill (mix hue.tone panel 0.14), gap 6]
    [ label ([keyed "name", ink (legible hue.tone)] <> body 700 16) name
    , label
        ([keyed "score", ink foreground] <> display 700 40 <> [leading 40])
        (maybe (number part.right) (number . snd) score)
    , label
        ([keyed "hits", ink muted] <> copyText)
        (number part.right <> " de " <> number part.total <> " certas")
    , row
        [keyed "bar", wide, height 8, margin 6 0 0 0, corner 4, fill raised]
        [ column [keyed "reached", stretch share, tall, corner 4, fill hue.tone] []
        , column [keyed "rest", stretch (100 - share)] []
        ]
    ]
  where
    name = maybe "Acertos" areaName part.area
    hue = maybe blue areaTone part.area
    score = do
      area <- part.area
      (area,) <$> Map.lookup area mock.scores
    share = max 2 . min 100 $ case (score, items) of
      (Just (area, reached), Just known) -> portion (lowest known area) (highest known area) reached
      _ -> portion 0 part.total part.right
    portion low high reached
      | high <= low = 0
      | otherwise = 100 * fromIntegral (reached - low) / fromIntegral (high - low)

review :: Model -> Taken -> [Question] -> View Msg
review model taken questions =
  column
    [keyed "review", gap 16]
    ( [ label ([keyed "heading", ink foreground] <> headingText) "Correção"
      , answerCard (model.window.across - 40) 46 (zipWith cell [0 ..] questions)
      ]
        <> map corrected (take 1 (drop at questions))
    )
  where
    at = max 0 (min (length questions - 1) model.rehearsal.shown)
    chosenFor question = Map.lookup question.code taken.chosen
    cell index question =
      let (ground, front) = case isRight question <$> chosenFor question of
            Nothing -> (raised, muted)
            Just True -> (green.tone, darkInk)
            Just False -> (danger, darkInk)
       in Cell
            { number = question.number
            , letter = Nothing
            , ground
            , front
            , isFlagged = False
            , isCurrent = index == at
            , msg = Mocking (Showing index)
            }
    corrected question =
      sheetOf
        Sheeted
          { window = model.window
          , hue = blue
          , question
          , isFresh = model.rehearsal.isTurning
          , markOf = \option ->
              if isRight question option
                then Correct
                else if chosenFor question == Just option then Mistaken else Dimmed
          , pick = Nothing
          , below = [verdict question]
          }
    verdict question =
      column
        [keyed "verdict", gap 12, margin 6 0 0 0]
        [ rich
            ([keyed "words", ink foreground] <> body 400 17)
            ( runs
                "body"
                accent
                ( said (isRight question <$> chosenFor question)
                    <> " O gabarito oficial é "
                    <> letterOf question.answer
                    <> "."
                )
            )
        , wrapped
            "actions"
            10
            ( [tool "next" True "Próxima" (Mocking (Showing (at + 1))) | at + 1 < length questions]
                <> [ label
                       ([keyed "source", padding 11 8 11 8, ink (legible accent), onTap (Visit address)] <> actionText)
                       "Ver na prova"
                   | address <- maybeToList question.source
                   ]
            )
        ]

said :: Maybe Bool -> Text
said = \case
  Nothing -> "**Ficou em branco.**"
  Just True -> "**Acertou!**"
  Just False -> "**Errou essa.**"
