module Lainbit.Mobile.Screen.Exam.Taking
  ( taking
  ) where

import Data.List (find)
import Data.Map.Strict qualified as Map
import Data.Maybe (maybeToList)
import Data.Set qualified as Set
import Data.Text (Text)
import Lainbit.Exam (Plan (..))
import Lainbit.Mobile.Choices
import Lainbit.Mobile.Look
import Lainbit.Mobile.Model
import Lainbit.Mobile.Rehearsal
import Lainbit.Mobile.Screen.Exam.AnswerCard (Cell (..), answerCard)
import Lainbit.Mobile.Screen.Exam.Desk (fading, strip, tool)
import Lainbit.Mobile.Screen.Exam.Sheet
import Lainbit.Mobile.Screen.Exam.Timer (timer)
import Lainbit.Mobile.Tokens
import Lainbit.Mock
import Lainbit.Questions (Question (..), letterOf)
import Lainbit.Sitting (titleOf)
import Native.Runtime (Window (..))
import Native.View

taking :: Model -> View Msg
taking model = case model.exam.sitting of
  Nothing ->
    column
      [keyed "exam-nothing", padding 0 0 120 0]
      [ strip Mocks
      , column
          [keyed "sheet", margin 12 20 0 20, gap 24]
          [ label ([keyed "nothing", ink foreground] <> copyText) "Nenhuma prova em andamento."
          , label
              ([keyed "choose", ink (legible accent), onTap (Tab (Vestibular Mocks))] <> actionText)
              "Escolher uma prova"
          ]
      ]
  Just sitting ->
    column
      [keyed "exam-taking", padding 0 20 120 20]
      ( [heading sitting questions]
          <> [timer panel [margin 0 0 24 0] clock | clock <- maybeToList model.clock]
          <> case drop at questions of
            [] -> [label ([keyed "missing", ink muted] <> copyText) "Não deu para abrir esta prova."]
            current : _ ->
              [ facing model sitting (length questions) at current
              , side model sitting questions at
              ]
      )
    where
      questions = maybe [] (.questions) (find (isAbout sitting.board sitting.paper) model.rehearsal.sheet)
      at = max 0 (min (length questions - 1) sitting.at)

heading :: Sitting -> [Question] -> View Msg
heading sitting questions =
  column
    [keyed "heading", margin 4 0 22 0]
    [ label
        ([keyed "title", ink foreground, tracking (-0.025)] <> display 700 26 <> [leading 28.6])
        (titleOf sitting.board sitting.paper.year sitting.paper.areas)
    , label
        ([keyed "progress", ink muted, margin 6 0 14 0] <> copyText)
        ( number answered
            <> " de "
            <> number total
            <> " respondidas"
            <> (if flags == 0 then "" else ", " <> number flags <> " para revisar")
        )
    , row
        [keyed "meter", wide, height 10, corner 5, fill panel]
        [ column [keyed "done", stretch (fromIntegral answered), tall, corner 5, fill blue.tone] []
        , column [keyed "left", stretch (fromIntegral (max 1 total - answered))] []
        ]
    ]
  where
    answered = Map.size sitting.paper.chosen
    total = length questions
    flags = Set.size sitting.flagged

facing :: Model -> Sitting -> Int -> Int -> Question -> View Msg
facing model sitting total at question =
  sheetOf
    Sheeted
      { window = model.window
      , hue = yellow
      , question
      , isFresh = model.rehearsal.isTurning
      , markOf = \option ->
          if Map.lookup question.code sitting.paper.chosen == Just option then Marked else Untried
      , pick = Just (Mocking . Picking question.code)
      , below = [moves]
      }
  where
    isFlagged = question.code `Set.member` sitting.flagged
    moves =
      row
        [keyed "moves", margin 8 0 0 (-10)]
        [ flow
            [keyed "quiet", grow]
            ( fading (at > 0) (tool "before" False "Anterior" (Mocking (Facing (max 0 (at - 1)))))
                : [ label
                      ( [ keyed "flag"
                        , padding 11 10 11 10
                        , ink (if isFlagged then legible accent else muted)
                        , onTap (Mocking (Flagging question.code))
                        ]
                          <> body 500 15
                      )
                      (if isFlagged then "Marcada para revisar" else "Revisar depois")
                  ]
            )
        , if at + 1 < total
            then tool "next" True "Próxima" (Mocking (Facing (at + 1)))
            else tool "deliver" True "Entregar" (Mocking (Asking (Just Handing)))
        ]

side :: Model -> Sitting -> [Question] -> Int -> View Msg
side model sitting questions at =
  column
    [keyed "side", margin 36 0 0 0, pad 18, corner 22, fill panel, gap 16]
    [ label ([keyed "heading", ink foreground] <> display 700 18 <> [leading 20.7]) "Cartão-resposta"
    , answerCard (model.window.across - 76) 42 (zipWith cell [0 ..] questions)
    , handing model.rehearsal.ask (length questions - Map.size sitting.paper.chosen)
    ]
  where
    cell index question =
      let chosen = Map.lookup question.code sitting.paper.chosen
       in Cell
            { number = question.number
            , letter = letterOf <$> chosen
            , ground = maybe raised (const (mix blue.tone raised 0.26)) chosen
            , front = maybe muted (const foreground) chosen
            , isFlagged = question.code `Set.member` sitting.flagged
            , isCurrent = index == at
            , msg = Mocking (Facing index)
            }

handing :: Maybe Ask -> Int -> View Msg
handing ask blanks = case ask of
  Nothing ->
    tools
      [ tool "deliver" True "Entregar a prova" (Mocking (Asking (Just Handing)))
      , tool "quit" False "Desistir" (Mocking (Asking (Just Leaving)))
      ]
  Just Handing ->
    asking
      ( if blanks == 0
          then "Tudo respondido. Entregar a prova?"
          else "Ficaram " <> number blanks <> " em branco. Entregar mesmo assim?"
      )
      (tool "hand-in" True "Entregar" (Mocking HandIn))
  Just Leaving ->
    asking
      "Sair sem entregar apaga as respostas desta prova."
      (tool "leave" True "Sair" (Mocking Leave))
  where
    tools = row [keyed "tools", gap 12]
    asking :: Text -> View Msg -> View Msg
    asking question yes =
      column
        [keyed "asking", gap 12]
        [ label ([keyed "question", ink foreground, reveal] <> actionText) question
        , tools [yes, tool "stay" False "Voltar à prova" (Mocking (Asking Nothing))]
        ]
