module Lainbit.Mobile.Screen.Exam.Questions
  ( questions
  , topicMenu
  ) where

import Data.List (nub, sortOn)
import Data.Map.Strict qualified as Map
import Data.Maybe (isJust, isNothing, maybeToList)
import Data.Ord qualified as Ord
import Data.Text (Text)
import Data.Text qualified as T
import Lainbit.Exam (Board, examName)
import Lainbit.Mobile.Choices
import Lainbit.Mobile.Look
import Lainbit.Mobile.Menu
import Lainbit.Mobile.Model
import Lainbit.Mobile.Practice
import Lainbit.Mobile.Rich (runs)
import Lainbit.Mobile.Screen.Exam.Desk
import Lainbit.Mobile.Screen.Exam.Sheet
import Lainbit.Mobile.Tokens
import Lainbit.Questions
import Lainbit.Roadmap (Slug, Topic (..))
import Lainbit.Search (simplify)
import Lainbit.Study qualified as Study
import Native.View

questions :: Model -> View Msg
questions model =
  column
    [keyed "exam-questions", padding 0 0 120 0]
    [ opening green (drawing "sheet") Nothing (maybe "Questões" titleOf practice.topic) summary []
    , strip Questions
    , column
        [keyed "sheet", gap 30]
        ( [mistakes weak | not (null weak)]
            <> [ filters model spot
               , column
                   [keyed "paper", margin 0 20 0 20, gap 20]
                   (progressLine : maybe [nothingHere] (exercise model hue) (facing practice))
               , label
                   ([keyed "credit", margin 0 20 0 20, ink muted] <> body 400 13)
                   ("Textos, figuras e gabaritos: " <> creditOf board <> ".")
               ]
        )
    ]
  where
    practice = model.practice
    spot@(board, area) = here model.exam practice
    hue = areaTone area
    found = pool practice
    total = Map.size practice.answers
    rights = length (filter (.right) (Map.elems practice.answers))
    weak =
      take
        3
        (filter (\score -> score.total >= 2 && score.right * 10 < score.total * 7) (scores practice.answers))
    summary
      | total == 0 =
          "Questões de verdade do Enem e de vestibulares, com o gabarito oficial. Errou? Vira cartão com um toque."
      | otherwise =
          "Você já respondeu " <> counted total "questão" "questões" <> " e acertou " <> number rights <> "."
    done = length (filter ((`Map.member` practice.answers) . (.code)) found)
    progressLine =
      label
        ([keyed "progress", ink muted] <> copyText)
        ( number done
            <> " de "
            <> counted (length found) "questão respondida" "questões respondidas"
            <> " aqui."
        )
    nothingHere =
      label
        ([keyed "nothing", ink foreground] <> copyText)
        ( if practice.onlyWrong
            then "Nenhuma errada por aqui. Boa!"
            else "Ainda não temos questões desse jeito. Tente outro assunto ou outro ano."
        )

titleOf :: Slug -> Text
titleOf slug = maybe slug (.title) (Study.topicAt slug)

mistakes :: [Score] -> View Msg
mistakes weak =
  column
    [keyed "weak", margin 0 20 0 20]
    ( label ([keyed "heading", ink foreground, margin 0 0 8 0] <> headingText) "Onde você mais erra"
        : map scoreRow weak
    )
  where
    scoreRow score =
      row
        [keyed score.slug, gap 12, padding 7 0 7 0, onTap (Train (OnTopic (Just score.slug)))]
        [ label ([keyed "title", grow, ink foreground] <> body 600 16) (titleOf score.slug)
        , label
            ([keyed "score", ink muted, single] <> body 400 14)
            ("acertou " <> number score.right <> " de " <> number score.total)
        ]

filters :: Model -> (Board, Area) -> View Msg
filters model (board, area) =
  column
    [keyed "filters", gap 12]
    ( [ sliding
          "boards"
          [boardChip (examName one) one (one == board) (Train (OnBoard one)) | one <- boards practice]
      , sliding
          "areas"
          [ filterChip (areaName one) (areaTone one) (one == area) (Train (OnArea one))
          | one <- [minBound .. maxBound]
          , any (\shelf -> shelf.exam == board && shelf.area == one) practice.shelves
          ]
      ]
        <> [ sliding
               "years"
               ( filterChip "Todos os anos" hue (isNothing practice.year) (Train (OnYear Nothing))
                   : [ filterChip (T.pack (show year)) hue (practice.year == Just year) (Train (OnYear (Just year)))
                     | year <- years
                     ]
               )
           | length years > 1
           ]
        <> [ row
               [keyed "more", margin 0 20 0 8, gap 8]
               [ trigger
                   "topic"
                   foreground
                   []
                   (maybe "Todos os assuntos" titleOf practice.topic)
                   (Choose . ExamMenu AboutTopic)
               , column [keyed "space", grow] []
               , filterChip "Só as que errei" hue practice.onlyWrong (Train OnlyWrong)
               ]
           ]
        <> [ row
               [keyed "languages", margin 0 20 0 20, gap 8]
               [ filterChip name hue (practice.language == spoken) (Train (Speaking spoken))
               | (spoken, name) <- tongues
               ]
           | length (languages practice) > 1
           ]
    )
  where
    practice = model.practice
    hue = areaTone area
    years = sortOn Ord.Down (nub [shelf.year | shelf <- practice.shelves, shelf.exam == board])
    tongues = [(English, "Inglês"), (Spanish, "Espanhol")]

topicMenu :: Model -> Contact -> [View Msg]
topicMenu model at = menu model Start 330 at (everything : map entry (sortOn (simplify . titleOf . fst) counts))
  where
    practice = model.practice
    counts = Map.toList (topicsOn (shelvesHere model.exam practice))
    everything =
      Entry
        { key = "all"
        , name = "Todos os assuntos"
        , count = Just (maybe 0 (length . snd) practice.loaded)
        , chosen = isNothing practice.topic
        , msg = Train (OnTopic Nothing)
        }
    entry (slug, count) =
      Entry
        { key = slug
        , name = titleOf slug
        , count = Just count
        , chosen = practice.topic == Just slug
        , msg = Train (OnTopic (Just slug))
        }

exercise :: Model -> Tone -> Question -> [View Msg]
exercise model hue question =
  [ sheetOf
      Sheeted
        { window = model.window
        , hue
        , question
        , isFresh = practice.turns > 0
        , markOf
        , pick = if isJust practice.picked then Nothing else Just (Train . Reply)
        , below = [verdict model question picked | picked <- maybeToList practice.picked]
        }
  ]
  where
    practice = model.practice
    markOf index = case practice.picked of
      Nothing -> Untried
      Just picked
        | isRight question index -> Correct
        | picked == index -> Mistaken
        | otherwise -> Dimmed

verdict :: Model -> Question -> Int -> View Msg
verdict model question picked =
  column
    [keyed "verdict", gap 12, margin 6 0 0 0]
    [ rich
        ([keyed "words", ink foreground] <> body 400 17)
        ( runs
            "body"
            accent
            ( (if right then "**Acertou!**" else "**Não foi dessa vez.**")
                <> " O gabarito oficial é "
                <> letterOf question.answer
                <> "."
            )
        )
    , flow
        [keyed "actions", gap 10, margin 0 (-10) (-10) 0]
        ( [ button
              ( [ keyed "next"
                , padding 11 20 11 20
                , corner radius.card
                , fill accent
                , ink darkInk
                , onTap (Train Following)
                ]
                  <> actionText
              )
              "Próxima"
          ]
            <> [card | not right, not (hasDrawnOptions question)]
            <> [ label
                   ([keyed "source", padding 11 8 11 8, ink (legible accent), onTap (Visit address)] <> actionText)
                   "Ver na prova"
               | address <- maybeToList question.source
               ]
        )
    ]
  where
    right = isRight question picked
    card
      | maybe False (.carded) (Map.lookup question.code model.practice.answers) =
          label ([keyed "carded", padding 11 8 11 8, ink muted] <> actionText) "Já virou cartão"
      | otherwise =
          button
            ( [ keyed "card"
              , padding 11 16 11 16
              , corner radius.card
              , fill raised
              , ink foreground
              , onTap (Train Carding)
              ]
                <> actionText
            )
            "Virar cartão"
