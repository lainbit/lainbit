module Lainbit.Mobile.Screen.Exam.Questions
  ( questions
  , topicMenu
  ) where

import Data.Char (isAlphaNum)
import Data.List (nub, sortOn)
import Data.Map.Strict qualified as Map
import Data.Maybe (isJust, isNothing, maybeToList)
import Data.Ord qualified as Ord
import Data.Text (Text)
import Data.Text qualified as T
import Lainbit.Exam (Board, boardName)
import Lainbit.Mobile.Choices
import Lainbit.Mobile.Look
import Lainbit.Mobile.Menu
import Lainbit.Mobile.Model
import Lainbit.Mobile.Practice
import Lainbit.Mobile.Rich (runs)
import Lainbit.Mobile.Screen.Exam.Desk
import Lainbit.Mobile.Tokens
import Lainbit.Questions
import Lainbit.Roadmap (Slug, Topic (..))
import Lainbit.Search (simplify)
import Lainbit.Study qualified as Study
import Native.Runtime (Window (..))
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

areaTone :: Area -> Tone
areaTone = \case
  Letters -> yellow
  Humanities -> orange
  Nature -> green
  Numeracy -> blue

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
    ( [ sliding "boards" [boardChip one (one == board) | one <- boards practice]
      , sliding
          "areas"
          [ chip (areaName one) (areaTone one) (one == area) (OnArea one)
          | one <- [minBound .. maxBound]
          , any (\shelf -> shelf.exam == board && shelf.area == one) practice.shelves
          ]
      ]
        <> [ sliding
               "years"
               ( chip "Todos os anos" hue (isNothing practice.year) (OnYear Nothing)
                   : [chip (T.pack (show year)) hue (practice.year == Just year) (OnYear (Just year)) | year <- years]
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
               , chip "Só as que errei" hue practice.onlyWrong OnlyWrong
               ]
           ]
        <> [ row
               [keyed "languages", margin 0 20 0 20, gap 8]
               [chip name hue (practice.language == spoken) (Speaking spoken) | (spoken, name) <- tongues]
           | length (languages practice) > 1
           ]
    )
  where
    practice = model.practice
    hue = areaTone area
    years = sortOn Ord.Down (nub [shelf.year | shelf <- practice.shelves, shelf.exam == board])
    tongues = [(English, "Inglês"), (Spanish, "Espanhol")]

sliding :: Text -> [View Msg] -> View Msg
sliding name = slide [keyed name, wide] . row [keyed "inside", hug, gap 8, padding 0 20 0 20]

chipLook :: Tone -> Bool -> [Attr Msg]
chipLook hue active =
  [corner 14, fill (if active then hue.tone else panel), ink (if active then darkInk else foreground)]

chip :: Text -> Tone -> Bool -> Training -> View Msg
chip name hue active training =
  label
    ( [keyed name, hug, single, padding 8 14 8 14, onTap (Train training)]
        <> chipLook hue active
        <> body 600 15
    )
    name

boardChip :: Board -> Bool -> View Msg
boardChip board active =
  row
    ( [keyed (boardName board), hug, gap 12, padding 7 18 7 7, onTap (Train (OnBoard board))]
        <> chipLook green active
    )
    [ logo board 58 36
    , label
        ([keyed "name", single, ink (if active then darkInk else foreground)] <> actionText)
        (boardName board)
    ]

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
  [ column
      [keyed ("question-" <> question.code), gap 14]
      ( label
          ([keyed "origin", ink (legible hue.tone)] <> body 700 14 <> [reveal | practice.turns > 0])
          origin
          : pieces "support" question.support
            <> [written "statement" 600 question.statement]
            <> pieces "below" question.below
            <> [column [keyed "options", gap 8, margin 4 0 0 0] (zipWith option [0 ..] question.options)]
            <> [verdict model question picked | picked <- maybeToList practice.picked]
      )
  ]
  where
    practice = model.practice
    room = model.window.across - 40
    origin =
      sourceName question
        <> " "
        <> T.pack (show question.year)
        <> ", questão "
        <> number question.number
        <> maybe "" (\case English -> ", inglês"; Spanish -> ", espanhol") question.language
        <> (if question.exam == minBound then ", caderno " else ", prova ")
        <> question.booklet
    written name weight content =
      rich
        ([keyed name, ink foreground] <> body weight 17 <> [leading 27.2])
        (runs "body" hue.tone content)
    pieces name = zipWith (piece . ((name <> "-") <>) . number) [0 ..]
    piece name = \case
      Passage content -> written name 400 content
      Heading content -> written name 700 content
      Credit content -> label ([keyed name, wide, ink muted, rightward] <> body 400 13 <> [leading 18.9]) content
      Drawing figure -> drawn name room 6 12 [place Middle Start, margin 2 0 2 0] figure
    option index one =
      choiceRow
        (letterOf index)
        mark
        (if isJust practice.picked then Nothing else Just (Train (Reply index)))
        (label ([keyed "name", place Middle Middle, ink letterInk] <> body 700 16) (letterOf index))
        ( column
            [keyed "body", grow, gap 8]
            ( [ rich
                  ([keyed "text", ink (choiceInk mark)] <> body 500 16 <> [leading 22.4])
                  (runs "body" hue.tone one.content)
              | T.any isAlphaNum one.content || isNothing one.figure
              ]
                <> [drawn "figure" (room - 80) 4 8 [] figure | figure <- maybeToList one.figure]
            )
        )
      where
        mark = case practice.picked of
          Nothing -> Untried
          Just picked
            | isRight question index -> Correct
            | picked == index -> Mistaken
            | otherwise -> Dimmed
        letterInk = if mark `elem` [Correct, Mistaken] then white else choiceInk mark

white :: Color
white = rgb 0xffffff

drawn :: Text -> Double -> Double -> Double -> [Attr Msg] -> Figure -> View Msg
drawn name room inset rounding attrs figure =
  sketch
    ( [ keyed name
      , width (across + 2 * inset)
      , height (across * natural.down / natural.across + 2 * inset)
      , pad inset
      , corner rounding
      , fill white
      , contain
      ]
        <> attrs
    )
    ("questions/" <> figure.image)
  where
    natural =
      Window
        { across = fromIntegral (max 1 figure.width) * 2 / 3
        , down = fromIntegral figure.height * 2 / 3
        }
    across = min natural.across (room - 2 * inset)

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
