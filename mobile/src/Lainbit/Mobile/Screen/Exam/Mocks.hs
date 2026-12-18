module Lainbit.Mobile.Screen.Exam.Mocks
  ( mocking
  ) where

import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe, isJust, isNothing, listToMaybe, maybeToList)
import Data.Text (Text)
import Data.Text qualified as T
import Lainbit.Board (Papers (..), papersOf)
import Lainbit.Calendar (briefDateOf)
import Lainbit.Exam (Board (..), Chosen (..), Plan (..))
import Lainbit.Mobile.Look
import Lainbit.Mobile.Model
import Lainbit.Mobile.Pieces
import Lainbit.Mobile.Practice (Practice (..))
import Lainbit.Mobile.Rehearsal
import Lainbit.Mobile.Screen.Exam.Charts
import Lainbit.Mobile.Screen.Exam.Desk
import Lainbit.Mobile.Tokens
import Lainbit.Mock
import Lainbit.Paper
import Lainbit.Sitting (Offer (..), offersOf, titleOf, yearsOf)
import Lainbit.Study qualified as Study
import Native.Runtime (Window (..))
import Native.View

mocking :: Model -> View Msg
mocking model =
  column
    [keyed "exam-mocks", padding 0 0 120 0]
    [ opening
        blue
        (drawing "SchoolMath")
        Nothing
        "Simulados"
        "Faça uma prova antiga aqui, com tempo e correção, ou anote uma que fez no papel."
        ( if isNothing rehearsal.draft && isNothing plan.sitting
            then
              [ primary blue "start" False "Fazer uma prova aqui" Nothing (Mocking Starting)
              , quiet blue "Anotar um simulado" (Mocking Noting)
              ]
            else []
        )
    , strip Mocks
    , column
        [keyed "sheet", margin 0 20 0 20, gap 40]
        ( [ wrapped
              "boards"
              8
              [ boardChip one.label one.board (one.board == board) (Mocking (OnBoard one.board))
              | one <- plan.exams
              ]
          | length plan.exams > 1
          ]
            <> starter model board
            <> [form board draft | draft <- maybeToList rehearsal.draft]
            <> charts
            <> [goalRow board goal total | total > 0]
            <> [column [keyed "list", gap 22] (map mockRow (reverse mocks)) | not (null mocks)]
            <> [ label
                   ([keyed "papers", ink (legible accent), onTap (Visit papers.address)] <> actionText)
                   papers.name
               | papers <- maybeToList (papersOf board)
               ]
        )
    ]
  where
    plan = model.exam
    rehearsal = model.rehearsal
    board = boardOf plan rehearsal
    mocks = mocksOf board plan
    goal = Map.findWithDefault 0 board plan.goals
    total = if board == Inep then 180 else maybe 0 totalOf (listToMaybe (reverse mocks))
    room = model.window.across - 40
    charts
      | board == Inep && hasTrend mocks = [trend room mocks]
      | length mocks >= 2 = [climb room goal total mocks]
      | otherwise = []

starter :: Model -> Board -> [View Msg]
starter model board = case (model.exam.sitting, yearOf board shelves model.rehearsal) of
  (Just sitting, _) ->
    [ pane
        "going"
        (mix (rgb 0xffd04f) panel 0.16)
        [ heading "Prova em andamento"
        , label
            ([keyed "progress", ink foreground] <> copyText)
            ( titleOf sitting.board sitting.paper.year sitting.paper.areas
                <> ". "
                <> number (Map.size sitting.paper.chosen)
                <> " respondidas até agora."
            )
        , tool "continue" True "Continuar a prova" (Go (Vestibular Taking))
        ]
    ]
  (_, Just year)
    | isStarting ->
        [ pane
            "starter"
            panel
            ( [ heading "Fazer uma prova aqui"
              , label
                  ([keyed "about", ink muted] <> copyText)
                  "Questões de verdade, com o tempo da prova correndo. No fim sai a correção e, no Enem, a nota pela TRI."
              , wrapped
                  "years"
                  8
                  [ filterChip (T.pack (show one)) blue (one == year) (Mocking (OnYear one))
                  | one <- yearsOf board shelves
                  ]
              ]
                <> [ wrapped
                       "languages"
                       8
                       ( label ([keyed "which", ink muted, padding 6 0 6 0] <> copyText) "Língua estrangeira"
                           : [ filterChip name blue (model.practice.language == spoken) (Mocking (Speaking spoken))
                             | (spoken, name) <- [(English, "Inglês"), (Spanish, "Espanhol")]
                             ]
                       )
                   | board == Inep
                   ]
                <> [column [keyed "papers", gap 10] (map paperCard (offersOf board year shelves))]
            )
        ]
  _
    | isStarting ->
        [ label
            ([keyed "missing", ink muted] <> copyText)
            "Ainda não temos provas dessa banca aqui. Dá para anotar o resultado de uma prova feita no papel."
        ]
    | otherwise -> []
  where
    shelves = model.practice.shelves
    isStarting = model.rehearsal.isStarting
    heading = label ([keyed "heading", ink foreground] <> headingText)
    pane key color = column [keyed key, pad 22, corner 24, fill color, gap 14]

paperCard :: Offer -> View Msg
paperCard choice =
  column
    [ keyed choice.label
    , padding 16 18 16 18
    , corner radius.bar
    , fill raised
    , gap 4
    , onTap (Mocking (Beginning choice))
    ]
    [ label ([keyed "name", ink foreground] <> display 700 19 <> [leading 22.8]) choice.label
    , label
        ([keyed "about", ink muted] <> body 400 14)
        ( T.intercalate
            ", "
            (maybeToList choice.hint <> [number choice.count <> " questões", Study.duration choice.minutes])
        )
    ]

form :: Board -> Draft -> View Msg
form board draft =
  column
    [keyed "form", gap 20]
    [ field
        ( [ keyed "name"
          , wide
          , corner 14
          , padding 11 16 11 16
          , fill panel
          , ink foreground
          , tint accent
          , hint (if T.null draft.title then "Qual prova? Enem 2023, simulado da escola..." else "")
          , onType (const . Mocking . Titling)
          ]
            <> copyText
        )
        draft.title
    , column
        [keyed "parts", gap 10]
        ( zipWith partRow [0 ..] draft.counts
            <> [ entry
                   "Redação"
                   coral
                   [numeral "mark" draft.mark Essaying, outOf "de 1000"]
               | board == Inep
               ]
        )
    , row
        [keyed "tools", gap 12]
        [ fading (isCountable draft.counts) (tool "keep" True "Guardar" (Mocking Keeping))
        , tool "drop" False "Deixar para lá" (Mocking Dropping)
        ]
    ]
  where
    partRow index part =
      entry
        (maybe "Acertos" areaName part.area)
        (maybe blue areaTone part.area)
        ( numeral "right" part.right (Hitting index)
            : if board == Inep
              then [outOf ("de " <> number part.total)]
              else [outOf "de", numeral "total" part.total (Totalling index)]
        )
    entry name hue content =
      row
        [keyed name, gap 14]
        (label ([keyed "area", width 130, ink (legible hue.tone)] <> actionText) name : content)
    outOf = label ([keyed "of", ink muted] <> copyText)

numeral :: Text -> Int -> (Int -> Step) -> View Msg
numeral key value toStep =
  field
    ( [ keyed key
      , width 76
      , corner 14
      , padding 8 10 8 10
      , fill panel
      , ink foreground
      , tint accent
      , centered
      , numeric
      , hint (if value == 0 then "0" else "")
      , onType (\content _ -> Mocking (toStep (digits content)))
      ]
        <> body 700 16
    )
    (if value == 0 then "" else number value)

goalRow :: Board -> Int -> Int -> View Msg
goalRow board goal total =
  row
    [keyed "goal", gap 12]
    [ label ([keyed "name", ink foreground] <> actionText) "Minha meta"
    , numeral ("goal-" <> T.pack (show board)) goal (Aiming . min total)
    , label ([keyed "of", ink muted] <> copyText) ("de " <> number total)
    ]

mockRow :: Mock -> View Msg
mockRow mock =
  column
    [keyed ("mock-" <> number mock.number), gap 4]
    ( [ label ([keyed "day", ink (legible blue.tone)] <> body 600 15) (briefDateOf mock.day)
      , row
          [keyed "top", gap 12]
          [ label
              ( [keyed "title", grow, ink foreground]
                  <> body 700 18
                  <> [onTap (Go (Vestibular (Result mock.number))) | isJust mock.taken]
              )
              (if T.null mock.name then "Simulado" else mock.name)
          , row
              [keyed "hits", hug, gap 5]
              [ label ([keyed "count", ink foreground] <> display 700 22 <> [leading 22]) count
              , label ([keyed "of", ink muted] <> copyText) reach
              ]
          , icon "close" 24 muted [keyed "erase", pad 4, onTap (Mocking (Erasing mock.number))]
          ]
      ]
        <> [ wrapped
               "parts"
               6
               ( map partChip mock.parts
                   <> [scoreChip "Redação" coral mark | mark <- maybeToList mock.essay]
               )
           | length mock.parts > 1 || not (Map.null mock.scores)
           ]
    )
  where
    (count, reach) = case averageOf mock of
      Just average -> (number average, "de média")
      Nothing -> (number (hitsOf mock), "de " <> number (totalOf mock))
    partChip part =
      scoreChip
        (maybe "Acertos" areaName part.area)
        (maybe blue areaTone part.area)
        (fromMaybe part.right (part.area >>= (`Map.lookup` mock.scores)))
    scoreChip name hue value =
      row
        [keyed name, hug, gap 6, padding 0 10 0 0]
        [ mask "bear" 14 hue.tone [keyed "bear"]
        , label ([keyed "score", ink muted] <> asideText) (name <> " " <> number value)
        ]
