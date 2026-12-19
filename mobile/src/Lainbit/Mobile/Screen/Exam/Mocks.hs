module Lainbit.Mobile.Screen.Exam.Mocks
  ( mocking
  , paperMenu
  ) where

import Data.List (find)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe, isJust, isNothing, listToMaybe, maybeToList)
import Data.Text (Text)
import Data.Text qualified as T
import Lainbit.Board (Papers (..), examName, papersOf)
import Lainbit.Calendar (briefDateOf)
import Lainbit.Exam (Board (..), Plan (..))
import Lainbit.Mobile.Look
import Lainbit.Mobile.Menu
import Lainbit.Mobile.Model
import Lainbit.Mobile.Pieces
import Lainbit.Mobile.Practice (Practice (..))
import Lainbit.Mobile.Rehearsal
import Lainbit.Mobile.Screen.Exam.Charts
import Lainbit.Mobile.Screen.Exam.Desk
import Lainbit.Mobile.Tokens
import Lainbit.Mock
import Lainbit.Paper
import Lainbit.Questions (Shelf)
import Lainbit.Sitting (Offer (..), offersOf, titleOf, yearsOf)
import Lainbit.Study qualified as Study
import Native.Runtime (Window (..))
import Native.View

mocking :: Model -> View Msg
mocking model =
  column
    [keyed "exam-mocks", padding 0 0 120 0]
    [ cover blue Nothing 22 142 pair [bannerTitle blue "Simulados", lead blue (summaryOf plan.mocks)]
    , strip Mocks
    , column
        [keyed "sheet", margin 0 gutter 0 gutter, gap 48]
        ( [ maybe (starter model board) going plan.sitting
          , results model board
          ]
            <> [ row
                   [keyed "papers", gap 14]
                   [ logo board 68 40
                   , label
                       ([keyed "site", grow, ink (legible blue.tone), onTap (Visit papers.address)] <> actionText)
                       papers.name
                   ]
               | papers <- maybeToList (papersOf board)
               ]
        )
    ]
  where
    plan = model.exam
    board = boardOf plan model.rehearsal
    pair =
      [ image
          [keyed "pie", width 104, height 105, contain, place End End, margin 0 10 16 0]
          "props/SchoolMath.webp"
      , image
          [keyed "bit", width 70.6, height 73, contain, place End End, margin 0 102 16 0]
          (drawing "bit")
      ]

summaryOf :: [Mock] -> Text
summaryOf mocks = case latest mocks of
  Nothing -> "Provas de verdade, com o tempo correndo e a correção no fim."
  Just mock ->
    counted (length mocks) "prova feita" "provas feitas"
      <> ", "
      <> number (percentOf mock)
      <> "% de acertos na última"

going :: Sitting -> View Msg
going sitting =
  column
    [keyed "going", pad 18, corner 24, fill yellow.tone, gap 16]
    [ row
        [keyed "now", gap 24]
        [ image [keyed "bit", width 84, height 88, contain, margin (-20) 0 (-10) 0] (drawing "bit")
        , column
            [keyed "words", grow, gap 4]
            [ label ([keyed "heading", ink darkInk] <> headingText) "Prova em andamento"
            , label
                ([keyed "progress", ink darkInk] <> body 500 16 <> [leading 22.4])
                ( titleOf sitting.board sitting.paper.year sitting.paper.areas
                    <> ", "
                    <> counted (Map.size sitting.paper.chosen) "respondida" "respondidas"
                    <> " até agora"
                )
            ]
        ]
    , label
        ( [ keyed "continue"
          , wide
          , centered
          , padding 13 22 13 22
          , corner radius.card
          , fill darkInk
          , ink (rgb 0xffffff)
          , onTap (Go (Vestibular Taking))
          ]
            <> body 600 17
        )
        "Continuar a prova"
    ]

starter :: Model -> Board -> View Msg
starter model board =
  column
    [keyed "starter", unclip]
    ( [ label ([keyed "heading", ink foreground, margin 0 0 16 0] <> headingText) "Escolha uma prova"
      , flow
          [keyed "filters", gap 10, margin 0 (-10) 6 0]
          ( [filterOf "Prova" (nameOf board) ByBoard]
              <> [ filterOf "Ano" (T.pack (show year)) ByYear
                 | length (yearsOf board shelves) > 1
                 , Just year <- [yearOf board shelves model.rehearsal]
                 ]
              <> [ filterOf "Língua" (languageName model.practice.language) ByLanguage
                 | board == Inep
                 ]
          )
      ]
        <> papers
    )
  where
    shelves = model.practice.shelves
    papers = case yearOf board shelves model.rehearsal of
      _ | null shelves -> [note "Carregando as provas…"]
      Nothing
        | board == Other -> [note "Fez a prova de outra banca? Anote o resultado logo abaixo."]
        | otherwise ->
            [ note $
                "Ainda não temos provas da "
                  <> nameOf board
                  <> " aqui. Faça no papel e anote o resultado logo abaixo."
            ]
      Just year -> choices model board year shelves
    note = label ([keyed "missing", ink muted] <> copyText)

choices :: Model -> Board -> Int -> [Shelf] -> [View Msg]
choices model board year shelves =
  [ column
      [keyed "tiles", margin 0 (-6) 0 (-6), gap 6]
      (map (tile True) long <> [gridOf 2 0 6 (map (tile False) short) | not (null short)])
  ]
    <> [startBar board year offer | offer <- maybeToList picked]
  where
    offers = offersOf board year shelves
    picked = offerOf model.rehearsal offers
    (long, short) = span ((> 1) . length . (.areas)) offers
    tile isWide offer =
      paperTile isWide (fmap (.areas) picked == Just offer.areas) (doneBefore offer) offer
    doneBefore offer =
      find
        (maybe False (\taken -> taken.year == year && taken.areas == offer.areas) . (.taken))
        (reverse (mocksOf board model.exam))

paperTile :: Bool -> Bool -> Maybe Mock -> Offer -> View Msg
paperTile isWide isPicked done offer =
  column
    [keyed offer.label, if isWide then wide else grow, onTap (Mocking (Choosing offer.areas))]
    [ stack
        ([keyed "frame", wide, pad 6, corner 28] <> [stroke 3 foreground | isPicked])
        [ stack
            [keyed "scene", wide, height tallness, corner 22, fill hue.air]
            ( image
                [keyed "land", wide, tall, filledAt 0.5 (if isWide then 0.48 else 1)]
                ("scenery/" <> hue.scene <> "-thumb.webp")
                : zipWith prop shifts offer.areas
            )
        ]
    , column
        [keyed "words", gap 2, padding 4 10 6 10]
        [ label ([keyed "name", ink foreground] <> display 600 18 <> [leading 21.6]) offer.label
        , label ([keyed "about", ink muted] <> body 400 14 <> [leading 19.6]) (maybe about before done)
        ]
    ]
  where
    hue = toneFor offer.areas
    (tallness, across, down) = if isWide then (124, 100, 90) else (104, 86, 78)
    shifts = if isWide then [-72, 72] else [0]
    prop shift area =
      let (name, ratio) = propOf area
       in image
            [ keyed name
            , width across
            , height (min down (across / ratio))
            , contain
            , place Middle End
            , margin 0 0 14 shift
            ]
            ("props/" <> name <> ".webp")
    about = fromMaybe (asked offer) offer.hint
    before mock = "Você acertou " <> number (hitsOf mock) <> " de " <> number (totalOf mock)

asked :: Offer -> Text
asked offer = counted offer.count "questão" "questões"

toneFor :: [Area] -> Tone
toneFor = \case
  [area] -> areaTone area
  areas | length areas == 2 && Letters `elem` areas -> pink
  _ -> purple

propOf :: Area -> (Text, Double)
propOf = \case
  Letters -> ("Portuguese", 300 / 132)
  Humanities -> ("Geography", 218 / 300)
  Nature -> ("flask", 184 / 300)
  Numeracy -> ("SchoolMath", 272 / 300)

startBar :: Board -> Int -> Offer -> View Msg
startBar board year offer =
  row
    [keyed "start", margin 18 0 0 0, padding 12 12 12 18, corner 24, fill raised, gap 12]
    [ column
        [keyed "words", grow, gap 4]
        [ label
            ([keyed "title", ink foreground] <> display 600 16 <> [leading 19.2])
            (titleOf board year offer.areas)
        , label
            ([keyed "about", ink muted] <> body 400 14 <> [leading 19.6])
            (asked offer <> " em " <> Study.duration offer.minutes)
        ]
    , button
        ( [ keyed "begin"
          , hug
          , padding 12 18 12 18
          , corner radius.card
          , fill accent
          , ink darkInk
          , onTap (Mocking (Beginning offer))
          ]
            <> actionText
        )
        "Começar"
    ]

filterOf :: Text -> Text -> Aspect -> View Msg
filterOf title shown aspect =
  column
    [keyed title, hug, gap 6, padding 0 0 2 0]
    [ label ([keyed "title", ink muted, margin 0 0 0 2] <> body 500 13 <> [leading 20.15]) title
    , column
        [keyed "choice", hug]
        [ column [keyed "room", width 92, height 0] []
        , row
            [ keyed "trigger"
            , wide
            , height 40
            , padding 0 8 0 12
            , corner radius.control
            , fill panel
            , gap 8
            , onTapAt (Choose . ExamMenu (AboutPaper aspect))
            ]
            [ label ([keyed "label", grow, single, ink foreground] <> entryText) shown
            , icon "chevron-down" 16 foreground [keyed "chevron", alpha 0.75]
            ]
        ]
    ]

nameOf :: Board -> Text
nameOf = \case
  Other -> "Outra"
  board -> examName board

languageName :: Language -> Text
languageName = \case
  English -> "Inglês"
  Spanish -> "Espanhol"

paperMenu :: Model -> Aspect -> Contact -> [View Msg]
paperMenu model aspect at = menu model Start 220 at $ case aspect of
  ByBoard -> [entry (nameOf one) (one == board) (OnBoard one) | one <- [minBound .. maxBound]]
  ByYear ->
    [ entry (T.pack (show one)) (Just one == yearOf board shelves model.rehearsal) (OnYear one)
    | one <- yearsOf board shelves
    ]
  ByLanguage ->
    [ entry (languageName one) (one == model.practice.language) (Speaking one)
    | one <- [English, Spanish]
    ]
  where
    board = boardOf model.exam model.rehearsal
    shelves = model.practice.shelves
    entry name chosen step = Entry {key = name, name, count = Nothing, chosen, msg = Mocking step}

results :: Model -> Board -> View Msg
results model board =
  column
    [keyed "results", gap 28]
    ( [ column
          [keyed "head", gap 16]
          ( column
              [keyed "words", gap 4]
              ( label ([keyed "heading", ink foreground] <> headingText) "Seus resultados"
                  : [ label
                        ([keyed "empty", ink muted] <> body 400 14 <> [leading 19.6])
                        "Cada prova que você fizer aqui ou no papel entra nesta lista, para você ver a nota subir."
                    | null mocks
                    ]
              )
              : [noteButton | isNothing rehearsal.draft]
          )
      ]
        <> [form board draft | draft <- maybeToList rehearsal.draft]
        <> charts
        <> [goalRow board goal total | total > 0, not (null mocks) || goal > 0]
        <> [ column [keyed "list", gap 10] (map (mockRow rehearsal.deleting) (reverse mocks))
           | not (null mocks)
           ]
    )
  where
    rehearsal = model.rehearsal
    mocks = mocksOf board model.exam
    goal = Map.findWithDefault 0 board model.exam.goals
    total = if board == Inep then 180 else maybe 0 totalOf (listToMaybe (reverse mocks))
    room = model.window.across - 2 * gutter
    charts
      | board == Inep && hasTrend mocks = [trend room mocks]
      | length mocks >= 2 = [climb room goal total mocks]
      | otherwise = []
    noteButton =
      row
        [ keyed "note"
        , hug
        , padding 11 20 11 20
        , corner radius.card
        , gap 8
        , fill panel
        , onTap (Mocking Noting)
        ]
        [ icon "plus" 18 foreground [keyed "plus"]
        , label ([keyed "text", ink foreground] <> actionText) "Anotar prova do papel"
        ]

form :: Board -> Draft -> View Msg
form board draft =
  column
    [keyed "form", pad 18, corner 22, fill panel, gap 20]
    ( [ field
          ( [ keyed "name"
            , wide
            , corner 14
            , padding 11 16 11 16
            , fill raised
            , ink foreground
            , tint accent
            , hint (if T.null draft.title then "Qual prova? Enem 2023, simulado da escola…" else "")
            , onType (const . Mocking . Titling)
            ]
              <> copyText
          )
          draft.title
      , gridOf (min 2 (length cards)) 10 10 cards
      ]
        <> [ label
               ([keyed "warning", ink foreground] <> actionText)
               "Os acertos não podem passar do total de questões."
           | any (\part -> part.total > 0 && part.right > part.total) draft.counts
           ]
        <> [ row
               [keyed "tools", gap 12]
               [ fading (isCountable draft.counts) (tool "keep" True "Guardar" (Mocking Keeping))
               , tool "drop" False "Deixar para lá" (Mocking Dropping)
               ]
           ]
    )
  where
    cards =
      zipWith partCard [0 ..] draft.counts
        <> [scoreCard "Redação" coral draft.mark Essaying [outOf "de 1000"] | board == Inep]
    partCard index part =
      scoreCard
        (maybe "Acertos" areaName part.area)
        (maybe blue areaTone part.area)
        part.right
        (Hitting index)
        ( if board == Inep
            then [outOf ("de " <> number part.total)]
            else
              [ outOf "de"
              , numeral "total" part.total (Totalling index) $
                  [width 64, corner 10, padding 4 8 4 8, fill panel, centered] <> body 700 16
              ]
        )
    outOf = label ([keyed "of", hug, ink muted] <> copyText)

scoreCard :: Text -> Tone -> Int -> (Int -> Step) -> [View Msg] -> View Msg
scoreCard name hue value toStep reach =
  column
    [keyed name, grow, tall, padding 14 16 14 16, corner 20, fill raised, gap 4]
    [ label ([keyed "area", ink (legible hue.tone)] <> actionText) name
    , numeral "right" value toStep ([wide, pad 0] <> display 700 32 <> [leading 38.4])
    , row [keyed "reach", hug, gap 5] reach
    ]

numeral :: Text -> Int -> (Int -> Step) -> [Attr Msg] -> View Msg
numeral key value toStep style =
  field
    ( [ keyed key
      , ink foreground
      , tint accent
      , numeric
      , hint (if value == 0 then "0" else "")
      , onType (\content _ -> Mocking (toStep (digits content)))
      ]
        <> style
    )
    (if value == 0 then "" else number value)

goalRow :: Board -> Int -> Int -> View Msg
goalRow board goal total =
  row
    [keyed "goal", gap 12]
    [ label ([keyed "name", hug, ink foreground] <> actionText) "Meta de acertos"
    , numeral ("goal-" <> T.pack (show board)) goal (Aiming . min total) $
        [width 76, corner 14, padding 8 10 8 10, fill panel, centered] <> body 700 16
    , label ([keyed "of", hug, ink muted] <> copyText) ("de " <> number total)
    ]

mockRow :: Maybe Int -> Mock -> View Msg
mockRow deleting mock =
  column
    [keyed ("mock-" <> number mock.number), padding 16 12 16 18, corner 22, fill panel, gap 8]
    [ column
        [keyed "words", gap 4]
        ( [ label
              ( [keyed "title", ink foreground]
                  <> display 600 18
                  <> [leading 21.6]
                  <> [onTap (Go (Vestibular (Result mock.number))) | isJust mock.taken]
              )
              (if T.null mock.name then "Simulado" else mock.name)
          , label
              ([keyed "day", ink muted] <> body 400 14 <> [leading 19.6])
              (briefDateOf mock.day <> if isJust mock.taken then "" else ", feita no papel")
          ]
            <> [ flow
                   [keyed "parts", gap 4, margin 4 (-16) (-4) 0]
                   ( map partChip mock.parts
                       <> [scoreChip "Redação" coral mark | mark <- maybeToList mock.essay]
                   )
               | length mock.parts > 1 || not (Map.null mock.scores)
               ]
        )
    , row
        [keyed "foot", least 40, gap 4]
        ( row
            [keyed "hits", grow, gap 5]
            [ label ([keyed "count", hug, ink foreground] <> display 700 22 <> [leading 22]) count
            , label ([keyed "of", grow, ink muted] <> copyText) reach
            ]
            : if deleting == Just mock.number
              then
                [ button
                    ( [ keyed "erase"
                      , hug
                      , padding 11 20 11 20
                      , corner radius.card
                      , fill danger
                      , ink darkInk
                      , onTap (Mocking (Erasing mock.number))
                      ]
                        <> actionText
                    )
                    "Apagar"
                , tool "stay" False "Manter" (Mocking (Deleting Nothing))
                ]
              else
                [ stack
                    [ keyed "remove"
                    , width 40
                    , height 40
                    , onTap (Mocking (Deleting (Just mock.number)))
                    ]
                    [icon "close" 16 muted [keyed "icon", place Middle Middle]]
                ]
        )
    ]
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
        [keyed name, hug, gap 6, padding 0 12 0 0]
        [ mask "bear" 14 hue.tone [keyed "bear"]
        , label ([keyed "score", ink muted] <> body 400 14 <> [leading 19.6]) (name <> " " <> number value)
        ]
