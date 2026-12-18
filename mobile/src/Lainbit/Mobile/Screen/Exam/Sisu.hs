module Lainbit.Mobile.Screen.Exam.Sisu
  ( sisu
  ) where

import Data.List (find)
import Data.Maybe (isJust, isNothing, mapMaybe, maybeToList)
import Data.Ord (clamp)
import Data.Text (Text)
import Data.Text qualified as T
import Lainbit.Exam (Plan (..), scoresOf)
import Lainbit.Mobile.Admission
import Lainbit.Mobile.Look
import Lainbit.Mobile.Model
import Lainbit.Mobile.Pieces (gridOf)
import Lainbit.Mobile.Rehearsal (digits)
import Lainbit.Mobile.Screen.Exam.Desk
import Lainbit.Mobile.Tokens
import Lainbit.Paper (Area (..), areaName)
import Lainbit.Sisu
import Native.Runtime (Window (..))
import Native.View

data Subject = Subject
  { name :: Text
  , hue :: Tone
  , prop :: Text
  }

sisu :: Model -> View Msg
sisu model =
  column
    [keyed "exam-sisu", padding 0 0 120 0]
    [ opening
        purple
        (drawing "Career")
        Nothing
        "Sisu"
        "Compare sua nota com o corte de cada curso, já com os pesos de cada um."
        []
    , strip Sisu
    , column
        [keyed "sheet", margin 0 gutter 0 gutter, gap 40]
        ( [scoreSheet (isJust choices.mine) scores]
            <> [ column
                   [keyed "targets", gap 20]
                   [heading "Meus cursos", column [keyed "cards", gap 16] (map (targetCard room scores) targets)]
               | not (null targets)
               ]
            <> [search model.admission choices scores]
            <> map (credit . (.table)) (maybeToList catalogue)
        )
    ]
  where
    choices = model.exam.sisu
    scores = scoresOf model.exam
    catalogue = model.admission.catalogue
    targets = mapMaybe (\key -> find ((== key) . (.key)) (foldMap (.openings) catalogue)) choices.targets
    room = model.window.across - 2 * gutter

subjects :: [Subject]
subjects =
  [ Subject {name = areaName area, hue = areaTone area, prop = propOf area}
  | area <- [minBound .. maxBound]
  ]
    <> [Subject {name = "Redação", hue = coral, prop = "Writing"}]
  where
    propOf = \case
      Letters -> "Portuguese"
      Humanities -> "History"
      Nature -> "flask"
      Numeracy -> "SchoolMath"

heading :: Text -> View Msg
heading = label ([keyed "heading", ink foreground] <> headingText)

remark :: Text -> Text -> View Msg
remark key = label ([keyed key, ink muted] <> copyText)

aside :: Text -> Text -> View Msg
aside key = label ([keyed key, ink muted] <> body 400 14 <> [leading 19.6])

figure :: Double -> Text -> View msg
figure points = label ([keyed "figure", hug, single, ink foreground] <> display 700 points <> [leading points])

scoreSheet :: Bool -> [Int] -> View Msg
scoreSheet isTyped scores =
  column
    [keyed "mine", gap 18]
    ( [ row
          [keyed "top", gap 20]
          ( column [keyed "words", grow, gap 6] [heading "Suas notas", remark "origin" origin]
              : [ column
                    [keyed "mean", hug, place End End]
                    [ label
                        ([keyed "name", hug, ink muted, place End Start] <> body 400 14 <> [leading 18.2])
                        "média simples"
                    , row [keyed "value", hug, place End Start] [figure 30 (decimal 1 (weighted [1, 1, 1, 1, 1] scores))]
                    ]
                | hasScores
                ]
          )
      , column
          [keyed "fields", gap 10]
          [row [keyed "first", gap 10] (take 3 fields), row [keyed "second", gap 10] (drop 3 fields)]
      ]
        <> [ label
               ( [keyed "restore", hug, padding 8 10 8 10, margin 0 0 0 (-10), ink muted, onTap (Applying Restoring)]
                   <> body 500 15
               )
               "Usar as notas dos simulados"
           | isTyped
           ]
    )
  where
    hasScores = any (> 0) scores
    fields = zipWith3 scoreField [0 ..] subjects scores
    origin
      | isTyped = "Você digitou estas notas."
      | hasScores = "Do seu último simulado do Enem, pela TRI. Dá para mudar."
      | otherwise = "Faça um simulado do Enem aqui ou digite suas notas."

scoreField :: Int -> Subject -> Int -> View Msg
scoreField index subject score =
  column
    [keyed subject.name, grow, corner 22, fill panel]
    [ stack
        [keyed "scene", wide, height 74, fill subject.hue.air]
        [ image [keyed "land", wide, tall, filled] ("scenery/" <> subject.hue.scene <> "-thumb.webp")
        , image
            [keyed "prop", width 60, height 56, contain, place Middle End, margin 0 0 8 0]
            ("props/" <> subject.prop <> ".webp")
        ]
    , label
        ([keyed "name", single, ink (legible subject.hue.tone), padding 10 2 2 12] <> body 650 14)
        subject.name
    , field
        ( [ keyed "score"
          , wide
          , padding 0 12 12 12
          , ink (if score == 0 then faded foreground 0.25 else foreground)
          , tint accent
          , numeric
          , hint (if score == 0 then "0" else "")
          , onType (\content _ -> Applying (Scoring index (digits content)))
          ]
            <> display 700 28
            <> [leading 30.8]
        )
        (if score == 0 then "" else number score)
    ]

targetCard :: Double -> [Int] -> Opening -> View Msg
targetCard room scores target =
  column
    [keyed target.key, pad inset, corner radius.sheet, fill panel, gap 22]
    [ row
        [keyed "head", gap 14]
        [ names
            target
            (detailLine offer <> ", " <> counted offer.seats "vaga" "vagas" <> " na ampla")
        , icon
            "close"
            30
            muted
            [keyed "forget", pad 6, place Start Start, onTap (Applying (Forgetting target.key))]
        ]
    , if any (> 0) scores
        then climb (room - 2 * inset) scores offer
        else cutoffOf 16 24 offer
    , column [keyed "weights", gap 6] (zipWith weightRow subjects offer.weights)
    ]
  where
    inset = 16
    offer = target.offer
    heaviest = maximum (1 : offer.weights)
    weightRow subject weight =
      row
        [keyed subject.name, gap 8]
        [ label ([keyed "name", width 84, single, ink muted] <> small 400) subject.name
        , label ([keyed "share", width 62, single, ink foreground] <> small 700) ("peso " <> written weight)
        , stack
            [keyed "rail", grow, height 6, corner 3, fill raised, place Start Middle]
            [ column
                [ keyed "fill"
                , width ((room - 2 * inset - 84 - 62 - 2 * 8) * weight / heaviest)
                , height 6
                , corner 3
                , fill subject.hue.tone
                ]
                []
            ]
        ]
    small weight = body weight 14 <> [leading 18.9]
    written share
      | fromIntegral (round share :: Int) == share = number (round share)
      | otherwise = decimal 1 share

names :: Opening -> Text -> View Msg
names Opening {offer, place = college} detail =
  column
    [keyed "names", grow, gap 2]
    [ label
        ([keyed "course", balance, ink foreground] <> display 700 19 <> [leading 22.8, tracking (-0.015)])
        offer.course
    , label ([keyed "college", ink foreground] <> body 400 15 <> [leading 21]) $
        T.intercalate
          ", "
          ( [college.short, offer.city <> " (" <> college.state <> ")"]
              <> [offer.campus | not (T.null offer.campus)]
          )
    , aside "detail" detail
    ]

cutoffOf :: Double -> Double -> Offer -> View Msg
cutoffOf naming points offer =
  row
    [keyed "cutoff", hug, gap 6]
    [ label ([keyed "name", hug, single, ink muted] <> body 400 naming) "corte"
    , figure points (decimal 2 offer.cutoff)
    ]

climb :: Double -> [Int] -> Offer -> View Msg
climb across scores offer =
  column
    [keyed "climb", gap 4]
    [ stack
        [keyed "slope", wide, height 104]
        [ column [keyed "path", wide, height 12, margin 54 0 0 0, corner 6, fill raised] []
        , column [keyed "done", width here, height 12, margin 54 0 0 0, corner 6, fill state] []
        , column [keyed "cut", width 4, height 24, margin 48 0 0 (goal - 2), corner 2, fill foreground] []
        , stack
            [keyed "goal", width (2 * (across - goal)), height 28, margin 74 0 0 (2 * goal - across)]
            [cutoffOf 16 18 offer `placed` place Middle Middle]
        , image
            [keyed "bear", width 56, height 58, contain, margin 0 0 0 (here - 28)]
            (drawing "bit")
        , if here > across / 2
            then stack [keyed "you", width (here - 32), height 48] [mine `placed` place End End]
            else stack [keyed "you", wide, height 48, margin 0 0 0 (here + 32)] [mine `placed` place Start End]
        ]
    , badge (verdictOf scores offer)
    ]
  where
    at points = across * clamp (0.04, 0.96) ((points - offer.cutoff + 150) / 250)
    here = at (weighted offer.weights scores)
    goal = at offer.cutoff
    state = if isWithin scores offer then green.tone else coral.tone
    mine =
      row
        [keyed "words", hug, gap 6]
        [ label ([keyed "name", hug, single, ink muted] <> copyText) "você"
        , figure 24 (decimal 2 (weighted offer.weights scores))
        ]

placed :: View msg -> Attr msg -> View msg
placed view spot = stack [keyed "placed", hug, spot] [view]

badge :: Verdict -> View Msg
badge verdict =
  label
    ( [keyed "verdict", hug, padding 3 10 3 10, corner 12, fill ground, ink front]
        <> body 700 14
        <> [leading 18.2]
    )
    content
  where
    (content, ground, front) = case verdict of
      BelowMinimum missed ->
        ( "abaixo da mínima em "
            <> andList [subject.name | (index, subject) <- zip [0 ..] subjects, index `elem` missed]
        , short
        , foreground
        )
      Above points -> ("sobram " <> decimal 1 points, green.tone, darkInk)
      Below points -> ("faltam " <> decimal 1 points, short, foreground)
    short = mix coral.tone raised 0.3

search :: Admission -> Choices -> [Int] -> View Msg
search admission choices scores =
  column
    [keyed "search", gap 18]
    ( [ heading "Procurar curso"
      , row
          [keyed "box", gap 12, padding 0 20 0 20, corner 20, fill panel]
          [ icon "search" 20 muted [keyed "icon", place Start Middle]
          , field
              ( [ keyed "query"
                , grow
                , padding 14 0 14 0
                , ink foreground
                , tint accent
                , hint (if T.null admission.query then "Medicina UFMG, direito..." else "")
                , onType (const . Applying . Seeking)
                ]
                  <> body 400 17
              )
              admission.query
          ]
      ]
        <> [ filterChip "Só onde eu passaria" purple admission.isReachable (Applying Narrowing)
           | hasScores
           , isSearching
           ]
        <> results
    )
  where
    hasScores = any (> 0) scores
    isSearching = not (null (wordsOf admission.query))
    matches = foldMap (matching admission.query) admission.catalogue
    reached
      | admission.isReachable && hasScores = filter (isWithin scores . (.offer)) matches
      | otherwise = matches
    results
      | isNothing admission.catalogue = [remark "loading" "Carregando os cursos…"]
      | not isSearching =
          [column [keyed "ideas"] [gridOf 2 10 10 (map ideaCard (foldMap (.ideas) admission.catalogue))]]
      | null reached = [nothing (null matches)]
      | otherwise =
          column [keyed "results"] (zipWith (resultRow choices scores) [0 ..] (take most reached))
            : [ remark
                  "more"
                  ("Mostrando " <> number most <> " de " <> number (length reached) <> ". Escreva mais para filtrar.")
              | length reached > most
              ]

most :: Int
most = 40

nothing :: Bool -> View Msg
nothing isUnknown =
  column
    [keyed "nothing", padding 20 0 20 0, gap 10]
    [ image [keyed "sleep", width 150, height 120, contain, place Middle Start] (drawing "sleep")
    , label ([keyed "words", wide, centered, ink muted] <> copyText) $
        if isUnknown
          then "Nenhum curso encontrado assim."
          else "Com estas notas, nenhum destes cursos ainda."
    ]

ideaCard :: Idea -> View Msg
ideaCard idea =
  column
    [ keyed idea.course
    , grow
    , tall
    , pad 14
    , corner 20
    , fill panel
    , gap 4
    , onTap (Applying (Seeking idea.course))
    ]
    ( label
        ([keyed "name", ink foreground] <> display 700 18 <> [leading 21.6, tracking (-0.015)])
        idea.course
        : [ aside "range" ("corte de " <> rounded lowest <> " a " <> rounded highest)
          | (lowest, highest) <- maybeToList idea.cutoffs
          ]
    )
  where
    rounded points = number (floor (points + 0.5))

resultRow :: Choices -> [Int] -> Int -> Opening -> View Msg
resultRow choices scores index found =
  column
    [keyed found.key]
    ( [column [keyed "line", wide, height 1, fill raised] [] | index > 0]
        <> [ column
               [keyed "inside", padding 16 0 16 0, gap 8]
               [ row [keyed "head", gap 14] [names found (detailLine found.offer), keep]
               , flow
                   [keyed "cut", margin 0 (-12) (-6) 0]
                   ( map
                       spaced
                       (cutoffOf 14 20 found.offer : [badge (verdictOf scores found.offer) | any (> 0) scores])
                   )
               ]
           ]
    )
  where
    isKept = found.key `elem` choices.targets
    spaced item = item {props = item.props <> [Margin 0 12 6 0]}
    keep =
      stack
        ( [ keyed "keep"
          , fill (if isKept then purple.tone else raised)
          , place Start Start
          , onTap (Applying ((if isKept then Forgetting else Wanting) found.key))
          ]
            <> circle 44
        )
        [ icon
            (if isKept then "check-bold" else "plus")
            20
            (if isKept then darkInk else foreground)
            [keyed "mark", place Middle Middle]
        ]

credit :: Table -> View Msg
credit table =
  prose
    [keyed "credit"]
    3.4
    [ Words
        quietly
        ( "Notas de corte da chamada regular do Sisu "
            <> table.edition
            <> ", ampla concorrência"
            <> (if table.cutoffKind == "official" then "" else ", pela menor nota aprovada")
            <> ". Os números vêm dos"
        )
    , Words
        ([ink (legible purple.tone), onTap (Visit table.source)] <> body 400 13)
        "dados abertos do MEC"
    , Words quietly ". O corte muda de um ano para o outro."
    ]
  where
    quietly = [ink muted] <> body 400 13

detailLine :: Offer -> Text
detailLine offer = offer.degree <> ", " <> offer.shift
