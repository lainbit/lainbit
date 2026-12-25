module Lainbit.Mobile.Screen.Drills
  ( drills
  , drillMenu
  ) where

import Data.List (find, sortOn)
import Data.Map.Strict qualified as Map
import Data.Maybe (catMaybes, fromMaybe, isJust, isNothing, listToMaybe, maybeToList)
import Data.Ord qualified as Ord
import Data.Text (Text)
import Lainbit.Drills
import Lainbit.Mobile.Drilling (Drilling (..), Step (..), deskFor, filtersFor)
import Lainbit.Mobile.Look
import Lainbit.Mobile.Menu
import Lainbit.Mobile.Model
import Lainbit.Mobile.Pieces hiding (lookOf)
import Lainbit.Mobile.Practice (Practice (..))
import Lainbit.Mobile.Screen.Drills.Subjects
import Lainbit.Mobile.Screen.Exam.Desk (wrapped)
import Lainbit.Mobile.Screen.Quiz
import Lainbit.Mobile.Tokens
import Lainbit.Questions (Answer (..), Question (..), Score (..), placeOf, scores)
import Lainbit.Questions qualified as Questions
import Native.View

drills :: Model -> Maybe Deal -> View Msg
drills model = maybe (lobby model) (training model)

lobby :: Model -> View Msg
lobby model =
  column
    [keyed "drills", padding 0 0 120 0]
    [ courthouse (sum (map (.count) booklets)) (length booklets)
    , column
        [keyed "sheet", margin 0 gutter 0 gutter, gap 40]
        ( [goal model.today mine]
            <> [section "Para você agora" [tilesOf False onward] | not (null onward)]
            <> [ column
                   [keyed "chooser"]
                   ( [ label ([keyed "heading", ink foreground] <> headingText) "Escolha a disciplina"
                     , filterRow model Anything
                     ]
                       <> maybeToList (missingNote model Anything)
                       <> [column [keyed "groups", gap 40, margin 24 0 0 0] (concatMap grouped groups)]
                   )
               , credit (map fst (bancasIn desk booklets))
               ]
        )
    ]
  where
    drilling = model.drilling
    booklets = drilling.booklets
    desk = deskFor model.today Anything drilling
    mine = careerAnswers model.practice.answers
    marks = scores mine
    counts = tallied (scope desk booklets)
    countOf slug = Map.findWithDefault 0 slug counts
    missed = Map.size (missedIn Anything mine)
    latest = listToMaybe (sortOn (Ord.Down . (.day)) (Map.elems mine)) >>= listToMaybe . (.topics)
    weakest =
      find
        (\score -> Just score.slug /= latest && score.total >= 2 && score.right * 10 < score.total * 7)
        marks
    onward =
      catMaybes
        [ renamed "Continuar " <$> latest
        , if missed == 0
            then Nothing
            else
              Just
                Tile
                  { look = retaking
                  , title = "Refazer erradas"
                  , fact = several missed "questão" "questões" <> " para acertar"
                  , deal = Mistakes
                  }
        , renamed "Reforçar " . (.slug) <$> weakest
        ]
    renamed verb slug =
      Tile {look = lookOf slug, title = verb <> titleOf slug, fact = hitsOf slug, deal = About slug}
    hitsOf slug = foldMap hits (find ((== slug) . (.slug)) marks)
    factOf slug = maybe (several (countOf slug) "questão" "questões") hits (find ((== slug) . (.slug)) marks)
    grouped :: Group -> [View Msg]
    grouped group =
      [ column
          [keyed group.name, gap 20]
          [ label ([keyed "name", ink muted] <> body 600 16) group.name
          , tilesOf group.isMixed [tileOf slug (factOf slug) | slug <- sortOn (Ord.Down . countOf) shown]
          ]
      | not (null shown)
      ]
      where
        shown = filter ((> 0) . countOf) group.slugs

hits :: Score -> Text
hits score = "Acertou " <> number score.right <> " de " <> number score.total

section :: Text -> [View Msg] -> View Msg
section title content =
  column
    [keyed title, gap 20]
    (label ([keyed "heading", ink foreground] <> headingText) title : content)

credit :: [Text] -> View Msg
credit bancas =
  label
    ([keyed "credit", ink muted] <> body 400 14 <> [leading 21])
    ("Provas e gabaritos oficiais de " <> listed bancas <> ".")

courthouse :: Int -> Int -> View Msg
courthouse total papers =
  stack
    [keyed "cover", wide, least 340, fill blue.air, margin 0 0 26 0]
    ( [ image [keyed "land", wide, tall, land 302.4 112.4, alpha 0.7] "scenery/blue-small.webp"
      , column
          [keyed "words", wide, padding 30 20 176 20]
          [ label
              ( [keyed "total", ink blue.front, leading 61, tracking (-0.035), numeric, margin 0 0 0 (-3)]
                  <> display 800 64
              )
              (thousands total)
          , label
              ([keyed "headline", ink blue.front, leading 25.2, tracking (-0.025)] <> display 700 24)
              "questões de concursos"
          , label
              ([keyed "papers", ink blue.front, margin 10 0 0 0] <> body 500 16 <> [leading 23.2])
              (thousands papers <> " provas com gabarito oficial")
          ]
      ]
        <> map
          standing
          [ Piece' "far" "CivilService" 12 154 46 58 16
          , Piece' "high" "cards" 292 160 58 64 (-14)
          , Piece' "temple" "History" 84 26 196 232 0
          , Piece' "scales" "Courts" 0 8 108 132 0
          , Piece' "bear" "" 230 0 122 126 0
          , Piece' "near" "CivilService" 364 100 52 70 (-22)
          ]
    )
  where
    scaled = (* 0.62)
    standing (Piece' name shown right bottom across down turn) =
      image
        ( [ keyed name
          , width (scaled across)
          , height (scaled down)
          , contain
          , place End End
          , margin 0 (8 + scaled right) (18 + scaled bottom) 0
          ]
            <> [turned turn | turn /= 0]
        )
        (if shown == "" then drawing "bit" else propOf shown)

data Piece' = Piece' Text Text Double Double Double Double Double

training :: Model -> Deal -> View Msg
training model deal =
  column
    [keyed "drill-training", padding 0 0 120 0]
    [ banner look name progress
    , column
        [keyed "sheet", margin 0 gutter 0 gutter]
        ( [ filterRow model deal
          , column [keyed "today", margin 18 0 0 0] [goalBar model.today mine]
          ]
            <> maybeToList (missingNote model deal)
            <> [stage]
        )
    ]
  where
    drilling = model.drilling
    desk = deskFor model.today deal drilling
    mine = careerAnswers model.practice.answers
    here = scope desk drilling.booklets
    done = sum (Map.elems (answeredIn desk mine here))
    inScope = sum (map (countIn deal) here)
    look = dressing deal
    name = case deal of
      Mistakes -> "Refazer erradas"
      Anything -> "Tudo misturado"
      About slug -> titleOf slug
    progress
      | desk.onlyMissed && done > 0 = several done "questão" "questões" <> " para refazer"
      | desk.onlyMissed = "Nada para refazer"
      | done > 0 = thousands done <> " de " <> several inScope "questão respondida" "questões respondidas"
      | otherwise =
          several inScope "questão" "questões"
            <> ( if isJust (examHere desk drilling.booklets)
                   then ", na ordem da prova"
                   else ", provas recentes primeiro"
               )
    stage = case drilling.stream of
      Just stream | Just question <- facing stream -> asked stream question
      _ ->
        column
          [keyed "nothing", margin 32 0 0 0, gap 16]
          ( label
              ([keyed "line", ink foreground] <> copyText)
              (if desk.onlyMissed then "Nenhuma errada por aqui. Boa!" else "Nenhuma questão com esses filtros.")
              : [softly "clear" "Limpar filtros" (Drill (Filtering unfiltered)) | isFiltered desk.filters]
          )
    asked stream question =
      quiz
        model
        Quiz
          { hue = look.hue
          , question
          , title = if isJust (topicOf deal) then Nothing else titleOf <$> listToMaybe question.topics
          , origin = placed question
          , picked = stream.picked
          , isTurning = stream.isTurning
          , reply = Drill . Reply
          , next = Drill Next
          , card = Drill Carding
          , skipping = row [keyed "skipping"] [softly "skip" "Pular" (Drill Next)]
          }
    placed question = placeOf question <> foldMap ((", " <>) . (.banca)) question.origin

dressing :: Deal -> Look
dressing = \case
  Mistakes -> retaking
  Anything -> mixing
  About slug -> lookOf slug

banner :: Look -> Text -> Text -> View Msg
banner look name progress =
  stack
    [keyed "cover", wide, least 236, fill look.hue.air, margin 0 0 28 0]
    [ image
        [keyed "land", wide, tall, land 302.4 112.4, alpha 0.7]
        ("scenery/" <> look.hue.scene <> "-small.webp")
    , column
        [keyed "words", wide, padding 22 20 142 20]
        [ row
            [keyed "back", hug, gap 2, margin 0 0 10 (-5), onTap (Go (Drills Nothing))]
            [ icon "chevron-right" 18 look.hue.front [keyed "chevron", turned 180]
            , label ([keyed "name", ink look.hue.front] <> body 500 15) "Disciplinas"
            ]
        , headline look.hue name
        , lead look.hue progress
        ]
    , image [keyed "prop", width 104, height 105, contain, place End End, margin 0 10 20 0] look.picture
    , image [keyed "bit", width 71, height 73, contain, place End End, margin 0 102 16 0] (drawing "bit")
    ]

filterRow :: Model -> Deal -> View Msg
filterRow model deal =
  wrapped
    "filters"
    10
    ( [ chooser "Banca" (isJust filters.banca) (fromMaybe "Todas" filters.banca) ByBanca
      , chooser "Ano" (filters.since /= Ever) (sinceName filters.since) BySince
      , chooser "Prova" (isJust exam) (fromMaybe "Todas" (exam >>= examName)) ByExam
      ]
        <> [modes | isTraining, missed > 0 || desk.onlyMissed]
        <> [ column
               [keyed "clear", hug, margin 12 0 0 0]
               [ label ([keyed "space", leading 17] <> body 500 13) " "
               , label
                   ( [keyed "name", hug, padding 14 8 0 8, ink muted, onTap (Drill (Filtering unfiltered))]
                       <> body 500 15
                   )
                   "Limpar"
               ]
           | isFiltered filters
           ]
    )
  where
    drilling = model.drilling
    desk = deskFor model.today deal drilling
    filters = desk.filters
    hue = if isTraining then (dressing deal).hue else blue
    exam = examHere desk drilling.booklets
    examName code = (.name) <$> find ((== code) . (.exam)) drilling.booklets
    isTraining = case model.screens of
      Drills (Just Mistakes) : _ -> False
      Drills (Just _) : _ -> True
      _ -> False
    missed = Map.size (missedIn deal (careerAnswers model.practice.answers))
    named name content =
      column
        [keyed name, hug, gap 6, margin 12 0 0 0]
        [label ([keyed "label", ink muted, padding 0 2 0 2, leading 17] <> body 500 13) name, content]
    chooser name isSet content choice =
      named name $
        trigger
          "trigger"
          (if isSet then darkInk else foreground)
          [least 40, fill (if isSet then hue.tone else panel)]
          content
          (Choose . CareerMenu choice)
    modes =
      named "Mostrar" $
        row
          [keyed "modes", hug, height 40, pad 3, gap 3, corner 13, fill panel]
          [ mode False "Todas"
          , mode True ("Que errei (" <> number missed <> ")")
          ]
    mode isMissed content =
      label
        ( [keyed content, hug, single, padding 6 13 6 13, corner 10, onTap (Drill (Retaking isMissed))]
            <> ( if desk.onlyMissed == isMissed
                   then [fill (if isMissed then hue.tone else line), ink (if isMissed then darkInk else foreground)]
                   else [ink muted]
               )
            <> body 500 15
            <> [leading 22]
        )
        content

missingNote :: Model -> Deal -> Maybe (View Msg)
missingNote model deal = case desk.filters.exam of
  Just wantedExam
    | Nothing <- examHere desk booklets ->
        Just $
          label
            ([keyed "missing", ink muted, margin 14 0 14 0] <> body 400 14 <> [leading 21])
            ( foldMap (.name) (find ((== wantedExam) . (.exam)) booklets)
                <> " não tem questões daqui com esses filtros. Mostrando as outras provas."
            )
  _ -> Nothing
  where
    booklets = model.drilling.booklets
    desk = deskFor model.today deal model.drilling

sinceName :: Since -> Text
sinceName = \case
  Ever -> "Todos"
  TwoYears -> "Últimos 2 anos"
  FiveYears -> "Últimos 5 anos"

drillMenu :: Model -> CareerChoice -> Contact -> [View Msg]
drillMenu model choice at = case choice of
  ByTeacher _ -> []
  BySince ->
    menu
      model
      Start
      220
      at
      [ Entry
          { key = sinceName since
          , name = sinceName since
          , count = Nothing
          , chosen = filters.since == since
          , msg = pick filters {since}
          }
      | since <- [minBound .. maxBound]
      ]
  ByBanca ->
    menu model Start 280 at $
      every (isNothing filters.banca) (pick (from Nothing Nothing))
        : [ Entry
              { key = banca
              , name = banca
              , count = Just amount
              , chosen = filters.banca == Just banca
              , msg = pick (from (Just banca) Nothing)
              }
          | (banca, amount) <- bancasIn desk booklets
          ]
  ByExam ->
    menu model Start 360 at $
      every (isNothing filters.exam) (pick (from filters.banca Nothing))
        : [ Entry
              { key = code
              , name
              , count = Just amount
              , chosen = filters.exam == Just code
              , msg = pick (from filters.banca (Just code))
              }
          | (code, name, amount) <- examsIn desk booklets
          ]
  where
    deal = case model.screens of
      Drills here : _ -> fromMaybe Anything here
      _ -> Anything
    booklets = model.drilling.booklets
    desk = deskFor model.today deal model.drilling
    filters :: Filters
    filters = filtersFor deal model.drilling
    pick = Drill . Filtering
    from banca exam = Filters {banca, since = filters.since, exam}
    every chosen msg = Entry {key = "all", name = "Todas", count = Nothing, chosen, msg}
