module Lainbit.Mobile.Screen.Overview
  ( overview
  ) where

import Data.List (find, sortOn)
import Data.Map.Strict qualified as Map
import Data.Maybe (catMaybes, isJust, listToMaybe, mapMaybe, maybeToList)
import Data.Ord qualified as Ord
import Data.Text (Text)
import Data.Text qualified as T
import Data.Time.Calendar (Day, addDays, toGregorian)
import Lainbit.Calendar (dateOf, numberOf, shortMonthOf, weekdayOf)
import Lainbit.Curriculum (curriculum)
import Lainbit.Essay (gradeOf)
import Lainbit.Exam (Chosen (..), Ending (..), Plan (..), examName)
import Lainbit.Exam qualified as Exam
import Lainbit.Memory (Deck (..), deckOf)
import Lainbit.Mobile.Lessons
import Lainbit.Mobile.Look
import Lainbit.Mobile.Model
import Lainbit.Mobile.Pieces hiding (lookOf)
import Lainbit.Mobile.Practice (Practice (..))
import Lainbit.Mobile.Session (Session (..))
import Lainbit.Mobile.Tokens
import Lainbit.Mock (Mock (..), averageOf, hitsOf, percentOf)
import Lainbit.Progress (Progress (..))
import Lainbit.Progress qualified as Progress
import Lainbit.Questions (Answer (..), Score (..), scores)
import Lainbit.Roadmap
  ( Course (..)
  , Status (..)
  , Topic (..)
  , Track
  , suggestions
  , trackCourse
  , trackName
  )
import Lainbit.Study qualified as Study
import Lainbit.Training (Focus (OnTopic))
import Native.Runtime (Window (..))
import Native.View

overview :: Model -> View Msg
overview model =
  column
    [keyed "overview", padding 0 0 120 0]
    [ banner model
    , column
        [keyed "sheet", margin 14 gutter 0 gutter, gap 48]
        ( [todo model weak]
            <> [toward model | isStudying model Enem]
            <> [week model]
            <> [memory model deck | deck.total > 0]
            <> [shown | isStudying model Enem, shown <- maybeToList (questions model weak)]
            <> [calendar model]
            <> [tracksIn model course | course <- [Enem, Computing, CivilService], isStudying model course]
        )
    ]
  where
    weak = weakest model
    deck = deckOf model.today model.progress model.pages

flame :: Color
flame = rgb 0xff8a3d

banner :: Model -> View Msg
banner model =
  cover
    orange
    (Just (drawing "flame"))
    30
    142
    []
    [ headline orange streak
    , lead
        orange
        ("Nível " <> number level <> ". Faltam " <> thousands (next - points) <> " XP para o próximo.")
    , stack
        [ keyed "level"
        , margin 16 0 0 0
        , width (across * 0.6)
        , height 8
        , corner 4
        , fill (faded orange.front 0.16)
        ]
        [column [keyed "reached", width (across * 0.6 * share), height 8, corner 4, fill orange.front] []]
    ]
  where
    across = min 466 (model.window.across - 2 * gutter)
    points = Progress.xp model.progress
    level = Progress.levelFor points
    (start, next) = (Progress.levelStart level, Progress.levelStart (level + 1))
    share = shareOf (points - start) (next - start)
    streak = case Progress.currentStreak model.today model.progress of
      0 -> "Comece hoje"
      days -> several days "dia seguido" "dias seguidos"

shareOf :: Int -> Int -> Double
shareOf part whole
  | whole <= 0 = 0
  | otherwise = max 0 (min 1 (fromIntegral part / fromIntegral whole))

section :: Text -> [View Msg] -> View Msg
section title content = column [keyed title, gap 16] (heading title : content)

heading :: Text -> View Msg
heading = label ([keyed "heading", ink foreground, tracking (-0.025)] <> display 600 20 <> [leading 24])

tally' :: Text -> Text -> View Msg
tally' title count =
  row
    [keyed "head", gap 16]
    [ column [keyed "title", grow] [heading title]
    , label ([keyed "count", ink muted, numeric, place Start End] <> body 400 14) count
    ]

figure :: Text -> Text -> View Msg
figure strong note
  | T.length strong > 5 = column [keyed "figure", gap 4] [big, small]
  | otherwise =
      row
        [keyed "figure", gap 12]
        [big, column [keyed "beside", grow, place Start End, margin 0 0 3 0] [small]]
  where
    big = label ([keyed "strong", hug, ink foreground, numeric] <> display 600 44 <> [leading 46]) strong
    small = label ([keyed "note", ink muted] <> body 400 16 <> [leading 24]) note

data Errand = Errand
  { key :: Text
  , hue :: Tone
  , picture :: Text
  , title :: Text
  , fact :: Text
  , msg :: Msg
  }

todo :: Model -> [Score] -> View Msg
todo model weak =
  section
    "Para hoje"
    [ if null errands
        then label ([keyed "done", ink muted] <> copyText) "Nada pendente por hoje. Bom descanso."
        else column [keyed "errands", gap 8] (map errandRow errands)
    ]
  where
    errands = catMaybes [cards, plan, next, practice]
    due = length model.session.queue
    cards
      | due == 0 = Nothing
      | otherwise =
          Just
            Errand
              { key = "cards"
              , hue = purple
              , picture = drawing "cards"
              , title = "Revisar cartões"
              , fact = several due "cartão esperando" "cartões esperando"
              , msg = Tab Review
              }
    items
      | isStudying model Enem && isJust model.exam.started = Exam.itemsOf model.exam
      | otherwise = []
    finished = length (filter (Exam.isDone model.today model.progress model.exam) items)
    plan
      | finished >= length items = Nothing
      | otherwise =
          Just
            Errand
              { key = "plan"
              , hue = orange
              , picture = drawing "sheet"
              , title = "Plano do vestibular"
              , fact = number finished <> " de " <> number (length items) <> " feitas"
              , msg = Tab (Vestibular Today)
              }
    next
      | not (null items) = Nothing
      | otherwise = suggestion <$> find (isStudying model . trackCourse . (.track)) offers
    offers =
      suggestions
        (Progress.learnedTopics model.progress)
        (Progress.topicsInProgress model.progress)
        curriculum
    suggestion topic =
      Errand
        { key = "next"
        , hue = toneOf topic.track
        , picture = art topic.track
        , title = "Estudar " <> topic.title
        , fact = "Próximo assunto"
        , msg = Go (Discipline topic.slug)
        }
    practice = do
      score <- listToMaybe weak
      topic <- Study.topicAt score.slug
      pure
        Errand
          { key = "practice"
          , hue = toneOf topic.track
          , picture = art topic.track
          , title = "Treinar " <> topic.title
          , fact = "Você acertou " <> number score.right <> " de " <> number score.total
          , msg = Practise (OnTopic topic.slug)
          }

errandRow :: Errand -> View Msg
errandRow errand =
  row
    [keyed errand.key, padding 12 0 12 0, gap 20, onTap errand.msg]
    [ stack
        ([keyed "ring", stroke 2 (faded errand.hue.tone 0.4)] <> circle 76)
        [ stack
            ([keyed "disc", place Middle Middle, fill errand.hue.tone] <> circle 64)
            [image [keyed "art", width 60, height 60, contain, place Middle End] errand.picture]
        ]
    , column
        [keyed "words", grow, gap 4]
        [ label ([keyed "title", single, ink foreground] <> display 600 18 <> [leading 21.6]) errand.title
        , label ([keyed "fact", ink muted] <> body 400 14) errand.fact
        ]
    ]

toward :: Model -> View Msg
toward model =
  section
    "Rumo à prova"
    [ countdown
    , column
        [keyed "syllabus", margin 8 0 0 0, gap 8]
        [ meter "meter" across 10 flame (shareOf learned (length topics))
        , label
            ([keyed "count", ink muted] <> body 400 14)
            (number learned <> " de " <> number (length topics) <> " assuntos aprendidos")
        ]
    ]
  where
    across = model.window.across - 2 * gutter
    topics = filter ((== Enem) . trackCourse . (.track)) curriculum
    learned = length (filter (Exam.isFinished model.progress) topics)
    countdown
      | Nothing <- model.exam.started =
          invite "Monte seu plano para ver quanto falta até a prova." "Montar o plano"
      | Just exam <- Exam.nextExam model.today model.exam
      , Just day <- exam.date =
          case Exam.daysUntil model.today model.exam of
            Just 0 -> said ("O " <> nameOf exam <> " é hoje. Boa prova.")
            Just 1 -> said ("O " <> nameOf exam <> " é amanhã.")
            left ->
              column
                [keyed "countdown", gap 12]
                [ figure
                    (foldMap number left)
                    ("dias até o " <> nameOf exam <> ", em " <> dated day)
                , said pace
                ]
      | otherwise = invite "Coloque a data da prova para ver quantos dias faltam." "Colocar a data"
    nameOf exam
      | T.null exam.label = examName exam.board
      | otherwise = exam.label
    pace = case Exam.finishing model.today model.progress model.exam of
      Covered day
        | day < model.today -> "Você já passou por todos os assuntos. Agora é revisar e treinar."
        | otherwise -> "Nesse ritmo, você vê todos os assuntos até " <> dated day <> "."
      Missing left ->
        several left "assunto ficaria" "assuntos ficariam"
          <> " de fora até a prova. Um pouco mais de tempo por dia resolve."
    dated day
      | yearOf day == yearOf model.today = dateOf day
      | otherwise = dateOf day <> " de " <> T.pack (show (yearOf day))
    yearOf day = let (year, _, _) = toGregorian day in year
    said = label ([keyed "line", ink (faded foreground 0.8)] <> body 400 16 <> [leading 24])
    invite line' action =
      column
        [keyed "invite", padding 16 24 16 24, gap 12, corner 20, fill panel]
        [ said line'
        , button
            ( [ keyed "action"
              , hug
              , padding 11 20 11 20
              , corner radius.card
              , fill raised
              , ink foreground
              , onTap (Go (Vestibular Setup))
              ]
                <> actionText
            )
            action
        ]

meter :: Text -> Double -> Double -> Color -> Double -> View Msg
meter name across down color share =
  stack
    [keyed name, wide, height down, corner (down / 2), fill raised]
    [ column [keyed "reached", width (across * share), height down, corner (down / 2), fill color] []
    | share > 0
    ]

week :: Model -> View Msg
week model =
  section
    "Esta semana"
    [ row [keyed "strip", hug, gap 12, unclip] (map cell recent)
    , figure (number done <> " de 7 dias") versus
    ]
  where
    recent = [addDays (negate ago) model.today | ago <- [6, 5 .. 0]]
    studied days = length (filter ((> 0) . Study.activityOn model.progress) days)
    done = studied recent
    versus = case done - studied (map (addDays (-7)) recent) of
      0 -> "igual à semana passada"
      more
        | more > 0 -> number more <> " a mais que a semana passada"
        | otherwise -> number (negate more) <> " a menos que a semana passada"
    cell day =
      column
        [keyed (T.pack (show day)), hug, gap 4]
        [ stack
            ([keyed "ring"] <> circle 40 <> [stroke 2 flame | day == model.today])
            [ column
                ( [ keyed "dot"
                  , place Middle Middle
                  , fill (if Study.activityOn model.progress day > 0 then flame else raised)
                  ]
                    <> circle 32
                )
                []
            ]
        , label
            ( [ keyed "letter"
              , width 40
              , centered
              , ink (if day == model.today then foreground else muted)
              ]
                <> body (if day == model.today then 600 else 400) 12
            )
            (T.take 1 (weekdayOf day))
        ]

memory :: Model -> Deck -> View Msg
memory model deck =
  section
    "Sua memória"
    ( [ case deck.retention of
          Just percent -> figure (number percent <> "%") "de chance de lembrar hoje"
          Nothing -> soft "Revise alguns cartões para ver quanto você lembra."
      , row
          [keyed "piles", padding 12 0 0 0, gap 12]
          [ pile "Novos" (rgb 0xb9b2d6) deck.unseen
          , pile "Fixando" (rgb 0xffd04f) deck.young
          , pile "Firmes" (rgb 0x84dfb8) deck.mature
          ]
      ]
        <> [ soft
               ( several reviews "revisão feita" "revisões feitas"
                   <> ", "
                   <> several deck.lapses "esquecimento" "esquecimentos"
               )
           | reviews > 0
           ]
        <> [ahead deck.forecast | sum deck.forecast > 0]
    )
  where
    reviews = model.progress.reviews
    soft = label ([keyed "soft", ink muted] <> body 400 14 <> [leading 21])

pile :: Text -> Color -> Int -> View Msg
pile name color amount =
  row
    [keyed name, grow, gap 14, unclip]
    [ stack
        [keyed "cards", width 40, height 56, unclip]
        [ column
            ( [keyed (number index), width 36, height 50, corner 8, margin (4 + down) 0 0 (2 + across)]
                <> ( if amount == 0
                       then [dashed 2 line]
                       else [fill color, stroke 2 (mix color (rgb 0x000000) 0.7), turned turn]
                   )
            )
            []
        | (index, (across, down, turn)) <- zip [0 ..] (take layers [(0, 0, -4), (4, -4, 5), (-3, -8, -9)])
        ]
    , column
        [keyed "words", grow]
        [ label
            ([keyed "amount", ink foreground, numeric] <> display 600 28 <> [leading 30])
            (thousands amount)
        , label ([keyed "name", ink muted, single] <> body 400 14) name
        ]
    ]
  where
    layers
      | amount < 5 = 1
      | amount < 30 = 2
      | otherwise = 3

ahead :: [Int] -> View Msg
ahead counts =
  column
    [keyed "ahead", margin 8 0 0 0, gap 8]
    [ label ([keyed "heading", ink foreground] <> display 600 15) "Próximas 2 semanas"
    , row [keyed "bars", height 120, gap 4] (zipWith bar [0 :: Int ..] counts)
    , column [keyed "axis-line", wide, height 1, fill line] []
    , row
        [keyed "axis"]
        [ label ([keyed "from", grow, ink muted] <> body 400 12) "hoje"
        , label ([keyed "to", hug, ink muted] <> body 400 12) ("em " <> number (length counts - 1) <> " dias")
        ]
    ]
  where
    highest = max 1 (maximum (0 : counts))
    bar offset amount =
      column
        [keyed (number offset), grow, place Start End]
        ( [ label
              ([keyed "value", wide, centered, ink muted, numeric, margin 0 0 2 0] <> body 400 11 <> [leading 14])
              (number amount)
          | amount > 0 && (offset == 0 || amount == highest)
          ]
            <> [ column
                   [ keyed "bar"
                   , wide
                   , height (max 4 (100 * shareOf amount highest))
                   , corner 4
                   , fill (if offset == 0 then flame else mix flame raised 0.7)
                   ]
                   []
               | amount > 0
               ]
        )

weakest :: Model -> [Score]
weakest model = take 3 (filter (\score -> score.total >= 2 && score.right < score.total) (scores entrance))
  where
    entrance = Map.filter (any isEntrance . (.topics)) model.practice.answers
    isEntrance slug = fmap (trackCourse . (.track)) (Study.topicAt slug) == Just Enem

questions :: Model -> [Score] -> Maybe (View Msg)
questions model weak
  | total == 0 && null facts = Nothing
  | otherwise =
      Just $
        section
          "Questões"
          ( [ figure
                (number (right * 100 `div` total) <> "%")
                ("de acerto em " <> several total "questão" "questões")
            | total > 0
            ]
              <> [row [keyed "facts", hug, gap 48] (map fact facts) | not (null facts)]
              <> [ column
                     [keyed "weak", gap 8]
                     (label ([keyed "heading", ink foreground] <> display 600 15) "Onde você mais erra" : map weakRow weak)
                 | not (null weak)
                 ]
          )
  where
    answers = Map.elems model.practice.answers
    total = length answers
    right = length (filter (.right) answers)
    grades = mapMaybe gradeOf model.exam.essays
    latest = listToMaybe (sortOn (Ord.Down . (.day)) (filter ((> 0) . hitsOf) model.exam.mocks))
    facts =
      catMaybes
        [ (\mock -> ("Último simulado", maybe (number (percentOf mock) <> "%") number (averageOf mock)))
            <$> latest
        , ("Média na redação", number (sum grades `div` max 1 (length grades))) <$ listToMaybe grades
        ]
    fact (name, value) =
      column
        [keyed name, hug, gap 4]
        [ label ([keyed "name", ink muted] <> body 400 14) name
        , label ([keyed "value", ink foreground, numeric] <> display 600 24) value
        ]
    across = model.window.across - 2 * gutter
    weakRow score =
      column
        [keyed score.slug, padding 8 0 8 0, gap 8, onTap (Practise (OnTopic score.slug))]
        [ row
            [keyed "words", gap 16]
            [ label
                ([keyed "name", grow, single, ink foreground] <> copyText)
                (maybe score.slug (.title) (Study.topicAt score.slug))
            , label
                ([keyed "hits", hug, ink muted, numeric] <> body 400 13)
                (number score.right <> " de " <> number score.total)
            ]
        , meter "meter" across 8 danger (shareOf score.right score.total)
        ]

calendar :: Model -> View Msg
calendar model =
  column
    [keyed "calendar", gap 16]
    [ tally' "Seus dias de estudo" (several active "dia estudado" "dias estudados" <> " em 6 meses")
    , row
        [keyed "body", gap 8]
        [ stack
            [keyed "weekdays", width 26, height (spanOf 7), margin (side + 8) 0 0 0, unclip]
            [ label
                ( [keyed name, hug, single, ink muted, margin (spanOf index - 2) 0 0 0]
                    <> body 400 11
                    <> [leading 14]
                )
                name
            | (index, name) <- [(0, "seg"), (2, "qua"), (4, "sex")]
            ]
        , column
            [keyed "grid", hug, gap 8, unclip]
            [ stack
                [keyed "months", width across, height side, unclip]
                (concat (zipWith3 month [0 ..] weeks (Nothing : map Just weeks)))
            , row [keyed "weeks", hug, gap between, unclip] (map weekColumn weeks)
            ]
        ]
    , row
        [keyed "legend", hug, gap 4, place End Start]
        ( [note "Menos"]
            <> [ column
                   [ keyed ("heat-" <> number level)
                   , width 12
                   , height 12
                   , corner 4
                   , place Middle Middle
                   , fill (heatColor level)
                   ]
                   []
               | level <- [0 .. 4]
               ]
            <> [note "Mais"]
        )
    ]
  where
    days = Study.heatmapDays model.today
    active = length (filter ((> 0) . Study.activityOn model.progress) days)
    weeks = chunked days
    amount = length weeks
    between = 3
    side =
      max 9 . min 22 $
        (model.window.across - 2 * gutter - 34 - fromIntegral (amount - 1) * between) / fromIntegral amount
    across = spanOf amount - between
    spanOf :: Int -> Double
    spanOf cells = fromIntegral cells * (side + between)
    note name = label ([keyed name, hug, ink muted, margin 0 4 0 4] <> body 400 12) name
    weekColumn week' =
      column
        [keyed (foldMap (T.pack . show) (listToMaybe week')), hug, place Start Start, gap between]
        (map cell week')
    cell day =
      column
        ( [ keyed (T.pack (show day))
          , width side
          , height side
          , corner (side / 3)
          , fill (heatColor (Study.heat (Study.activityOn model.progress day)))
          ]
            <> [stroke 1.5 foreground | day == model.today]
        )
        []
    month :: Int -> [Day] -> Maybe [Day] -> [View Msg]
    month index week' before =
      [ label
          ( [ keyed (number index)
            , hug
            , single
            , ink muted
            , margin 0 0 0 (spanOf index)
            ]
              <> body 400 11
              <> [leading side]
          )
          (shortMonthOf day)
      | day <- maybeToList (listToMaybe week')
      , maybe (numberOf day <= 7) ((/= shortMonthOf day) . shortMonthOf) (before >>= listToMaybe)
      , index <= amount - 2
      ]

chunked :: [a] -> [[a]]
chunked = \case
  [] -> []
  rest -> let (now, later) = splitAt 7 rest in now : chunked later

heatColor :: Int -> Color
heatColor = \case
  0 -> raised
  1 -> mix flame raised 0.35
  2 -> mix flame raised 0.6
  3 -> mix flame raised 0.82
  _ -> rgb 0xff7a2b

tracksIn :: Model -> Course -> View Msg
tracksIn model course =
  column
    [keyed ("course-" <> title), gap 12]
    ( tally' title (outOf (concatMap Study.topicsOf tracks))
        : map trackRow tracks
    )
  where
    title = case course of
      Enem -> "ENEM"
      Computing -> "Computação"
      CivilService -> "Concursos"
    tracks = [track | track <- [minBound .. maxBound], trackCourse track == course]
    learnedIn = length . filter ((== Learned) . statusOf model)
    outOf topics = number (learnedIn topics) <> " de " <> number (length topics)
    place' :: Track -> Msg
    place' track = case course of
      Enem -> Tab (Vestibular Subjects)
      Computing -> Go (Areas (Just track))
      CivilService -> Tab (Careers track)
    trackRow track =
      column
        [keyed (trackKey track), padding 4 0 4 0, gap 8, onTap (place' track)]
        [ row
            [keyed "words", gap 12]
            [ label ([keyed "name", grow, single, ink foreground] <> copyText) (trackName track)
            , label ([keyed "count", hug, ink muted, numeric] <> body 400 13) (outOf topics)
            ]
        , row
            [keyed "segments", gap (if length topics > 20 then 2 else 4)]
            [ column
                [ keyed (number index)
                , grow
                , height 10
                , corner 5
                , fill (if index <= learnedIn topics then (toneOf track).tone else raised)
                ]
                []
            | index <- [1 .. length topics]
            ]
        ]
      where
        topics = Study.topicsOf track
