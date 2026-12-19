module Lainbit.Mobile.Screen.Exam.Desk
  ( Errand (..)
  , errandOf
  , opening
  , strip
  , sliding
  , filterChip
  , boardChip
  , areaTone
  , wrapped
  , tool
  , fading
  , logo
  , hourChoice
  , examMenu
  , counted
  , andList
  , waitOf
  , spentOn
  ) where

import Data.List (find, sort)
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import Data.Time.Calendar (Day, fromGregorian, gregorianMonthLength, toGregorian)
import Lainbit.Calendar (monthName)
import Lainbit.Exam
  ( Board (..)
  , Change (..)
  , Item (..)
  , Kept (..)
  , Plan (..)
  , Task (..)
  , Weight (..)
  )
import Lainbit.Exam qualified as Exam
import Lainbit.Mobile.Look
import Lainbit.Mobile.Menu
import Lainbit.Mobile.Model
import Lainbit.Mobile.Pieces
import Lainbit.Mobile.Tokens
import Lainbit.Paper (Area (..))
import Lainbit.Roadmap (Slug, Topic (..), trackName)
import Lainbit.Study qualified as Study
import Lainbit.Training (Focus (..), Subject (..), subjects)
import Native.View

data Errand = Errand
  { hue :: Tone
  , picture :: Text
  , title :: Text
  , kind :: Text
  , notes :: [Text]
  , target :: Msg
  , act :: Text
  }

errandOf :: Model -> Item -> Errand
errandOf model item = case item.task of
  Study track slug goals ->
    (toned track)
      { title = titleOf slug
      , kind = trackName track
      , notes = goals
      , target = Go (Discipline slug)
      }
  Recall track slug _ ->
    (toned track)
      { title = titleOf slug
      , kind = "Revisão"
      , notes = [recallNote (maybe 0 (.times) (Map.lookup slug model.exam.kept))]
      , target = Go (Discipline slug)
      , act = "Revisar"
      }
  Compose ->
    Errand
      { hue = coral
      , picture = drawing "Writing"
      , title = "Redação da semana"
      , kind = "Redação"
      , notes = ["Um tema, uma hora, sem parar."]
      , target = Go (Vestibular Essays)
      , act = "Escolher o tema"
      }
  Rehearse ->
    Errand
      { hue = orange
      , picture = drawing "flame"
      , title = "Uma prova antiga"
      , kind = "Simulado"
      , notes = ["Com tempo marcado e sem consulta. Depois anote os acertos."]
      , target = Go (Vestibular Mocks)
      , act = "Escolher a prova"
      }
  Practice track ->
    (toned track)
      { title = "Questões de " <> trackName track
      , kind = "Treino"
      , notes = ["De provas antigas, refazendo as que errar."]
      , target = maybe (Go (Vestibular Questions)) (Practise . OnSubject) (subjectFor track)
      , act = "Achar questões"
      }
  where
    titleOf slug = maybe slug (.title) (Study.topicAt slug)
    subjectFor track = find ((== track) . (.track)) (subjects Inep)
    toned track =
      Errand
        { hue = toneOf track
        , picture = art track
        , title = ""
        , kind = ""
        , notes = []
        , target = Close
        , act = "Começar"
        }

recallNote :: Int -> Text
recallNote = \case
  0 -> "Conte o que lembra sem olhar e faça 5 questões fáceis."
  1 -> "Explique em voz alta e faça 5 questões de prova."
  _ -> "Faça 5 questões de prova, misturadas com outro assunto."

opening :: Tone -> Text -> Maybe Text -> Text -> Text -> [View Msg] -> View Msg
opening hue picture greeting title text buttons =
  cover
    hue
    (Just picture)
    30
    142
    []
    ( [ label ([keyed "greeting", ink hue.front, margin 0 0 8 0] <> body 600 17 <> [leading 20.4]) hello
      | Just hello <- [greeting]
      ]
        <> [ label
               ( [keyed "headline", balance, ink hue.front, leading 33, tracking (-0.025)]
                   <> display 800 33
               )
               title
           ]
        <> [lead hue text | not (T.null text)]
        <> [actions buttons | not (null buttons)]
    )

strip :: Corner -> View Msg
strip here =
  slide
    [keyed "strip", wide, margin 0 0 18 0]
    ( row
        [keyed "inside", hug, gap 2, padding 0 12 0 12]
        ( map
            link
            [ (Today, "Hoje")
            , (Week, "Semana")
            , (Subjects, "Matérias")
            , (Essays, "Redação")
            , (Mocks, "Simulados")
            , (Questions, "Questões")
            , (Sisu, "Sisu")
            , (Dates, "Datas")
            ]
        )
    )
  where
    link (corner', name) =
      label
        ( [ keyed name
          , padding 9 10 9 10
          , corner radius.control
          , ink (if corner' == here then foreground else muted)
          , onTap (Tab (Vestibular corner'))
          ]
            <> (if corner' == here then [fill raised, reveal] else [])
            <> body 600 14.5
        )
        name

sliding :: Text -> [View Msg] -> View Msg
sliding name = slide [keyed name, wide] . row [keyed "inside", hug, gap 8, padding 0 20 0 20]

wrapped :: Text -> Double -> [View msg] -> View msg
wrapped name between = flow [keyed name, gap between, margin 0 (-between) (-between) 0]

tool :: Text -> Bool -> Text -> Msg -> View Msg
tool key isMain content msg =
  button
    ( [keyed key, hug, corner radius.card, onTap msg]
        <> ( if isMain
               then [padding 11 20 11 20, fill accent, ink darkInk] <> actionText
               else [padding 11 10 11 10, ink muted] <> body 500 15
           )
    )
    content

fading :: Bool -> View msg -> View msg
fading isReady view = view {props = view.props <> [Alpha (if isReady then 1 else 0.5)]}

filterChip :: Text -> Tone -> Bool -> Msg -> View Msg
filterChip name hue active msg =
  label
    ( [keyed name, hug, single, padding 8 14 8 14, onTap msg]
        <> chipLook hue active
        <> body 600 15
    )
    name

boardChip :: Text -> Board -> Bool -> Msg -> View Msg
boardChip name board active msg =
  row
    ( [keyed name, hug, gap 12, padding 7 18 7 7, onTap msg]
        <> chipLook green active
    )
    [ logo board 58 36
    , label
        ([keyed "name", single, ink (if active then darkInk else foreground)] <> actionText)
        name
    ]

chipLook :: Tone -> Bool -> [Attr Msg]
chipLook hue active =
  [corner 14, fill (if active then hue.tone else panel), ink (if active then darkInk else foreground)]

areaTone :: Area -> Tone
areaTone = \case
  Letters -> yellow
  Humanities -> orange
  Nature -> green
  Numeracy -> blue

logo :: Board -> Double -> Double -> View msg
logo board across down =
  stack
    [ keyed "logo"
    , width across
    , height down
    , corner 9
    , fill (if board == Other then faded foreground 0.12 else rgb 0xffffff)
    ]
    [ case fileOf board of
        Just file -> image [keyed "mark", wide, tall, contain, padding 5 8 5 8] ("exams/" <> file <> ".png")
        Nothing ->
          row
            [keyed "bubbles", hug, place Middle Middle, gap 6]
            [ column
                ([keyed (number index), if index == 1 then fill foreground else stroke 2 foreground] <> circle 11)
                []
            | index <- [0 :: Int .. 2]
            ]
    ]

fileOf :: Board -> Maybe Text
fileOf = \case
  Inep -> Just "enem"
  Fuvest -> Just "fuvest"
  Unicamp -> Just "unicamp"
  Unesp -> Just "unesp"
  Other -> Nothing

hourChoice :: Model -> Int -> View Msg
hourChoice model weekday =
  trigger
    "hours"
    muted
    [margin 0 (-8) 0 0]
    (spentOn (minutesAt model weekday))
    (Choose . ExamMenu (Hours weekday))

minutesAt :: Model -> Int -> Int
minutesAt model weekday = sum (take 1 (drop weekday model.exam.week))

spentOn :: Int -> Text
spentOn = \case
  0 -> "Folga"
  minutes -> Study.duration minutes

examMenu :: Model -> ExamChoice -> Contact -> [View Msg]
examMenu model choice at = menu model End 220 at $ case choice of
  Hours weekday ->
    let now = minutesAt model weekday
     in [ entry (number minutes) (spentOn minutes) (minutes == now) (Spend weekday minutes)
        | minutes <-
            Set.toList
              (Set.insert now (Set.fromList [0, 15, 30, 45, 60, 90, 120, 150, 180, 240, 300, 360, 480]))
        ]
  Importance track ->
    [ entry name name (Exam.weightOf model.exam track == weight) (Weigh track weight)
    | (weight, name) <- [(Priority, "Priorizar"), (Normal, "Normal"), (Excluded, "Fora do plano")]
    ]
  DayOf board day ->
    let (year, month, date) = toGregorian day
     in [ entry (number n) (number n) (n == date) (Schedule board (Just (fromGregorian year month n)))
        | n <- [1 .. gregorianMonthLength year month]
        ]
  MonthOf board day ->
    let (year, month, date) = toGregorian day
     in [ entry (number n) (monthName n) (n == month) (Schedule board (Just (fromGregorian year n date)))
        | n <- [1 .. 12]
        ]
  YearOf board day ->
    let (year, month, date) = toGregorian day
        (thisYear, _, _) = toGregorian model.today
     in [ entry
            (T.pack (show n))
            (T.pack (show n))
            (n == year)
            (Schedule board (Just (fromGregorian n month date)))
        | n <- sort ([year | year `notElem` [thisYear .. thisYear + 3]] <> [thisYear .. thisYear + 3])
        ]
  AboutTopic -> []
  Grading _ _ -> []
  Warned _ -> []
  where
    entry key name chosen change = Entry {key, name, count = Nothing, chosen, msg = Replan change}

counted :: Int -> Text -> Text -> Text
counted amount one many
  | amount == 1 = "1 " <> one
  | otherwise = number amount <> " " <> many

andList :: [Text] -> Text
andList = \case
  [] -> ""
  [only] -> only
  names -> T.intercalate ", " (init names) <> " e " <> last names

waitOf :: Day -> Slug -> Plan -> Maybe Text
waitOf today slug plan = said <$> Exam.waitFor today slug plan
  where
    said days
      | days <= 0 = "volta hoje"
      | days == 1 = "volta amanhã"
      | days < 31 = "volta em " <> number days <> " dias"
      | otherwise = "volta em " <> counted (round (fromIntegral days / 30.4 :: Double)) "mês" "meses"
