{-# LANGUAGE PatternSynonyms #-}

module Lainbit.Mobile.Screen.Journal
  ( journal
  ) where

import Control.Applicative ((<|>))
import Data.List (find, sortOn)
import Data.Maybe (isJust, maybeToList)
import Data.Ord qualified as Ord
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import Data.Time.Calendar
  ( Day
  , DayOfWeek (Sunday)
  , DayPeriod (..)
  , addDays
  , addGregorianMonthsClip
  , periodAllDays
  , periodFirstDay
  , weekFirstDay
  )
import Data.Time.Calendar.Month (Month, pattern MonthDay)
import Lainbit.Calendar
  ( Sky (..)
  , dateOf
  , dayOf
  , greeting
  , monthYearOf
  , nameOf
  , numberOf
  , skyAt
  , titleOf
  , weekdayOf
  )
import Lainbit.Curriculum (curriculum)
import Lainbit.Exam (Item (..), Plan (..))
import Lainbit.Exam qualified as Exam
import Lainbit.Mobile.Lessons
import Lainbit.Mobile.Look
import Lainbit.Mobile.Model
import Lainbit.Mobile.Pieces (leadingTo)
import Lainbit.Mobile.Screen.Exam.Desk (Errand (..), counted, errandOf)
import Lainbit.Mobile.Session (Session (..))
import Lainbit.Mobile.Settings (Settings (..))
import Lainbit.Mobile.Studies (current)
import Lainbit.Mobile.Tokens
import Lainbit.Mobile.Writing (outline)
import Lainbit.Notes (Page (..))
import Lainbit.Progress qualified as Progress
import Lainbit.Roadmap (Course (Enem), Lesson (..), Status (..), Topic (..), trackCourse)
import Lainbit.Study qualified as Study
import Native.Runtime (Window (..))
import Native.View

journal :: Model -> View Msg
journal model =
  column
    [keyed "journal", padding 0 0 120 0]
    ( [heavens model]
        <> [suggested | model.settings.suggestion, suggested <- maybeToList (dayPanel model)]
        <> [calendar model written, today]
        <> map pastDay (take model.earlier written)
        <> [more | length written > model.earlier]
    )
  where
    written = sortOn Ord.Down [day | page <- model.pages, Just day <- [dayOf page.name], day /= model.today]
    today = column [keyed "today"] [heading [] "Hoje", outline model (nameOf model.today) (Just 56)]
    pastDay day =
      column
        [keyed (nameOf day), margin 48 0 0 0]
        [ heading [onTap (Open (nameOf day))] (titleOf (nameOf day))
        , outline model (nameOf day) Nothing
        ]
    heading extra =
      label
        ( extra
            <> [ keyed "heading"
               , hug
               , ink foreground
               , leading 23
               , tracking (-0.01)
               , margin 0 20 12 20
               ]
            <> display 600 20
        )
    more =
      row
        [keyed "more", margin 48 20 0 20]
        [ button
            ( [ keyed "button"
              , padding 11 20 11 20
              , corner radius.card
              , fill raised
              , ink foreground
              , onTap ShowEarlier
              ]
                <> actionText
            )
            "Dias anteriores"
        ]

data Heavens = Heavens
  { air :: Color
  , front :: Color
  , petal :: Color
  , landscape :: Text
  , friend :: Text
  , band :: (Text, Color)
  }

heavensAt :: Sky -> Heavens
heavensAt = \case
  Night -> starry "night"
  Late -> starry "late"
  Morning -> Heavens (rgb 0x9fd2ef) dusk (rgb 0xf58bab) "morning" "morning" ("blue", dusk)
  Evening -> Heavens (rgb 0x4a3079) paper (rgb 0xffd3c0) "evening" "evening" ("coral", paper)
  where
    dusk = rgb 0x2b2233
    starry friend = Heavens (rgb 0x17143f) paper (rgb 0xf7b4d6) "night" friend ("purple", paper)

heavens :: Model -> View Msg
heavens model =
  stack
    [keyed "heavens", wide, height 430, fill sky.air, margin 0 0 30 0]
    ( [ image
          [ keyed "land"
          , wide
          , height 336
          , place Start End
          , land 336 128
          ]
          ("scenery/" <> sky.landscape <> "-small.webp")
      , column [keyed "haze", wide, height 96, margin 94 0 0 0, fade sky.air (clear sky.air)] []
      , image
          [ keyed "friend"
          , width 136
          , height 120
          , contain
          , place End End
          , margin 0 60 41.6 0
          ]
          ("scenery/" <> sky.friend <> "-friend.webp")
      , stack [keyed "breeze", wide, tall] (map (petalOf sky.petal drifting) [1 .. min 30 (10 + learned)])
      ]
        <> [ stack
               [ keyed ("gust-" <> number model.gusts)
               , wide
               , tall
               ]
               (map (petalOf sky.petal gusting) [1 .. 36])
           | model.gusts > 0
           ]
        <> [ column
               [ keyed "tree"
               , width 176
               , height 96
               , place End Start
               , margin 182 0 0 0
               , onTap Shake
               ]
               []
           , column
               [ keyed "words"
               , wide
               , padding 28 20 0 20
               ]
               (greetingLine : weekday : dated : speech)
           ]
    )
  where
    sky = heavensAt (skyAt model.hour)
    learned = Set.size (Progress.learnedTopics model.progress)
    streak = Progress.currentStreak model.today model.progress
    due = length model.session.queue
    greetingLine =
      label
        ( [ keyed "greeting"
          , ink sky.front
          , margin 0 0 8 0
          ]
            <> body 600 17
            <> [leading 20.4]
        )
        (greeting model.hour)
    weekday =
      label
        ( [ keyed "weekday"
          , hug
          , ink sky.front
          , leading 53.2
          , tracking (-0.025)
          ]
            <> display 800 56
        )
        (weekdayOf model.today)
    dated =
      row
        [keyed "dated", margin 16 0 0 0, gap 18]
        ( label
            ( [ keyed "date"
              , ink sky.front
              , leading 21.6
              , tracking (-0.01)
              ]
                <> display 600 18
            )
            (dateOf model.today)
            : [ label
                  ( [ keyed "streak"
                    , ink sky.front
                    , alpha 0.72
                    , leading 21.6
                    , tracking (-0.01)
                    ]
                      <> display 600 18
                  )
                  (counted streak "dia seguido" "dias seguidos")
              | streak > 0
              , model.settings.streak
              ]
        )
    speech =
      [ label
          ( [ keyed "speech"
            , hug
            , margin 30 0 0 0
            , padding 11 20 11 20
            , corner 15
            , fill sky.front
            , ink sky.air
            , onTap msg
            ]
              <> body 700 16
              <> [leading 19.2]
          )
          content
      | model.settings.suggestion
      , (content, msg) <- maybeToList action
      ]
    action
      | due > 0 = Just ("Revisar " <> counted due "cartão" "cartões", Tab Review)
      | current (studiesOf model) /= Enem = invitation <$> nextOnPath model
      | not (isPlanned model) = Just ("Montar meu plano", Go (Vestibular Setup))
      | otherwise = begin <$> nextOfExam
    nextOfExam = find ((== Learning) . statusOf model) ofExam <|> find ((== Available) . statusOf model) ofExam
    ofExam = filter ((== Enem) . trackCourse . (.track)) curriculum
    invitation topic = case nextLesson model topic of
      Just (index, lesson) -> ("Assistir a " <> lectureName index topic, attend topic lesson)
      Nothing -> begin topic
    begin topic =
      ( (if statusOf model topic == Learning then "Continuar " else "Começar ") <> topic.title
      , Go (Discipline topic.slug)
      )

lectureName :: Int -> Topic -> Text
lectureName index topic = "aula " <> number index <> " de " <> topic.title

data Flight = Flight
  { pace :: Double
  , ahead :: Double
  , flow' :: Curve
  , lasting :: Cycle
  }

drifting, gusting :: Flight
drifting = Flight {pace = 1, ahead = 1, flow' = linear, lasting = Looping}
gusting = Flight {pace = 4.5, ahead = 0, flow' = Curve 0.2 0.7 0.4 1, lasting = Once}

petalOf :: Color -> Flight -> Int -> View msg
petalOf color flight index =
  stack
    [ keyed (number index)
    , place End End
    , margin 0 (8 + (from - 20) * zoom) (rise * zoom) 0
    , motion
        [ travel Across [0, negate far]
        , travel Down [0, fall]
        , travel Opacity ([0] <> replicate 12 1 <> [0])
        ]
    ]
    [ image
        [ keyed "petal"
        , width across
        , height (across * 0.66)
        , contain
        , tint color
        , motion [flutter Down [-11, 11], flutter Turn [-30, 150], flutter Squeeze [1, 0.6]]
        ]
        "icons/petal.png"
    ]
  where
    zoom = 0.8
    between every size' = fromIntegral ((index * every) `mod` size') :: Double
    from = between 47 340
    rise = 225 + between 41 110
    across = 10 + between 5 9
    far = max 150 (600 - from) * (60 + between 31 41) / 100
    fall = rise - 16 - between 29 80
    time = (11 + between 7 9) / flight.pace
    travel axis values =
      Tween
        { axis
        , values
        , seconds = time
        , elapsed = between 37 20 * flight.ahead
        , curve = flight.flow'
        , cycle = flight.lasting
        }
    flutter axis values = Tween {axis, values, seconds = time / 5, elapsed = 0, curve = easing, cycle = Returning}

data Panel = Panel
  { hue :: Tone
  , picture :: Text
  , caption :: Text
  , title :: Text
  , target :: Msg
  }

dayPanel :: Model -> Maybe (View Msg)
dayPanel model
  | current (studiesOf model) /= Enem = lecturePanel model <$> nextOnPath model
  | isPlanned model = Just (planPanel model)
  | otherwise =
      Just $
        panelled
          Panel
            { hue = orange
            , picture = drawing "sheet"
            , caption = "Primeiro passo"
            , title = "Montar meu plano"
            , target = Go (Vestibular Setup)
            }
          [remark "Para saber o que estudar hoje"]

isPlanned :: Model -> Bool
isPlanned model = isJust model.exam.started

panelled :: Panel -> [View Msg] -> View Msg
panelled shown inside =
  column
    [keyed "panel", margin 0 20 28 20, corner radius.sheet, fill raised]
    [ stack
        [keyed "head", wide, height 124, fill shown.hue.tone, onTap shown.target]
        [ image
            [keyed "scene", wide, tall, filledAt 0.5 0.6]
            ("scenery/" <> shown.hue.scene <> "-thumb.webp")
        , image
            [keyed "art", width 104, height 104, contain, place End End, margin 0 12 6 0]
            shown.picture
        , column
            [keyed "title", wide, place Start End, padding 0 120 14 14]
            [ column
                [ keyed "plate"
                , hug
                , padding 8 14 10 14
                , corner radius.card
                , fill (if shown.hue.dark then shown.hue.ground else paper)
                , gap 2
                ]
                [ label
                    ( [keyed "caption", ink shown.hue.front, single]
                        <> body 600 13.5
                        <> [leading 20.9]
                    )
                    shown.caption
                , label
                    ( [keyed "name", atMost 2, ink shown.hue.front, leading 25.3, tracking (-0.01)]
                        <> display 650 22
                    )
                    shown.title
                ]
            ]
        ]
    , column [keyed "body", padding 12 14 14 14, gap 2] inside
    ]

remark :: Text -> View Msg
remark = label ([keyed "remark", ink muted, padding 6 10 6 10] <> entryText <> [leading 22.5])

entryOf :: [Attr Msg] -> Text -> Text -> View Msg
entryOf struckOut title detail =
  column
    [keyed "entry", grow, gap 2]
    [ label ([keyed "title", single, ink foreground] <> body 650 15.5 <> [leading 24] <> struckOut) title
    , label ([keyed "detail", ink muted] <> body 500 13 <> [leading 20.1]) detail
    ]

planPanel :: Model -> View Msg
planPanel model = case Exam.pending model.today model.progress model.exam of
  first : later ->
    let shown = errandOf model first
     in panelled
          Panel
            { hue = shown.hue
            , picture = shown.picture
            , caption =
                counted (length later + 1) "coisa" "coisas"
                  <> " para hoje, "
                  <> Study.duration (sum (map (.minutes) (first : later)))
            , title = shown.title
            , target = leadingTo shown.target
            }
          listed
  [] ->
    panelled
      Panel
        { hue = purple
        , picture = drawing "sleep"
        , caption = "Hoje"
        , title = "Pronto por hoje"
        , target = Go (Vestibular Today)
        }
      (if null listed then [remark "Agora é descansar. Amanhã tem mais."] else listed)
  where
    listed = zipWith errand [0 ..] (Exam.itemsOf model.exam)
    errand index item =
      let shown = errandOf model item
          done = Exam.isDone model.today model.progress model.exam item
       in row
            [keyed (number index <> shown.title), padding 8 8 8 10, gap 10]
            [ column
                [keyed "view", grow, onTap (leadingTo shown.target)]
                [ entryOf
                    (if done then [ink muted, struck] else [])
                    shown.title
                    (shown.kind <> ", " <> Study.duration item.minutes)
                ]
            , mask
                (if done then "box-done" else "box")
                28
                (if done then shown.hue.tone else rim)
                [keyed "check", onTap (Replan (Exam.Tick index))]
            ]

lecturePanel :: Model -> Topic -> View Msg
lecturePanel model topic = case nextLesson model topic of
  Just (index, lesson) ->
    panelled
      (about (capitalized (lectureName index topic)) lesson.title (attend topic lesson))
      (upcoming (drop index (lessonsIn model topic)))
  Nothing ->
    panelled
      ( about
          (if statusOf model topic == Learning then "Continue de onde parou" else "Próximo assunto")
          topic.title
          (Go (Discipline topic.slug))
      )
      [remark topic.summary]
  where
    about caption title target =
      Panel {hue = toneOf topic.track, picture = art topic.track, caption, title, target}
    upcoming = \case
      [] -> [remark "Última aula da disciplina"]
      later ->
        label
          ([keyed "caption", ink muted, tracking 0.04, margin 4 10 6 10] <> tinyText)
          "DEPOIS DESTA"
          : [ column
                [keyed lesson.url, padding 8 8 8 10, onTap (attend topic lesson)]
                [entryOf [] lesson.title (number lesson.minutes <> " min")]
            | lesson <- take 3 later
            ]

calendar :: Model -> [Day] -> View Msg
calendar model written =
  column
    [ keyed "calendar"
    , width (min 360 (model.window.across - 2 * gutter))
    , margin 0 0 44 20
    , corner radius.sheet
    , fill raised
    ]
    [ stack
        [keyed "head", wide, height 124]
        [ image
            [ keyed "scene"
            , wide
            , tall
            , filledAt 0.2 0.42
            ]
            ("scenery/" <> scene <> "-thumb.webp")
        , row
            [keyed "words", wide, place Start End, padding 0 14 16 22]
            [ column
                [keyed "title", grow]
                [ label
                    ( [ keyed "month"
                      , ink front
                      , leading 26.4
                      , tracking (-0.01)
                      , single
                      ]
                        <> display 650 24
                    )
                    (capitalized (monthYearOf first))
                , label
                    ( [ keyed "count"
                      , ink front
                      , alpha 0.85
                      , margin 23 0 0 0
                      ]
                        <> captionText
                    )
                    tally
                ]
            , turn "chevron-left" True (model.monthsBack + 1)
            , turn "chevron-right" (model.monthsBack > 0) (model.monthsBack - 1)
            ]
        ]
    , column
        [ keyed "grid"
        , padding 16 14 18 14
        , gap 6
        ]
        (letters : zipWith week [0 ..] (weeksOf month))
    ]
  where
    Heavens {band = (scene, front)} = heavensAt (skyAt model.hour)
    month = periodOf (addGregorianMonthsClip (fromIntegral (negate model.monthsBack)) model.today)
    first = periodFirstDay month
    writtenDays = Set.fromList written
    tally = case Set.size (Set.intersection writtenDays (Set.fromList (periodAllDays month))) of
      0 -> "Nenhum dia escrito"
      amount -> counted amount "dia escrito" "dias escritos"
    turn shape able back =
      stack
        ( circle 34
            <> [ keyed shape
               , fill (faded paper 0.18)
               , place Start End
               , margin 0 0 0 8
               ]
            <> if able then [onTap (TurnMonth back)] else [alpha 0.45]
        )
        [icon shape 18 paper [keyed "icon", place Middle Middle]]
    letters =
      row
        [keyed "letters", gap 2]
        [ label ([keyed (number index), grow, centered, ink muted] <> tinyText) letter
        | (index, letter) <-
            zip
              [0 ..]
              [ "D"
              , "S"
              , "T"
              , "Q"
              , "Q"
              , "S"
              , "S"
              ]
        ]
    week :: Int -> [Maybe Day] -> View Msg
    week index days =
      row
        [ keyed ("week-" <> number index)
        , gap 2
        ]
        (zipWith (cell writtenDays model.today) [0 ..] days)

cell :: Set Day -> Day -> Int -> Maybe Day -> View Msg
cell written today column' slot =
  stack
    [keyed (number column'), grow, height 36]
    [ button
        ( circle 36
            <> [ keyed (nameOf day)
               , place Middle Middle
               , onTap (Open (nameOf day))
               ]
            <> look day
        )
        (number (numberOf day))
    | day <- maybeToList slot
    ]
  where
    look day
      | day == today = [fill accent, ink darkInk] <> body 750 14.5
      | Set.member day written = [fill (rgb 0xf4a6c3), ink (rgb 0x3a0f24)] <> body 700 14.5
      | day > today = [ink (faded muted 0.5)] <> body 500 14.5
      | otherwise = [ink foreground] <> body 500 14.5

periodOf :: Day -> Month
periodOf (MonthDay month _) = month

weeksOf :: Month -> [[Maybe Day]]
weeksOf month =
  map
    slots
    (takeWhile (<= last days) (iterate (addDays 7) (weekFirstDay Sunday (periodFirstDay month))))
  where
    days = periodAllDays month
    slots start = [if day `elem` days then Just day else Nothing | day <- take 7 (iterate (addDays 1) start)]

capitalized :: Text -> Text
capitalized content = T.toUpper (T.take 1 content) <> T.drop 1 content
