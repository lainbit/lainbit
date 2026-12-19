module Lainbit.Mobile.Screen.Room
  ( theaterOf
  , room
  ) where

import Data.List (find)
import Data.Map.Strict qualified as Map
import Data.Maybe (isJust, listToMaybe, maybeToList)
import Data.Text (Text)
import Lainbit.Editor (Msg (Stamp, WriteAtEnd))
import Lainbit.Mobile.Lessons
import Lainbit.Mobile.Look
import Lainbit.Mobile.Model hiding (Msg)
import Lainbit.Mobile.Model qualified as Model
import Lainbit.Mobile.Screen.Parts (Place (OnPage), goal, shapeOf, toneFor, wordsOf)
import Lainbit.Mobile.Theater
import Lainbit.Mobile.Tokens
import Lainbit.Mobile.Writing (outline)
import Lainbit.Moment (Moment (..))
import Lainbit.Moment qualified as Moment
import Lainbit.Progress (Mark (Done))
import Lainbit.Roadmap (Lesson (..), Status (Learned), Topic (..))
import Lainbit.Study qualified as Study
import Native.Runtime (Window (..))
import Native.View

theaterOf :: Model -> Topic -> Lesson -> Bool -> [View Model.Msg]
theaterOf model topic lesson isCramped =
  [ row
      [keyed "leave", hug, margin 8 20 12 20, gap 4, onTap (Go (Discipline topic.slug))]
      [ icon "chevron-left" 18 muted [keyed "chevron"]
      , label ([keyed "topic", single, ink muted] <> body 600 15 <> [leading 23.25]) topic.title
      ]
  | not isCramped
  ]
    <> [ stack
           [keyed "theater", wide, height screenHeight, fill deep]
           ( player
               [ keyed (lesson.url <> number model.theater.attempt)
               , wide
               , tall
               , onFollow (\at -> Screening . Reach at)
               ]
               (videoOf lesson)
               model.theater.start
               : [failure model lesson | hasFailed model.theater]
           )
       ]
  where
    screenHeight = min (model.window.across * 9 / 16) (model.window.down * 0.45)

failure :: Model -> Lesson -> View Model.Msg
failure model lesson =
  column
    [keyed "failure", wide, tall, centered, pad 24, gap 16, fill deep]
    ( [ label
          ([keyed "reason", hug, centered, ink foreground] <> body 400 18 <> [leading 27])
          (if isBlocked then "Esse vídeo não deixa assistir por aqui." else "O vídeo travou.")
      ]
        <> [choice "Tentar de novo" accent darkInk (Screening Retry) | not isBlocked]
        <> [choice "Abrir no YouTube" raised foreground (Visit lesson.url)]
    )
  where
    isBlocked = model.theater.phase == Blocked
    choice name ground letters msg =
      button
        ( [keyed name, hug, padding 11 20 11 20, corner radius.card, fill ground, ink letters, onTap msg]
            <> actionText
        )
        name

room :: Model -> Topic -> Lesson -> View Model.Msg
room model topic lesson =
  column
    [keyed "room", padding 20 gutter 120 gutter]
    ( [ label
          ([keyed "title", ink foreground, leading 26.4, tracking (-0.015)] <> display 700 22)
          lesson.title
      , teacherLine model topic lesson
      , flow [keyed "marks", margin 14 (-6) 0 0, gap 6] (marks model topic lesson)
      ]
        <> maybeToList (onward model topic lesson)
        <> [notes model topic lesson]
        <> [ section "covered" [bare slice.name] (map (goal OnPage model topic) slice.goals)
           | slice <- maybeToList (find ((lesson `elem`) . (.lessons)) (slices model topic))
           , not (null slice.goals)
           ]
        <> [section "queue" queueTitle (map (queued model topic lesson) queue)]
    )
  where
    queue = lessonsIn model topic
    seen = length (filter (watched model) queue)
    queueTitle =
      [ bare ("Aulas de " <> topic.title)
      , (bare ("  " <> number seen <> "/" <> number (length queue)))
          { typeface = Just ("body", 500)
          , scale = 15 / 19
          , color = Just muted
          }
      ]

section :: Text -> [Run] -> [View Model.Msg] -> View Model.Msg
section name title content =
  column
    [keyed name, margin 36 0 0 0]
    ( rich ([keyed "heading", ink foreground, margin 0 0 10 0, leading 23.75] <> display 700 19) title
        : content
    )

teacherLine :: Model -> Topic -> Lesson -> View Model.Msg
teacherLine model topic lesson =
  supple
    [keyed "teacher", margin 4 0 0 0, gap 4]
    [ label
        ([keyed "name", shrink, ink muted] <> copyText)
        (lesson.teacher <> ", " <> Study.duration lesson.minutes)
    , stack
        [ keyed "favourite"
        , width 32
        , height 32
        , onTap (Prefer topic.track (if isFavourite then Nothing else Just lesson.teacher))
        ]
        [ icon
            (if isFavourite then "heart-filled" else "heart")
            18
            (if isFavourite then legible (toneOf topic.track).tone else muted)
            [keyed "heart", place Middle Middle]
        ]
    ]
  where
    isFavourite = Map.lookup (trackKey topic.track) model.teachers == Just lesson.teacher

marks :: Model -> Topic -> Lesson -> [View Model.Msg]
marks model topic lesson = map chip (maybe [minBound ..] pure chosen)
  where
    chosen = Map.lookup lesson.url model.watches
    chip watch =
      row
        [ keyed (wordsOf watch)
        , hug
        , margin 0 6 6 0
        , padding 9 11 9 8
        , corner 14
        , gap 6
        , fill (if isJust chosen then mix (toneFor watch) bg 0.2 else panel)
        , onTap (Watch topic lesson.url watch)
        ]
        [ icon (shapeOf watch) 18 letters [keyed "icon"]
        , label ([keyed "text", ink letters] <> captionText <> [leading 18.2]) (wordsOf watch)
        ]
      where
        letters = if isJust chosen then legible (toneFor watch) else muted

onward :: Model -> Topic -> Lesson -> Maybe (View Model.Msg)
onward model topic lesson = case listToMaybe (waiting later <> waiting earlier) of
  Just other ->
    Just (link (model.theater.phase == Ended) ("Próxima: " <> other.title) (attend topic other))
  Nothing
    | watched model lesson
    , statusOf model topic /= Learned ->
        Just (link True ("Concluir " <> topic.title) (MarkAs Done topic))
  _ -> Nothing
  where
    waiting = filter (not . watched model)
    (earlier, others) = break (== lesson) (lessonsIn model topic)
    later = drop 1 others
    link isReady content msg =
      supple
        ( [keyed "onward", hug, margin 6 0 0 0, corner 14, gap 8, onTap msg]
            <> (if isReady then [fill accent, padding 10 12 10 18] else [padding 10 12 10 0])
        )
        [ label ([keyed "text", shrink, single, ink letters] <> body 600 15 <> [leading 23.25]) content
        , icon "chevron-right" 20 letters [keyed "chevron"]
        ]
      where
        letters = if isReady then darkInk else foreground

notes :: Model -> Topic -> Lesson -> View Model.Msg
notes model topic lesson =
  column
    [keyed "notes", margin 32 0 0 0, corner 22, fill panel]
    [ row
        [keyed "header", padding 14 14 10 22, gap 4]
        [ label ([keyed "heading", grow, ink foreground, leading 21.85] <> display 700 19) "Notas"
        , tool "back" (Screening Rewind)
        , tool (if isRolling model.theater then "pause" else "play") (Screening PlayPause)
        , tool "pencil" (Write topic.title [WriteAtEnd])
        ]
    , row
        [ keyed "stamp"
        , margin 2 14 12 14
        , padding 8 8 8 16
        , corner 23
        , gap 10
        , fill hue.tone
        , onTap (Write topic.title [Stamp lesson.title (Moment (videoOf lesson) model.theater.seconds)])
        ]
        [ icon "pencil" 18 darkInk [keyed "pencil"]
        , label ([keyed "text", grow, ink darkInk] <> body 650 16 <> [leading 24.8]) "Anotar neste minuto"
        , label
            ( [keyed "time", padding 5 12 5 12, corner 15, fill darkInk, ink paper]
                <> body 650 14
                <> [leading 19.6]
            )
            (Moment.clock model.theater.seconds)
        ]
    , column
        [keyed "paper", padding 4 0 24 (writingEdge - gutter)]
        [outline narrowed topic.title (Just 128)]
    ]
  where
    hue = toneOf topic.track
    writingEdge = 32
    narrowed =
      model
        { window = Window {across = model.window.across - gutter - writingEdge, down = model.window.down}
        }
    tool shape msg =
      stack
        [keyed shape, width 38, height 38, onTap msg]
        [icon shape 20 muted [keyed "icon", place Middle Middle]]

queued :: Model -> Topic -> Lesson -> Lesson -> View Model.Msg
queued model topic lesson other =
  row
    ( [ keyed other.url
      , margin 0 (-12) 0 (-12)
      , padding 8 12 8 12
      , corner 14
      , gap 14
      , onTap (attend topic other)
      ]
        <> [fill (mix hue.tone bg 0.14) | isCurrent]
    )
    [ stack
        [keyed "mark", width 28, height 28]
        [icon (maybe "play" shapeOf chosen) 16 markInk [keyed "icon", place Middle Middle]]
    , label
        ([keyed "title", grow, ink foreground] <> body (if isCurrent then 600 else 400) 16 <> [leading 21.6])
        other.title
    , label
        ([keyed "length", ink muted] <> body 400 14 <> [leading 18.9])
        (Study.duration other.minutes)
    ]
  where
    hue = toneOf topic.track
    isCurrent = other == lesson
    chosen = Map.lookup other.url model.watches
    markInk
      | isCurrent = legible hue.tone
      | otherwise = maybe muted (legible . toneFor) chosen
