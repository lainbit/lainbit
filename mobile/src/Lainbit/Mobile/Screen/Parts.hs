module Lainbit.Mobile.Screen.Parts
  ( Place (..)
  , partList
  , jotTool
  , spokenOn
  , goal
  , shapeOf
  , wordsOf
  , toneFor
  ) where

import Data.List (find)
import Data.Map.Strict qualified as Map
import Data.Maybe (isJust)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import Data.Time.Calendar (Day)
import Lainbit.Calendar qualified as Calendar
import Lainbit.Mobile.Lessons
import Lainbit.Mobile.Look
import Lainbit.Mobile.Model
import Lainbit.Mobile.Syllabus (Syllabus (..))
import Lainbit.Mobile.Syllabus qualified as Syllabus
import Lainbit.Mobile.Tokens
import Lainbit.Mobile.Writing (outline)
import Lainbit.Moment (clock)
import Lainbit.Notes (Page (..), PageInfo (..), pageInfo, sameName)
import Lainbit.Roadmap (Lesson (..), Topic (..))
import Lainbit.Study qualified as Study
import Native.View

data Place = OnPage | Unfolded
  deriving stock (Show, Eq)

partList :: Place -> Model -> Topic -> View Msg
partList setting model topic = column [keyed "parts", gap 6] (map (part setting model topic) (slices model topic))

part :: Place -> Model -> Topic -> Slice -> View Msg
part setting model topic slice =
  column
    ([keyed slice.name, gap 8] <> [margin 0 0 26 0 | isOpen])
    (heading : (if isOpen then goals <> lectures else []))
  where
    hue = toneOf topic.track
    isOpen = isUnfolded model topic slice.name
    done = Study.goalsDone model.progress topic
    doneHere = length (filter (`Set.member` done) slice.goals)
    amount = length slice.lessons
    heading =
      row
        [ keyed "heading"
        , padding 11 0 11 0
        , gap 10
        , onTap (Browsing (Syllabus.Unfold topic.slug slice.name (not isOpen)))
        ]
        ( [ chevron 18 isOpen
          , rich
              ([keyed "name", grow, ink foreground, leading 23.75] <> display 700 19)
              (bare slice.name : [counted | not (null slice.goals)])
          ]
            <> [ label ([keyed "amount", ink muted] <> entryText) (lecturesOf amount)
               | not isOpen
               , amount > 0
               ]
        )
    counted =
      (bare ("  " <> number doneHere <> "/" <> number (length slice.goals)))
        { typeface = Just ("body", 500)
        , scale = 15 / 19
        , color = Just (if doneHere == length slice.goals then legible hue.tone else muted)
        }
    goals =
      [ column [keyed "goals", gap 2] (map (goal setting model topic) slice.goals) | not (null slice.goals)
      ]
    lectures =
      [ column [keyed "lectures", margin 10 0 0 0, gap 10] (map (lecture setting model topic) shown)
      | amount > 0
      ]
        <> [more | isLong]
    isLong = amount > 4
    isWhole = (topic.slug, slice.name) `Set.member` model.syllabus.whole
    shown
      | isLong && not isWhole = nearest model slice.lessons
      | otherwise = slice.lessons
    more =
      button
        ( [ keyed "more"
          , hug
          , padding 10 16 10 16
          , corner radius.card
          , fill panel
          , ink foreground
          , onTap (Browsing (Syllabus.Lengthen topic.slug slice.name))
          ]
            <> controlText
        )
        (if isWhole then "Ver só as próximas" else "Ver todas as " <> lecturesOf amount)

chevron :: Double -> Bool -> View Msg
chevron side isOpen = icon "chevron-down" side muted [keyed "chevron", turned (if isOpen then 0 else -90)]

lecturesOf :: Int -> Text
lecturesOf amount = number amount <> (if amount == 1 then " aula" else " aulas")

nearest :: Model -> [Lesson] -> [Lesson]
nearest model lessons = take shown (drop (min next (length lessons - shown)) lessons)
  where
    shown = 3
    next = length (takeWhile (watched model) lessons)

goal :: Place -> Model -> Topic -> Text -> View Msg
goal setting model topic name = case setting of
  Unfolded ->
    row
      [keyed name, onTap (Toggle topic name)]
      [box [], label ([keyed "text", grow, ink letters, padding 8 0 8 0] <> sentence) name]
  OnPage ->
    column
      [keyed name]
      ( row
          [keyed "line"]
          [ box [onTap (Toggle topic name)]
          , row
              [keyed "open", grow, least 42, padding 8 0 8 0, gap 8, onTap (Browsing (Syllabus.Annotate page))]
              ( [label ([keyed "text", grow, ink letters] <> sentence) name]
                  <> [state | not isOpen]
                  <> [chevron 16 isOpen]
              )
          ]
          : [note | isOpen]
      )
  where
    isDone = name `Set.member` Study.goalsDone model.progress topic
    letters = if isDone then muted else foreground
    sentence = body 400 16 <> [leading 22.4]
    page = itemPage topic name
    isOpen = page `Set.member` model.syllabus.items
    written = find (sameName page . (.name)) model.pages
    hasNote = maybe False (not . T.null . (.preview) . pageInfo) written
    box attrs =
      stack
        ([keyed "box", width 38, height 42, margin 0 0 0 (-2), place Start Start] <> attrs)
        [ mask
            (if isDone then "box-done" else "box")
            26
            (if isDone then hue.tone else rim)
            [keyed "bear", place Start Middle]
        ]
    hue = toneOf topic.track
    state
      | hasNote =
          row
            [keyed "state", gap 6]
            [ icon "page" 15 foreground [keyed "page"]
            , label ([keyed "text", ink foreground] <> captionText) "Ver nota"
            ]
      | otherwise = label ([keyed "state", ink muted] <> body 400 14) "Anotar"
    writing = Jot topic name
    snapping = jotTool True "camera" "Foto do caderno" (Snap page (Just topic.title))
    speaking = jotTool True "microphone" "Gravar áudio" (Dictate page (Just topic.title) (spokenOn model.today))
    note =
      column
        [keyed "note", margin 6 (-gutter) 18 16]
        ( if isJust written
            then
              [ outline model page Nothing
              , flow
                  [keyed "tools", margin 4 0 0 12]
                  [jotTool True "pencil" "Escrever" writing, snapping, speaking]
              ]
            else
              [ label
                  ([keyed "unwritten", ink muted, least 40, padding 4 gutter 4 gutter, onTap writing] <> copyText)
                  "Escreva aqui"
              , flow [keyed "tools", margin 4 0 0 12] [snapping, speaking]
              ]
        )

spokenOn :: Day -> Text
spokenOn day = "Explicação de " <> Calendar.dateOf day <> " de " <> T.take 4 (Calendar.nameOf day)

jotTool :: Bool -> Text -> Text -> Msg -> View Msg
jotTool isWorded shape title msg =
  row
    [keyed shape, hug, pad 8, corner radius.control, gap 6, onTap msg]
    ( icon shape 18 muted [keyed "icon"]
        : [label ([keyed "text", ink muted] <> captionText) title | isWorded]
    )

lecture :: Place -> Model -> Topic -> Lesson -> View Msg
lecture setting model topic lesson =
  supple
    [keyed lesson.url, pad 10, corner 24, gap 14, fill ground]
    [ stack
        [ keyed "cover"
        , width 144
        , height 81
        , shrink
        , corner radius.card
        , fill (mix hue.tone bg 0.24)
        , onTap (attend topic lesson)
        ]
        ( [ image
              [keyed "thumbnail", wide, tall, alpha (if isJust chosen then 0.5 else 1)]
              (thumbnail lesson)
          ]
            <> [ label
                   ( [ keyed "length"
                     , place End End
                     , margin 0 7 7 0
                     , padding 2 8 2 8
                     , corner 10.4
                     , fill (rgba 0x100e16 0.84)
                     , ink (rgb 0xffffff)
                     ]
                       <> body 600 12
                       <> [leading 16.8]
                   )
                   (Study.duration lesson.minutes)
               ]
            <> [ column
                   [ keyed "progress"
                   , wide
                   , height 4
                   , place Start End
                   , sweep accent (faded shade 0.5) (fromIntegral seconds / fromIntegral (lesson.minutes * 60))
                   ]
                   []
               | Just seconds <- [stopped]
               ]
        )
    , column
        [keyed "text", width roomForMarks, grow, padding 2 0 0 0]
        [ column
            [keyed "names", gap 4, onTap (attend topic lesson)]
            [ label
                ( [keyed "title", ink (if isJust chosen then liftedDetail else foreground)]
                    <> display 650 17
                    <> [leading 21.25]
                )
                lesson.title
            , label
                ([keyed "teacher", ink liftedDetail] <> body 400 14)
                (lesson.teacher <> foldMap ((", parou em " <>) . clock) stopped)
            ]
        , row [keyed "marks", margin 4 0 0 0, gap 2] (maybe choices (pure . picked) chosen)
        ]
    ]
  where
    hue = toneOf topic.track
    chosen = Map.lookup lesson.url model.watches
    stopped = resumeAt model lesson
    (ground, pressed) = case setting of
      OnPage -> (lifted, liftedButton)
      Unfolded -> (bg, mix hue.tone bg 0.18)
    roomForMarks = 166
    marking watch = onTap (Watch topic lesson.url watch)
    choices =
      [ row
          [keyed "Watched", hug, padding 8 15 8 11, corner 17, gap 6, fill pressed, marking Watched]
          (worded Watched foreground)
      , column [keyed "space", grow] []
      ]
        <> map quietly [Skipped, Unhelpful]
    quietly watch = row [keyed (nameOf watch), pad 9, corner 17, marking watch] (take 1 (worded watch liftedDetail))
    picked watch =
      let color = toneFor watch
       in row
            [ keyed ("picked-" <> nameOf watch)
            , hug
            , padding 7 12 7 9
            , corner 17
            , gap 6
            , fill (mix color bg 0.2)
            , marking watch
            ]
            (worded watch (legible color))
    worded watch color =
      [ icon (shapeOf watch) 16 color [keyed "icon"]
      , label ([keyed "text", ink color] <> captionText <> [leading 18.2]) (wordsOf watch)
      ]
    nameOf = T.pack . show

shapeOf, wordsOf :: Watch -> Text
shapeOf = \case
  Watched -> "check"
  Skipped -> "skip"
  Unhelpful -> "thumb-down"
wordsOf = \case
  Watched -> "Assisti"
  Skipped -> "Não precisei"
  Unhelpful -> "Não ajudou"

toneFor :: Watch -> Color
toneFor = \case
  Watched -> green.tone
  Skipped -> blue.tone
  Unhelpful -> orange.tone

thumbnail :: Lesson -> Text
thumbnail lesson = "https://i.ytimg.com/vi/" <> videoOf lesson <> "/mqdefault.jpg"
