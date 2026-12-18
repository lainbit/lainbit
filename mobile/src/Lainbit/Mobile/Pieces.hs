module Lainbit.Mobile.Pieces
  ( cover
  , headline
  , lead
  , actions
  , primary
  , resume
  , plain
  , quiet
  , bear
  , thumb
  , scenery
  , lectureTime
  , partList
  , crumbs
  , pageMark
  , covering
  , tally
  , veil
  , gridOf
  , plainly
  , lookOf
  ) where

import Data.Map.Strict qualified as Map
import Data.Maybe (isJust)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import Lainbit.Mobile.Lessons
import Lainbit.Mobile.Look
import Lainbit.Mobile.Model
import Lainbit.Mobile.Rich (shownOf)
import Lainbit.Mobile.Tokens
import Lainbit.Notes (PageInfo (..), PageName)
import Lainbit.Rich qualified as Rich
import Lainbit.Roadmap (Lesson (..), Status (..), Topic (..), Track)
import Lainbit.Study qualified as Study
import Native.View

cover :: Tone -> Maybe Text -> Double -> Double -> [View Msg] -> [View Msg] -> View Msg
cover hue picture top bottom over content =
  stack
    [keyed "cover", wide, fill hue.air, margin 0 0 26 0]
    ( [ image
          [ keyed "land"
          , wide
          , tall
          , land 302.4 112.4
          , alpha 0.7
          ]
          ("scenery/" <> hue.scene <> "-small.webp")
      , column [keyed "words", wide, padding top 20 bottom 20] content
      ]
        <> [ image
               [ keyed "art"
               , width 132
               , height 110
               , contain
               , place End End
               , margin 0 10 34 0
               ]
               shown
           | Just shown <- [picture]
           ]
        <> over
    )

pageMark :: PageInfo -> View Msg
pageMark info = case Map.lookup "icone" info.properties of
  Just emoji -> label ([keyed "mark", width 21, centered, ink foreground] <> glyph 16) emoji
  Nothing -> mask "bear" 21 (fst (pageLook info.name info.properties)).tone [keyed "mark"]

tally :: Int -> View msg
tally count =
  button
    ( [ keyed "count"
      , height 20
      , if count < 10 then width 20 else hug
      , padding 0 6 0 6
      , corner radius.menu
      , fill accent
      , ink darkInk
      ]
        <> body 700 13
        <> [leading 20]
    )
    (number count)

covering :: Double
covering = 100

veil :: Double -> View Msg
veil depth = column [keyed "veil", wide, tall, fill (faded shade depth), onTap Close] []

crumbs :: Color -> [(Text, Msg)] -> Text -> View Msg
crumbs color path here =
  row
    [keyed "crumbs", place Start Start, margin 12 14 0 14]
    (concatMap step path <> [label ([keyed "here", padding 4 6 4 6, single] <> lettering) here])
  where
    lettering = [ink color] <> asideText
    step (name, msg) =
      [ label ([keyed name, padding 4 6 4 6, onTap msg] <> lettering) name
      , label ([keyed (name <> "-slash"), margin 0 4.8 0 2] <> lettering) "/"
      ]

gridOf :: Int -> Double -> Double -> [View msg] -> View msg
gridOf across between down cells = column [keyed "grid", gap down] (zipWith gridLine [0 ..] (chunks cells))
  where
    chunks [] = []
    chunks rest = let (now, later) = splitAt across rest in now : chunks later
    gridLine :: Int -> [View msg] -> View msg
    gridLine index shown =
      row
        [keyed (number index), gap between]
        ( shown
            <> [ column
                   [ keyed ("space-" <> number slot)
                   , grow
                   , tall
                   ]
                   []
               | slot <- [length shown + 1 .. across]
               ]
        )

plainly :: Text -> Text
plainly = foldMap shownOf . Rich.pieces

lookOf :: Model -> PageName -> (Tone, Maybe Text)
lookOf model name = pageLook name (propertiesOf model name)

headline :: Tone -> Text -> View Msg
headline hue =
  label
    ( [ keyed "headline"
      , balance
      , ink hue.front
      , leading 36.26
      , tracking (-0.025)
      ]
        <> display 800 37
    )

lead :: Tone -> Text -> View Msg
lead hue =
  label
    ( [ keyed "lead"
      , hug
      , ink hue.front
      , margin 10 0 0 0
      ]
        <> body 500 16
        <> [leading 23.2]
    )

actions :: [View Msg] -> View Msg
actions = flow [keyed "actions", margin 18 (-8) (-8) 0, gap 8]

primary :: Tone -> Text -> Bool -> Text -> Maybe Text -> Msg -> View Msg
primary hue name play content extra msg =
  row
    [keyed name, padding 11 20 11 20, corner radius.card, fill ground, gap 8, onTap msg]
    ( [icon "play" 20 letters [keyed "play"] | play]
        <> [label ([keyed "text", ink letters] <> actionText) content]
        <> [label ([keyed "extra", ink letters] <> body 600 13.33 <> [leading 20.67]) e | Just e <- [extra]]
    )
  where
    (ground, letters)
      | hue.dark = (hue.tone, darkInk)
      | otherwise = (hue.front, paper)

resume :: Tone -> Model -> Topic -> View Msg
resume hue model topic =
  primary
    hue
    "start"
    False
    ((if statusOf model topic == Learning then "Continuar " else "Começar por ") <> topic.title)
    Nothing
    (Go (Discipline topic.slug))

plain :: Text -> Msg -> View Msg
plain content msg =
  button
    ( [keyed content, padding 10 16 10 16, corner radius.card, fill paper, ink darkInk, onTap msg]
        <> controlText
    )
    content

quiet :: Tone -> Text -> Msg -> View Msg
quiet hue content msg =
  button
    ( [keyed content, padding 9 16 9 16, corner radius.card, ink darkInk, onTap msg]
        <> controlText
        <> [fill (if hue.dark then paper else faded paper 0.38)]
    )
    content

bear :: Status -> Tone -> [Attr Msg] -> View Msg
bear status hue attrs =
  mask
    (if status `elem` [Learning, Learned] then "bear" else "box")
    22
    (if status == Locked then line else hue.tone)
    ([keyed "bear", alpha (if status == Learning then 0.5 else 1)] <> attrs)

thumb :: [Attr Msg] -> Tone -> Track -> Double -> Double -> View Msg
thumb attrs hue track = scenery ([corner radius.control] <> attrs) hue (art track)

scenery :: [Attr Msg] -> Tone -> Text -> Double -> Double -> View Msg
scenery attrs hue picture w h =
  stack
    ([keyed "thumb", width w, height h, fill hue.air] <> attrs)
    [ image [keyed "scene", wide, tall, filled] ("scenery/" <> hue.scene <> "-thumb.webp")
    , image [keyed "art", wide, tall, contain, padding 6 0 0 0] picture
    ]

lectureTime :: Int -> Text
lectureTime minutes
  | minutes <= 0 = ""
  | minutes < 60 = ", " <> number minutes <> " min"
  | otherwise = ", " <> number ((minutes + 30) `div` 60) <> " h"

partList :: Double -> Model -> Topic -> View Msg
partList spacing model topic = column [keyed "parts", gap spacing] (map (part model topic) (slices model topic))

part :: Model -> Topic -> Slice -> View Msg
part model topic slice =
  column
    [keyed slice.name, gap 8]
    ( [ row
          [keyed "heading", gap 10]
          ( label
              ( [ keyed "name"
                , balance
                , ink foreground
                , leading 23.75
                , tracking (-0.025)
                ]
                  <> display 700 19
              )
              slice.name
              : [ label
                    ( [ keyed "count"
                      , ink (if whole then legible hue.tone else muted)
                      ]
                        <> display 500 15
                    )
                    (number doneHere <> "/" <> number (length slice.goals))
                | not (null slice.goals)
                ]
          )
      ]
        <> [ flow
               [ keyed "goals"
               , margin 0 (-26) (-2) 0
               ]
               (map goal slice.goals)
           | not (null slice.goals)
           ]
        <> [ column
               [ keyed "lectures"
               , margin 0 (-12) 0 (-12)
               , gap 6
               ]
               (map lecture slice.lessons)
           | not (null slice.lessons)
           ]
    )
  where
    hue = toneOf topic.track
    done = Study.goalsDone model.progress topic
    doneHere = length (filter (`Set.member` done) slice.goals)
    whole = doneHere == length slice.goals
    goal g =
      let ticked = g `Set.member` done
       in row
            [keyed g, padding 7 0 7 0, gap 12, margin 0 26 2 0, onTap (Toggle topic g)]
            [ mask
                (if ticked then "box-done" else "box")
                26
                (if ticked then hue.tone else rim)
                [ keyed "box"
                , place Start Start
                , margin (-1) (-2) 0 (-2)
                ]
            , label ([keyed "text", ink (if ticked then muted else foreground)] <> copyText) g
            ]
    lecture lesson =
      let chosen = Map.lookup lesson.url model.watches
       in column
            [keyed lesson.url, pad 12, corner 24]
            [ row
                [keyed "main", gap 14]
                [ stack
                    [ keyed "cover"
                    , width 124
                    , height 69.75
                    , corner radius.card
                    , fill (mix hue.tone bg 0.24)
                    , onTap (Visit lesson.url)
                    ]
                    ( [ image
                          [ keyed "thumbnail"
                          , wide
                          , tall
                          , alpha (if isJust chosen then 0.45 else 1)
                          ]
                          address
                      | Just address <- [thumbnail lesson]
                      ]
                        <> [ stack
                               ( circle 30
                                   <> [ keyed "play"
                                      , fill (rgba 0x100e16 0.78)
                                      , place Middle Middle
                                      , margin 0 0 14 0
                                      ]
                               )
                               [icon "play-solid" 13 (rgb 0xffffff) [place Middle Middle]]
                           , label
                               ( [ keyed "length"
                                 , place End End
                                 , margin 0 5 6 0
                                 , padding 1 6 1 6
                                 , corner 8
                                 , fill (rgba 0x100e16 0.82)
                                 , ink (rgb 0xffffff)
                                 ]
                                   <> body 600 11.5
                                   <> [leading 16.1]
                               )
                               (Study.duration lesson.minutes)
                           ]
                    )
                , column
                    [keyed "text", grow, place Start Middle, onTap (Visit lesson.url)]
                    [ label
                        ( [ keyed "title"
                          , ink (if isJust chosen then muted else foreground)
                          ]
                            <> body 600 17
                            <> [leading 22.95]
                        )
                        lesson.title
                    , label
                        ( [ keyed "teacher"
                          , ink muted
                          , margin 3 0 0 0
                          ]
                            <> asideText
                        )
                        lesson.teacher
                    ]
                ]
            , row
                [keyed "marks", hug, gap 6, margin 6 0 0 (-9)]
                ( maybe
                    (map (markButton lesson False) [minBound .. maxBound])
                    (\w -> [markButton lesson True w])
                    chosen
                )
            ]
    markButton lesson picked w =
      let (shape, content, color) = case w of
            Watched -> ("check", "Assisti", green.tone)
            Skipped -> ("skip", "Não precisei", blue.tone)
            Unhelpful -> ("thumb-down", "Não ajudou", orange.tone)
          shown = if picked then legible color else muted
       in row
            ( [ keyed (T.pack (show w))
              , padding 7 12 7 9
              , corner radius.control
              , gap 6
              , onTap (Watch topic lesson.url w)
              ]
                <> (if picked then [fill (mix color bg 0.2), margin 4 0 0 9] else [])
            )
            [ icon shape 16 shown [keyed "icon"]
            , label ([keyed "text", ink shown] <> captionText <> [leading 18.2]) content
            ]

thumbnail :: Lesson -> Maybe Text
thumbnail lesson = case T.breakOn "v=" lesson.url of
  (_, rest)
    | not (T.null rest) ->
        Just ("https://i.ytimg.com/vi/" <> T.takeWhile (/= '&') (T.drop 2 rest) <> "/mqdefault.jpg")
  _ -> Nothing
