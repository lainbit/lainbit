module Lainbit.Mobile.Pieces
  ( leadingTo
  , cover
  , headline
  , lead
  , actions
  , primary
  , watching
  , bannerInk
  , resume
  , plain
  , quiet
  , bear
  , thumb
  , scenery
  , lectureTime
  , crumbs
  , trailTo
  , pageMark
  , covering
  , tally
  , veil
  , gridOf
  , plainly
  , lookOf
  ) where

import Data.Map.Strict qualified as Map
import Data.Maybe (maybeToList)
import Data.Text (Text)
import Lainbit.Mobile.Lessons
import Lainbit.Mobile.Look
import Lainbit.Mobile.Model
import Lainbit.Mobile.Rich (shownOf)
import Lainbit.Mobile.Tokens
import Lainbit.Notes (PageInfo (..), PageName)
import Lainbit.Rich qualified as Rich
import Lainbit.Roadmap (Status (..), Topic (..), Track)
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
crumbs color path here = crumbLine (concatMap following path <> [crumb color here Nothing])
  where
    following (name, msg) = [crumb color name (Just msg), slash color name]

trailTo :: Color -> [(Text, Msg)] -> View Msg
trailTo color path = crumbLine (drop 1 (concatMap led path))
  where
    led (name, msg) = [slash color name, crumb color name (Just msg)]

crumbLine :: [View Msg] -> View Msg
crumbLine = row [keyed "crumbs", place Start Start, margin 12 14 0 14]

crumb :: Color -> Text -> Maybe Msg -> View Msg
crumb color name msg =
  label
    ([keyed name, padding 4 6 4 6, single, ink color] <> map onTap (maybeToList msg) <> asideText)
    name

slash :: Color -> Text -> View Msg
slash color name = label ([keyed (name <> "-slash"), margin 0 4.8 0 2, ink color] <> asideText) "/"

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

primary :: Tone -> Text -> Text -> Msg -> View Msg
primary hue name content = pressing hue name [label ([keyed "text", ink letters] <> actionText) content]
  where
    (_, letters) = bannerInk hue

watching :: Tone -> Text -> Msg -> View Msg
watching hue content =
  pressing
    hue
    "watch"
    [ icon "play" 20 letters [keyed "play"]
    , label ([keyed "text", ink letters] <> actionText) content
    ]
  where
    (_, letters) = bannerInk hue

pressing :: Tone -> Text -> [View Msg] -> Msg -> View Msg
pressing hue name content msg =
  row
    [ keyed name
    , padding 11 20 11 20
    , corner radius.card
    , fill (fst (bannerInk hue))
    , gap 8
    , onTap msg
    ]
    content

bannerInk :: Tone -> (Color, Color)
bannerInk hue
  | hue.dark = (hue.tone, darkInk)
  | otherwise = (hue.front, paper)

resume :: Tone -> Model -> Topic -> View Msg
resume hue model topic =
  primary
    hue
    "start"
    ((if statusOf model topic == Learning then "Continuar " else "Começar por ") <> topic.title)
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

leadingTo :: Destination -> Msg
leadingTo = \case
  ToScreen screen -> Go screen
  ToPractice focus -> Practise focus
