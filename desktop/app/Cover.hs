module Cover
  ( Banner (..)
  , toned
  , skyward
  , cover
  , actionSkin
  , primarySkin
  , choiceSkin
  , crumbs
  ) where

import App (App (..))
import App qualified
import Control.Monad (forM_, when)
import Data.Text (Text)
import Gallery (Picture (..), artFile, friendFile, landFile)
import Gallery qualified
import Look (Look (..), Shades (..), SkyLook (..), Tone (..))
import Look qualified
import NanoUI
  ( CanvasM
  , Color
  , FontWeight (..)
  , NanoUI
  , Rect (Rect)
  , Response
  , canvas
  , colorHex
  , colorTransparent
  , colorWhite
  , columnWith
  , drawImage
  , drawRect
  , fitH
  , fixedW
  , fixedWH
  , gap
  , layersWith
  , pinAt
  , rowWith
  , tight
  , withAlpha
  , withClip
  , withKey
  )
import Parts (Skin (..), bare, contained, filled, linkText, paragraph, place)
import Prose qualified
import Room (Room (..))
import Route (Route)

data Banner = Banner
  { land :: Text
  , air :: Color
  , front :: Color
  , figure :: Maybe Text
  , figureAt :: Rect
  , least :: Float
  , above :: Float
  , below :: Float
  }
  deriving stock (Show, Eq)

toned :: Look -> Banner
toned look =
  Banner
    { land = landFile look.tone.file
    , air = look.tone.air
    , front = look.tone.front
    , figure = artFile <$> look.art
    , figureAt = Rect 0 56 216 180
    , least = 300
    , above = 92
    , below = 92
    }

skyward :: SkyLook -> Banner
skyward sky =
  Banner
    { land = landFile sky.land
    , air = sky.air
    , front = sky.front
    , figure = Just (friendFile sky.friend)
    , figureAt = Rect 65 52 170 150
    , least = 334
    , above = 80
    , below = 58
    }

cover
  :: App
  -> Room
  -> Shades
  -> Banner
  -> Float
  -> (Rect -> CanvasM ())
  -> NanoUI ()
  -> NanoUI ()
  -> NanoUI Response
cover app room shades banner tall extra over body = layersWith (fixedWH room.width height . bare) $ do
  land <- Gallery.picture app.gallery banner.land
  figure <- maybe (pure Nothing) (Gallery.picture app.gallery) banner.figure
  edge <- Gallery.picture app.gallery "edge.png"
  resp <- canvas (fixedWH room.width height) $ \area@(Rect x y w h) -> withClip area $ do
    drawRect area banner.air
    forM_ land $ \picture -> do
      let left = min x (x + w - (room.spot - 800) - picture.width)
      drawImage (Rect left (y + h - picture.height) picture.width picture.height) picture.image colorWhite
    extra area
    when (roomy || banner.least > 300) $ do
      let Rect right bottom wide high = banner.figureAt
      contained (Rect (x + w - room.spot - right - wide) (y + h - bottom - high) wide high) figure
    forM_ edge $ \picture ->
      forM_ (takeWhile (< w) (iterate (+ picture.width) 0)) $ \start ->
        drawImage
          (Rect (x + start) (y + h - picture.height) picture.width picture.height)
          picture.image
          shades.background
    drawRect (Rect x (y + h - 1) w 1) shades.background
  columnWith
    (pinAt room.margin (height - banner.below - tall) . fixedW room.column . fitH . bare)
    body
  over
  pure resp
  where
    height = max banner.least (banner.above + tall + banner.below)
    roomy = room.width - room.side >= 700

primarySkin :: Banner -> Skin
primarySkin _ = filled Look.paper colorWhite Look.ink

actionSkin :: Banner -> Skin
actionSkin banner
  | banner.front == Look.paper = filled Look.paper colorWhite Look.ink
  | otherwise = filled Look.ink (colorHex 0x342d44) Look.paper

choiceSkin :: Banner -> Bool -> Skin
choiceSkin banner isActive =
  (filled resting (withAlpha banner.front (if isActive then 0.18 else 0.1)) banner.front)
    { radius = 12
    , edge = 14
    , tall = 38
    }
  where
    resting = if isActive then withAlpha banner.front 0.18 else colorTransparent

crumbs :: App -> Room -> Color -> [(Text, Route)] -> Text -> NanoUI ()
crumbs app room front path here = rowWith (place (room.side + 34) 76 (room.width - room.side - 240) 26 . gap 8 . tight) $ do
  forM_ path $ \(label, destination) -> withKey label $ do
    clicked <- linkText ink label
    when clicked (App.visit app destination)
    paragraph 8 ink "/"
  shown <- Prose.fitted ink 360 here
  paragraph 380 ink shown
  where
    ink = Prose.face 15 WeightNormal front
