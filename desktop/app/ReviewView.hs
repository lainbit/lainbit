module ReviewView (reviewView) where

import App (App (..))
import App qualified
import Blocks (outline)
import Control.Monad (forM_, unless, void, when)
import Data.Foldable (for_)
import Data.Text (Text)
import Data.Text qualified as T
import Gallery (Picture (..))
import Gallery qualified
import Goals (space)
import Lainbit.Calendar (titleOf)
import Lainbit.Flashcard (hidden)
import Lainbit.Markup (tokenize)
import Lainbit.Notes (Card (..), solution)
import Lainbit.Srs (Grade (..))
import Lainbit.Wrap qualified as Wrap
import Look (Look (..), Shades (..), Tone (..))
import Look qualified
import NanoUI
  ( Color
  , FontWeight (..)
  , NanoUI
  , Rect (Rect)
  , canvas
  , colorHex
  , colorWhite
  , columnWith
  , drawImage
  , drawLinearGradientV
  , drawRect
  , drawRoundedRect
  , fitH
  , fixedW
  , fixedWH
  , gap
  , layersWith
  , lerpColor
  , padLeft
  , respClicked
  , rowWith
  , tight
  , withAlpha
  , withClip
  , withKey
  )
import Parts
  ( Skin (..)
  , bare
  , buttonWide
  , contained
  , filled
  , heightOf
  , linkText
  , paragraph
  , place
  , proseRows
  , roundedOff
  )
import Prose qualified
import Room (Room (..))
import Route (Route (..))
import Session (Exam (..), State (..))
import Session qualified

reviewView :: App -> State -> Room -> Shades -> Look -> NanoUI ()
reviewView app state room shades look = do
  space 96
  columnWith (padLeft room.margin . fixedW (room.margin + room.column) . fitH . bare) $ case state.exam.queue of
    [] -> finished app state room shades
    card : rest -> do
      steps state room.column look.tone.color shades (length rest + 1)
      space 28
      front app room shades look (not (null rest)) card
      if state.exam.revealed
        then back app room look card
        else do
          space 16
          pressed <- buttonWide room.column (wideSkin Look.accent) Nothing "Mostrar resposta  (espaço)"
          when (respClicked pressed) (App.act app Session.reveal)

wideSkin :: Color -> Skin
wideSkin color = (filled color (lerpColor color colorWhite 0.25) Look.ink) {tall = 54, radius = 18, size = 17}

steps :: State -> Float -> Color -> Shades -> Int -> NanoUI ()
steps state width tone shades left = void $ canvas (fixedWH width 12) draw
  where
    total = state.exam.answered + left
    between = if total > 60 then 1 else 6
    each = max 1 ((width - between * fromIntegral (total - 1)) / fromIntegral total)
    draw (Rect x y _ h) = forM_ [0 .. total - 1] $ \index ->
      drawRoundedRect (Rect (x + (each + between) * fromIntegral index) y each h) (min 6 (each / 2)) $
        if index < state.exam.answered then tone else shades.raised

front :: App -> Room -> Shades -> Look -> Bool -> Card -> NanoUI ()
front app room shades look hasMore card = do
  rows <-
    Wrap.wrap
      Prose.measure
      inner
      (Prose.proseRuns Look.paper ink (tokenize (T.replace hidden "_____" card.front)))
  let lettering = Prose.lineHeight ink * fromIntegral (length rows)
      height = max 420 (246 + 34 + lettering + 36)
  linked <- slab app room shades look hasMore height $ do
    clicked <-
      layersWith
        (place 44 (height - 36 - lettering - 34) inner 26)
        (linkText (Prose.face 17 WeightSemiBold Look.paper) (titleOf card.page))
    when clicked (App.visit app (Open card.page))
    layersWith (place 44 (height - 36 - lettering) inner lettering) (proseRows inner ink rows)
  for_ linked (App.visit app . Open)
  where
    inner = room.column - 88
    ink = Prose.face 40 WeightBold Look.paper

slab :: App -> Room -> Shades -> Look -> Bool -> Float -> NanoUI a -> NanoUI a
slab app room shades look hasMore height body = layersWith (fixedWH room.column (height + spare) . bare) $ do
  land <- Gallery.picture app.gallery (Gallery.landFile look.tone.file)
  art <- maybe (pure Nothing) (Gallery.picture app.gallery . Gallery.artFile) look.art
  _ <- canvas (fixedWH room.column (height + spare)) $ \(Rect x y w _) -> do
    let top = Rect x y w 250
        ground = look.tone.ground
    when hasMore $
      drawRoundedRect
        (Rect (x + 24) (y + height - 64) (w - 48) 80)
        36
        (lerpColor shades.background ground 0.6)
    drawRoundedRect (Rect x y w height) 36 ground
    withClip top $ for_ land $ \picture ->
      drawImage
        (Rect (x + w - 44 + 800 - picture.width) (y + 250 - picture.height) picture.width picture.height)
        picture.image
        colorWhite
    drawLinearGradientV (Rect x (y + 180) w 71) (withAlpha ground 0) ground
    drawRect (Rect x (y + 250) w (min 40 (height - 290))) ground
    contained (Rect (x + w - 284) (y + 28) 240 200) art
    unless hasMore $ roundedOff (Rect x y w height) 36 shades.background
    when hasMore $ withClip (Rect x y w 60) $ roundedOff (Rect x y w height) 36 shades.background
  body
  where
    spare = if hasMore then 28 else 0

back :: App -> Room -> Look -> Card -> NanoUI ()
back app room look card = do
  space 16
  columnWith (fixedW room.column . fitH . gap 0 . tight) $ do
    outline app room.column look.tone.color (solution card)
    space 28
    rowWith (gap 8 . tight) . forM_ grades $ \(grade, label, key, color) -> withKey label $ do
      pressed <-
        buttonWide ((room.column - 24) / 4) (wideSkin (colorHex color)) Nothing (label <> "  " <> key)
      when (respClicked pressed) (App.act app (`Session.answer` grade))
  where
    grades =
      [ (Again, "Errei" :: Text, "1", 0xff8468)
      , (Hard, "Difícil", "2", 0xffd04f)
      , (Good, "Bom", "3", 0x84dfb8)
      , (Easy, "Fácil", "4", 0x8cc8ff)
      ]

finished :: App -> State -> Room -> Shades -> NanoUI ()
finished app state room shades = do
  titleHeight <- heightOf inner title heading
  adviceHeight <- heightOf (min 520 inner) note advice
  let lettering = titleHeight + 14 + adviceHeight
      height = max 420 (246 + lettering + 36)
  slab app room shades look False height $
    columnWith (place 44 (height - 36 - lettering) inner lettering) $ do
      paragraph inner title heading
      space 14
      paragraph (min 520 inner) note advice
  where
    inner = room.column - 88
    isIdle = state.exam.answered == 0
    look = Look.Look (Look.tone "verde") (Just (if isIdle then "sleep" else "flame"))
    heading = if isIdle then "Nada para revisar hoje" else "Revisão de hoje concluída"
    title = Prose.face 40 WeightBold Look.paper
    note = Prose.face 18 WeightNormal Look.paper
    advice =
      "Para criar um cartão, escreva uma pergunta com #card em qualquer nota e coloque a resposta nos blocos filhos."
