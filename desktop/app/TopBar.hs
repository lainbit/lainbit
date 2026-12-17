module TopBar (topBar) where

import App (App (..), Dialog (Palette))
import App qualified
import Control.Monad (forM_, void, when)
import Data.Text (Text)
import Data.Text qualified as T
import Gallery qualified
import Icon qualified
import Lainbit.Preferences (Preferences (..))
import Look (Shades (..))
import Look qualified
import NanoUI
  ( AlignX (AlignCenter, AlignStart)
  , AlignY (AlignMiddle)
  , CanvasConfig (..)
  , CustomDrawContext (..)
  , FontWeight (..)
  , NanoUI
  , Rect (Rect)
  , UiCursorKind (UiCursorPointer)
  , V2 (V2)
  , canvas
  , canvasConfigured
  , colorTransparent
  , defaultCanvasConfig
  , drawContext
  , drawRoundedRect
  , drawTextWith
  , fixedWH
  , gap
  , layersWith
  , pinAt
  , respClicked
  , rowWith
  , tight
  , withKey
  )
import Parts (Skin (..), bare, contained, iconButton, place, quiet)
import Prose (Ink (..))
import Prose qualified
import Room (Room (..))
import Route (Route (..))
import Session (State (..))
import Session qualified

topBar :: App -> State -> Room -> Shades -> NanoUI ()
topBar app state room shades = do
  brand
  tabs
  find <- layersWith (place (room.width - 64) 16 44 44) $ do
    _ <- canvas (fixedWH 44 44) (\area -> drawRoundedRect area 16 shades.panel)
    iconButton 44 (quiet Look.text shades.raised) {tall = 44, radius = 16} Icon.search "Buscar (Ctrl+K)"
  when (respClicked find) (App.present app (Palette 0) "")
  where
    brand = do
      face <- Gallery.picture app.gallery (Gallery.artFile "face")
      layersWith (place 10 10 (if room.width < 700 then 52 else 206) 54) $ do
        when (room.side == 0) $
          void $
            canvas
              (fixedWH (if room.width < 700 then 52 else 206) 54)
              (\area -> drawRoundedRect area 20 shades.panel)
        rowWith (pinAt 8 8 . gap 8 . tight) $ do
          let title =
                if state.preferences.sidebarHidden
                  then "Mostrar páginas (Ctrl+\\)"
                  else "Esconder páginas (Ctrl+\\)"
          toggle <- iconButton 38 (quiet Look.muted shades.raised) Icon.panel title
          when (respClicked toggle) (App.act app Session.toggleSidebar)
          when (room.width >= 700) $ do
            home <- canvasConfigured (pressable 130 38) $ \(Rect x y _ h) -> do
              drawRoundedRect (Rect x (y + 2) 34 34) 11 Look.accent
              contained (Rect (x + 2) (y + 4) 30 30) face
              drawTextWith letters.font (V2 (x + 44) (y + h / 2)) AlignStart AlignMiddle "lainbit" Look.text
            when (respClicked home) (App.visit app Today)
    letters = Prose.face 22 WeightBold Look.text

    tabs = do
      widths <- mapM (tabWidth . (\(label, _, _, _) -> label)) entries
      let total = sum widths + 4 * 3 + 10
          left = max (if room.width < 700 then 70 else 226) (room.side + (room.width - room.side - total) / 2)
      layersWith (place left 12 total 50) $ do
        _ <- canvas (fixedWH total 50) (\area -> drawRoundedRect area 20 shades.panel)
        rowWith (pinAt 5 5 . gap 4 . tight) $
          forM_ (zip widths entries) $ \(width, (label, isActive, destination, badge)) -> withKey label $ do
            pressed <- canvasConfigured (pressable width 40) $ \area@(Rect x y w h) -> do
              context <- drawContext
              let ink = tabInk (isActive || cdcHovered context)
              drawRoundedRect area 15 (if isActive then shades.raised else colorTransparent)
              drawTextWith
                ink.font
                (V2 (x + (w - badgeSpace badge) / 2) (y + h / 2))
                AlignCenter
                AlignMiddle
                label
                ink.color
              when (badge > 0) $ do
                drawRoundedRect (Rect (x + w - 38) (y + 10) 26 20) 10 Look.accent
                drawTextWith
                  (Prose.face 13 WeightBold Look.ink).font
                  (V2 (x + w - 25) (y + 20))
                  AlignCenter
                  AlignMiddle
                  (T.pack (show badge))
                  Look.ink
            when (respClicked pressed) (App.visit app destination)

    entries :: [(Text, Bool, Route, Int)]
    entries =
      [ ("Diário", state.route == Today, Today, 0)
      , ("Páginas", inPages, Library, 0)
      , ("Trilha", inTrail, Trail state.preferences.course, 0)
      , ("Revisar", state.route == Review, Review, length state.due)
      ]

    inPages = case state.route of
      Library -> True
      Open _ -> True
      _ -> False

    inTrail = case state.route of
      Trail _ -> True
      Subject _ -> True
      _ -> False

    tabWidth label = do
      width <- Prose.measure (tabInk True) label
      pure (width + 28 + badgeSpace (if label == "Revisar" then length state.due else 0))

    tabInk bright = Prose.face 16 WeightMedium (if bright then Look.text else Look.muted)

badgeSpace :: Int -> Float
badgeSpace count = if count > 0 then 30 else 0

pressable :: Float -> Float -> CanvasConfig
pressable width height =
  defaultCanvasConfig
    { canvasLayout = fixedWH width height . bare
    , canvasCursor = Just (\_ _ _ -> UiCursorPointer)
    }
