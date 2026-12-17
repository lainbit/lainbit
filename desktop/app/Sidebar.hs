module Sidebar (sidebar) where

import App (App (..), Dialog (..))
import App qualified
import Control.Monad (forM_, unless, void, when)
import Data.IORef (readIORef)
import Data.List (nub)
import Data.Map.Strict qualified as Map
import Icon qualified
import Lainbit.Calendar (titleOf)
import Lainbit.Notes (PageInfo (..), PageName)
import Lainbit.Preferences (Preferences (..))
import Lainbit.Study qualified as Study
import Lainbit.Tree (Family (..))
import Lainbit.Tree qualified as Tree
import Look (Look (..), Shades (..), Tone (..))
import Look qualified
import NanoUI
  ( AlignX (AlignCenter, AlignStart)
  , AlignY (AlignMiddle)
  , CanvasConfig (..)
  , FontWeight (..)
  , NanoUI
  , PointerMode (PointerPass)
  , Rect (Rect)
  , UiCursorKind (UiCursorPointer)
  , V2 (V2)
  , canvas
  , canvasConfigured
  , colorTransparent
  , columnWith
  , defaultCanvasConfig
  , drawRect
  , drawRoundedRect
  , drawTextWith
  , fitH
  , fixedW
  , fixedWH
  , gap
  , layersWith
  , pointer
  , respClicked
  , respRightClicked
  , scrollWith
  , tight
  , uiMousePos
  , withAlpha
  , withKey
  )
import NanoUI.Monad (liftIO)
import Parts
  ( Outcome (..)
  , Skin (..)
  , bare
  , bear
  , buttonWide
  , field
  , iconButton
  , isOver
  , place
  , quiet
  )
import Prose (Ink (..))
import Prose qualified
import Room (Room (..))
import Route (Route (..))
import Session (State (..))
import Session qualified

sidebar :: App -> State -> Room -> Shades -> NanoUI ()
sidebar app state room shades = layersWith (place 10 10 260 (room.height - 20)) $ do
  _ <- canvas (fixedWH 260 (room.height - 20)) (\area -> drawRoundedRect area 24 shades.panel)
  scrollWith (place 14 64 236 (room.height - 96))
    . columnWith (fixedW rowWidth . fitH . gap 2 . tight)
    $ do
      unless (null pinned) $ withKey ("pinned" :: String) $ do
        forM_ pinned $ \page -> withKey page.name (row app state shades current False 0 page)
        void $
          canvas
            (fixedWH rowWidth 17)
            (\(Rect x y w _) -> drawRect (Rect (x + 10) (y + 8) (w - 20) 1) shades.line)
      forM_ state.family.top (branch 0)
      create <-
        buttonWide
          rowWidth
          (quiet Look.muted shades.raised) {edge = 10, size = 16, weight = WeightNormal}
          (Just Icon.plus)
          "Nova página"
      when (respClicked create) (App.newPage app Nothing)
  where
    pinned = filter (Map.member "fixada" . (.properties)) state.infos
    current = case state.route of
      Open name -> name
      _ -> ""
    opened = nub (map (.name) (Tree.ancestors state.infos current) <> state.preferences.unfolded)

    branch :: Int -> PageInfo -> NanoUI ()
    branch depth page = withKey page.name $ do
      row app state shades current (page.name `elem` opened) depth page
      when (page.name `elem` opened) (forM_ (childrenOf page) (branch (depth + 1)))

    childrenOf :: PageInfo -> [PageInfo]
    childrenOf page = Map.findWithDefault [] page.name state.family.within

    rowWidth = 226

row :: App -> State -> Shades -> PageName -> Bool -> Int -> PageInfo -> NanoUI ()
row app state shades current isOpen depth page = layersWith (fixedWH width 38 . bare) $ do
  dialog <- liftIO (readIORef app.dialog)
  let renaming = dialog == RenameRow page.name
  shown <- Prose.fitted ink (width - start - 34 - 58) (titleOf page.name)
  resp <-
    canvasConfigured
      defaultCanvasConfig
        { canvasLayout = fixedWH width 38
        , canvasCursor = Just (\_ _ _ -> UiCursorPointer)
        }
      $ \(Rect x y w h) -> do
        forM_ [1 .. depth] $ \level ->
          drawRoundedRect (Rect (x + fromIntegral level * 20 - 2) (y - 1) 2 (h + 2)) 1 shades.line
        drawRoundedRect
          (Rect (x + indentation) y (w - indentation) h)
          12
          (if isActive then shades.raised else colorTransparent)
        unless renaming $
          drawTextWith ink.font (V2 (x + start + 30) (y + h / 2)) AlignStart AlignMiddle shown ink.color
  over <- isOver resp
  let showsToggle = isParent && over
  unless showsToggle . (() <$) $
    canvasOver start $ \(Rect x y _ h) -> case Map.lookup "icone" page.properties of
      Just emoji ->
        drawTextWith
          (Prose.face 16 WeightNormal Look.text).font
          (V2 (x + 10) (y + h / 2))
          AlignCenter
          AlignMiddle
          emoji
          Look.text
      Nothing -> do
        when isParent (bear (V2 (x + 15) (y + h / 2 - 3)) 15 (withAlpha tone 0.5))
        bear
          (V2 (x + (if isParent then 8 else 10)) (y + h / 2 + (if isParent then 2 else 0)))
          (if isParent then 18 else 21)
          tone
  when showsToggle $ do
    toggle <-
      layersWith (place (start - 3) 6 26 26) $
        iconButton
          26
          small
          (if isOpen then Icon.down else Icon.chevron)
          (if isOpen then "Recolher" else "Expandir")
    when (respClicked toggle) (App.act app (`Session.toggleUnfolded` page.name))
  when renaming $ do
    outcome <-
      layersWith (place (start + 26) 3 (width - start - 32) 32) $
        field app shades.background "Nome da página" (fixedWH (width - start - 32) 32)
    when (outcome /= Typing) (App.settle app)
  at <- uiMousePos
  when (over && not renaming && dialog == Closed) $ do
    options <- layersWith (place (width - 56) 6 26 26) $ iconButton 26 small Icon.more "Opções"
    when (respClicked options) (App.present app (PageMenu page.name at False) "")
    add <-
      layersWith (place (width - 30) 6 26 26) $ iconButton 26 small Icon.plus "Criar página aqui dentro"
    when (respClicked add) (App.newPage app (Just page.name))
  when (respRightClicked resp) (App.present app (PageMenu page.name at False) "")
  when (respClicked resp && not renaming) (App.visit app (Open page.name))
  where
    width = 226
    indentation = fromIntegral depth * 20
    start = indentation + 10
    isActive = page.name == current
    isParent = Map.member page.name state.family.within
    ink =
      Prose.face
        16
        (if isActive then WeightSemiBold else WeightNormal)
        (if isActive then Look.text else Look.muted)
    small = (quiet (if isActive then Look.text else Look.muted) shades.line) {tall = 26, radius = 8}
    tone = (Look.lookOf (Study.topicNamed page.name) page.name page.properties).tone.color
    canvasOver x = canvas (place x 0 24 38 . pointer PointerPass)
