module PageView (pageView) where

import App (App (..), Dialog (..))
import App qualified
import Blocks (blocks)
import Control.Monad (forM_, unless, void, when)
import Cover (Banner (..), cover, crumbs, toned)
import Data.Foldable (for_)
import Data.IORef (readIORef)
import Data.Map.Strict qualified as Map
import Data.Maybe (isJust, isNothing)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import Goals (goalList, heading, space)
import Icon qualified
import Lainbit.Calendar (titleOf)
import Lainbit.Format qualified as Format
import Lainbit.Markup (tokenize)
import Lainbit.Notes (Backlink (..), PageInfo (..), PageName, isJournal)
import Lainbit.Properties (Properties)
import Lainbit.Roadmap (Topic (..))
import Lainbit.Study qualified as Study
import Lainbit.Tree (Family (..))
import Lainbit.Tree qualified as Tree
import Look (Look (..), Shades (..), Tone (..))
import Look qualified
import NanoUI
  ( AlignX (AlignCenter)
  , AlignY (AlignMiddle)
  , CanvasConfig (..)
  , Composition
  , FontWeight (..)
  , NanoUI
  , PointerMode (PointerPass)
  , Rect (Rect)
  , UiCursorKind (UiCursorText)
  , V2 (V2)
  , canvas
  , canvasConfigured
  , colorHex
  , colorTransparent
  , columnWith
  , defaultCanvasConfig
  , drawTextWith
  , fitH
  , fixedW
  , fixedWH
  , fontColor
  , fontExtraBold
  , fontSize
  , gap
  , layersWith
  , padLeft
  , pointer
  , respClicked
  , rowWith
  , tight
  , withKey
  )
import NanoUI.Monad (liftIO)
import Parts
  ( Outcome (..)
  , Skin (..)
  , bare
  , bear
  , button
  , buttonWide
  , field
  , filled
  , heightOf
  , iconButton
  , isOver
  , linkText
  , paragraph
  , place
  , prose
  , quiet
  )
import Prose (Ink (..))
import Prose qualified
import Room (Room (..))
import Route (Route (..))
import Session (State (..))
import Session qualified

pageView
  :: App -> State -> Room -> Shades -> Look -> Properties -> Maybe Composition -> PageName -> NanoUI ()
pageView app state room shades look properties preedit name = do
  pageCover app state room shades look properties name
  space 22
  blocks app state room.margin room.column look.tone.color preedit name
  columnWith (padLeft room.margin . fixedW (room.margin + room.column) . fitH . bare) $ do
    withKey ("subpages" :: Text) (subpages app state room shades name)
    for_ topic $ \found -> do
      space 48
      heading room.column "Objetivos"
      space 8
      goalList app state room.column look.tone.color found
    unless (null state.citations) $ do
      space 48
      heading room.column "Citada em"
      space 8
      forM_ (zip [0 :: Int ..] state.citations) $ \(index, citation) -> withKey index $ do
        clicked <- linkText (Prose.face 18 WeightSemiBold look.tone.color) (titleOf citation.page)
        when clicked (App.visit app (Open citation.page))
        linked <-
          prose
            room.column
            look.tone.color
            (Prose.face 17 WeightNormal Look.muted)
            (tokenize (Format.body citation.text))
        for_ linked (App.visit app . Open)
        space 14
  where
    topic = Study.topicNamed name

pageCover :: App -> State -> Room -> Shades -> Look -> Properties -> PageName -> NanoUI ()
pageCover app state room shades look properties name = do
  dialog <- liftIO (readIORef app.dialog)
  let isNaming = dialog == RenameTitle name
      shown = if Tree.isUntitled name then "Sem título" else titleOf name
  titleHeight <- if isNaming then pure 64 else heightOf (room.column - 100) ink shown
  let emojiHeight = if isJust emoji then 58 else 0
      tall = titleHeight + emojiHeight + (if isJust topic then 36 else 0)
  void $ cover app room shades banner {above = 116} tall (const (pure ())) (over dialog) $ do
    for_ emoji $ \drawing ->
      canvas (fixedWH 60 58) $ \(Rect x y _ _) ->
        drawTextWith
          (Prose.face 46 WeightNormal banner.front).font
          (V2 (x + 26) (y + 26))
          AlignCenter
          AlignMiddle
          drawing
          banner.front
    if isNaming
      then do
        outcome <-
          field
            app
            colorTransparent
            "Sem título"
            (fixedWH (room.column - 60) 64 . fontSize 50 . fontExtraBold . fontColor banner.front)
        when (outcome /= Typing) (App.settle app)
      else titleText shown
    for_ topic $ \found -> do
      space 10
      clicked <- linkText (Prose.face 16 WeightSemiBold banner.front) (doneCount found <> " objetivos")
      when clicked (App.visit app (Subject found.slug))
  where
    topic = Study.topicNamed name
    isFree = isNothing topic && not (isJournal name)
    emoji = Map.lookup "icone" properties
    isPinned = Map.member "fixada" properties
    banner = toned look
    ink = Prose.face 52 WeightExtraBold banner.front

    over :: Dialog -> NanoUI ()
    over dialog = do
      crumbs app room banner.front path (titleOf name)
      area <- canvas (place 0 64 room.width 236 . pointer PointerPass) (const (pure ()))
      hovered <- isOver area
      when (hovered && dialog == Closed || isPersonalizing dialog) $
        rowWith (place (room.width - 222) 76 208 38 . gap 6 . tight) $ do
          pin <-
            iconButton
              40
              tool {ink = if isPinned then Look.accent else Look.paper}
              Icon.pin
              (if isPinned then "Desafixar" else "Fixar na lateral")
          when (respClicked pin) $
            App.act
              app
              (\session -> Session.setProperty session name "fixada" (if isPinned then Nothing else Just "sim"))
          change <- button tool (Just Icon.sliders) "Personalizar"
          when (respClicked change) (App.present app (Personalize False) "")

    tool = (filled Look.ink (colorHex 0x342d44) Look.paper) {radius = 12, tall = 36, edge = 12}

    path
      | isJournal name = [("Diário", Today)]
      | otherwise =
          ("Páginas", Library)
            : [(titleOf page.name, Open page.name) | page <- Tree.ancestors state.infos name]

    isPersonalizing = \case
      Personalize _ -> True
      _ -> False

    titleText :: Text -> NanoUI ()
    titleText shown
      | isFree = layersWith (bare . fixedW (room.column - 100) . fitH) $ do
          tallness <- heightOf (room.column - 100) ink shown
          resp <-
            canvasConfigured
              defaultCanvasConfig
                { canvasLayout = fixedWH (room.column - 100) tallness
                , canvasCursor = Just (\_ _ _ -> UiCursorText)
                }
              (const (pure ()))
          columnWith
            (place 0 0 (room.column - 100) tallness . pointer PointerPass)
            (paragraph (room.column - 100) ink shown)
          when
            (respClicked resp)
            (App.present app (RenameTitle name) (if Tree.isUntitled name then "" else name))
      | otherwise = paragraph (room.column - 100) ink shown

    doneCount :: Topic -> Text
    doneCount found = number (Set.size (Study.goalsDone state.progress found)) <> " de " <> number (length found.goals)
    number = T.pack . show :: Int -> Text

subpages :: App -> State -> Room -> Shades -> PageName -> NanoUI ()
subpages app state room shades name = do
  space 18
  forM_ (Map.findWithDefault [] name state.family.within) $ \page -> withKey page.name $ do
    let found = Look.lookOf (Study.topicNamed page.name) page.name page.properties
        width = min room.column 420
    pressed <- layersWith (fixedWH width 40 . bare) $ do
      resp <-
        buttonWide
          width
          (quiet Look.text shades.panel) {edge = 37, size = 18, tall = 40, radius = 9}
          Nothing
          (titleOf page.name)
      _ <- canvas (place 4 0 28 40 . pointer PointerPass) $ \(Rect x y _ h) -> case Map.lookup "icone" page.properties of
        Just emoji ->
          drawTextWith
            (Prose.face 17 WeightNormal Look.text).font
            (V2 (x + 13) (y + h / 2))
            AlignCenter
            AlignMiddle
            emoji
            Look.text
        Nothing -> bear (V2 (x + 13) (y + h / 2)) 21 found.tone.color
      pure resp
    when (respClicked pressed) (App.visit app (Open page.name))
  create <-
    button
      (quiet Look.muted shades.panel) {edge = 6, size = 16, radius = 9, weight = WeightMedium}
      (Just Icon.plus)
      "Página aqui dentro"
  when (respClicked create) (App.newPage app (Just name))
