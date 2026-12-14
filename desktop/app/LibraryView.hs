module LibraryView (libraryView) where

import App (App (..))
import App qualified
import Control.Monad (forM_, when)
import Cover (Banner (..), actionSkin, cover, toned)
import Data.List (sortOn)
import Data.Map.Strict qualified as Map
import Gallery qualified
import Goals (space)
import Icon (icon)
import Icon qualified
import Lainbit.Markup (tokenize)
import Lainbit.Notes (PageInfo (..))
import Lainbit.Study qualified as Study
import Lainbit.Wrap qualified as Wrap
import Look (Look (..), Shades (..), Tone (..))
import Look qualified
import NanoUI
  ( AlignX (AlignStart)
  , AlignY (AlignMiddle)
  , CanvasConfig (..)
  , FontWeight (..)
  , NanoUI
  , PointerMode (PointerPass)
  , Rect (Rect)
  , UiCursorKind (UiCursorPointer)
  , V2 (V2)
  , canvasConfigured
  , columnWith
  , defaultCanvasConfig
  , drawRect
  , drawTextWith
  , fitH
  , fixedW
  , fixedWH
  , gap
  , layersWith
  , padLeft
  , pointer
  , respClicked
  , rowWith
  , tight
  , withKey
  )
import Parts (bare, button, contained, covering, paragraph, place, roundedOff)
import Prose (Ink (..))
import Prose qualified
import Room (Room (..))
import Route (Route (..))
import Session (State (..))

libraryView :: App -> State -> Room -> Shades -> NanoUI ()
libraryView app state room shades = do
  _ <- cover app room shades banner 116 (const (pure ())) (pure ()) $ do
    paragraph room.column (Prose.face 52 WeightExtraBold banner.front) "Páginas"
    space 18
    pressed <- button (actionSkin banner) (Just Icon.plus) "Nova página"
    when (respClicked pressed) (App.newPage app Nothing)
  space 22
  columnWith (padLeft room.wideMargin . fixedW (room.wideMargin + room.wide) . fitH . gap 48 . tight) $
    forM_ (zip [0 :: Int ..] (chunks columns shown)) $ \(index, line) -> withKey index $
      rowWith (gap 28 . tight) $
        forM_ line $
          \page -> withKey page.name (noteCard app shades width page)
  where
    banner = toned (Look.Look (Look.tone "roxo") (Just "Portuguese"))
    columns = max 1 (floor ((room.wide + 28) / 248)) :: Int
    width = (room.wide - 28 * fromIntegral (columns - 1)) / fromIntegral columns
    shown = sortOn (not . isPinned) (filter (not . (.journal)) state.infos)

isPinned :: PageInfo -> Bool
isPinned page = Map.member "fixada" page.properties

noteCard :: App -> Shades -> Float -> PageInfo -> NanoUI ()
noteCard app shades width page = do
  thumb <- Gallery.picture app.gallery (Gallery.thumbFile look.tone.file)
  art <- maybe (pure Nothing) (Gallery.picture app.gallery . Gallery.artFile) look.art
  title <-
    Prose.fitted name width (maybe "" (<> " ") (Map.lookup "icone" page.properties) <> page.name)
  rows <- Wrap.wrap Prose.measure width (Prose.proseRuns Look.muted note (tokenize page.preview))
  pressed <- layersWith (fixedWH width 222 . bare) $ do
    resp <-
      canvasConfigured
        defaultCanvasConfig
          { canvasLayout = fixedWH width 222
          , canvasCursor = Just (\_ _ _ -> UiCursorPointer)
          }
        $ \(Rect x y w _) -> do
          let tile = Rect x y w 132
          drawRect tile look.tone.air
          covering tile thumb
          contained (Rect x (y + 14) w 118) art
          roundedOff tile 16 shades.background
          drawTextWith name.font (V2 x (y + 157)) AlignStart AlignMiddle title name.color
          Prose.drawRows (V2 x (y + 173)) 22 (take 2 rows)
    when (isPinned page) (icon (place (width - 30) 12 18 18 . pointer PointerPass) Look.ink Icon.pin)
    pure resp
  when (respClicked pressed) (App.visit app (Open page.name))
  where
    look = Look.lookOf (Study.topicNamed page.name) page.name page.properties
    name = Prose.face 19 WeightBold Look.text
    note = Prose.face 15 WeightNormal Look.muted

chunks :: Int -> [a] -> [[a]]
chunks size found = case splitAt size found of
  ([], _) -> []
  (line, rest) -> line : chunks size rest
