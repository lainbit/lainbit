module Palette (palette) where

import App (App (..))
import App qualified
import Control.Monad (forM_, when)
import Data.List (elemIndex, sortOn)
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Data.Text qualified as T
import Lainbit.Calendar (titleOf)
import Lainbit.Curriculum (curriculum)
import Lainbit.Notes (PageInfo (..))
import Lainbit.Preferences (Preferences (..))
import Lainbit.Roadmap (Topic (..))
import Lainbit.Search (finds)
import Lainbit.Tree qualified as Tree
import Look (Shades (..))
import Look qualified
import NanoUI
  ( AlignX (AlignEnd, AlignStart)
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
  , fontSemiBold
  , fontSize
  , layersWith
  , respClicked
  , withKey
  )
import Parts (Outcome (..), field, place)
import Prose (Ink (..))
import Prose qualified
import Room (Room (..))
import Route (Route (..))
import Session (State (..))
import Session qualified

data Choice = Choice
  { label :: Text
  , hint :: Text
  , destination :: Maybe Route
  }

palette :: App -> State -> Room -> Shades -> Int -> NanoUI ()
palette app state room shades at = do
  wanted <- App.typed app
  let found = choices state wanted
      chosen = at `mod` max 1 (length found)
      width = min 620 (room.width - 32)
      height = 84 + 44 * fromIntegral (length found) + 12
  layersWith (place ((room.width - width) / 2) (min 110 (room.height * 0.12)) width height) $ do
    _ <- canvas (fixedWH width height) (\area -> drawRoundedRect area 28 shades.raised)
    outcome <-
      layersWith (place 16 16 (width - 32) 52) $
        field
          app
          shades.raised
          "Ir para uma página, ou digite um nome novo"
          (fixedWH (width - 32) 52 . fontSize 22 . fontSemiBold)
    forM_ (zip [0 ..] found) $ \(index, choice) -> withKey (index :: Int) $ do
      let isChosen = index == chosen
          name = Prose.face 16 WeightMedium (if isChosen then Look.ink else Look.text)
          note = Prose.face 14 WeightNormal (if isChosen then Look.ink else Look.muted)
      hint <- Prose.fitted note (width * 0.4) choice.hint
      label <- Prose.fitted name (width * 0.5) choice.label
      pressed <-
        canvasConfigured
          defaultCanvasConfig
            { canvasLayout = place 12 (80 + 44 * fromIntegral index) (width - 24) 44
            , canvasCursor = Just (\_ _ _ -> UiCursorPointer)
            }
          $ \area@(Rect x y w h) -> do
            context <- drawContext
            drawRoundedRect
              area
              14
              (if isChosen then Look.accent else if cdcHovered context then shades.line else colorTransparent)
            drawTextWith name.font (V2 (x + 16) (y + h / 2)) AlignStart AlignMiddle label name.color
            drawTextWith note.font (V2 (x + w - 16) (y + h / 2)) AlignEnd AlignMiddle hint note.color
      when (respClicked pressed || (isChosen && outcome == Submitted)) $ do
        App.close app
        case choice.destination of
          Just destination -> App.visit app destination
          Nothing -> App.act app (`Session.createNamed` choice.label)

choices :: State -> Text -> [Choice]
choices state wanted = take 9 (filter (finds wanted . (.label)) known) <> [Choice wanted "criar página" Nothing | isNew]
  where
    known =
      map pageChoice (sortOn rank state.infos)
        <> [Choice topic.title "assunto" (Just (Subject topic.slug)) | topic <- curriculum]
        <> [Choice "Seu progresso" "dias seguidos e trilhas" (Just Growth)]
    isNew = not (T.null wanted) && all ((/= T.toLower wanted) . T.toLower . (.name)) state.infos

    recent = case state.route of
      Open name -> filter (/= name) state.preferences.recent
      _ -> state.preferences.recent

    rank :: PageInfo -> (Int, Bool)
    rank page = (fromMaybe 1000 (elemIndex page.name recent), page.journal)

    pageChoice :: PageInfo -> Choice
    pageChoice page =
      Choice
        { label = titleOf page.name
        , hint =
            if page.journal
              then "diário"
              else T.intercalate " / " (map (.name) (Tree.ancestors state.infos page.name))
        , destination = Just (Open page.name)
        }
