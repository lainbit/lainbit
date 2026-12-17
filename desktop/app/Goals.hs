module Goals (goalList, heading, space) where

import App (App)
import App qualified
import Control.Monad (forM_, void, when)
import Data.Set qualified as Set
import Data.Text (Text)
import Lainbit.Roadmap (Topic (..))
import Lainbit.Study qualified as Study
import Lainbit.Wrap qualified as Wrap
import Look qualified
import NanoUI
  ( CanvasConfig (..)
  , Color
  , CustomDrawContext (..)
  , FontWeight (..)
  , NanoUI
  , Rect (Rect)
  , UiCursorKind (UiCursorPointer)
  , V2 (V2)
  , canvas
  , canvasConfigured
  , defaultCanvasConfig
  , drawContext
  , drawRoundedRect
  , drawStrokeAA
  , drawStrokeRoundedRect
  , fixedWH
  , respClicked
  , withKey
  )
import Parts (paragraph)
import Prose qualified
import Session (State (..))
import Session qualified

heading :: Float -> Text -> NanoUI ()
heading width = paragraph width (Prose.face 24 WeightBold Look.text)

space :: Float -> NanoUI ()
space height = void $ canvas (fixedWH 1 height) (const (pure ()))

goalList :: App -> State -> Float -> Color -> Topic -> NanoUI ()
goalList app state width tone topic = forM_ topic.goals $ \goal -> withKey goal $ do
  let isDone = goal `Set.member` Study.goalsDone state.progress topic
      ink = Prose.face 18 WeightNormal (if isDone then Look.muted else Look.text)
      each = Prose.lineHeight ink
  rows <- Wrap.wrap Prose.measure (width - 40) [(ink, goal)]
  pressed <-
    canvasConfigured
      defaultCanvasConfig
        { canvasLayout = fixedWH width (each * fromIntegral (length rows) + 14)
        , canvasCursor = Just (\_ _ _ -> UiCursorPointer)
        }
      $ \(Rect x y _ _) -> do
        context <- drawContext
        let box = Rect x (y + 8) 26 26
        if isDone
          then do
            drawRoundedRect box 9 tone
            drawStrokeAA (V2 (x + 7) (y + 21)) (V2 (x + 11.5) (y + 26)) 3 Look.ink
            drawStrokeAA (V2 (x + 11.5) (y + 26)) (V2 (x + 19.5) (y + 16)) 3 Look.ink
          else drawStrokeRoundedRect box 9 2.5 (if cdcHovered context then tone else Look.muted)
        Prose.drawRows (V2 (x + 40) (y + 7)) each rows
  when (respClicked pressed) $
    App.act
      app
      (\session -> Session.changeTopic session topic (Study.toggled goal topic state.progress))
