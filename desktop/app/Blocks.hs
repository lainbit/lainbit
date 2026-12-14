module Blocks (blocks, outline) where

import App (App (..), Column (..), Dialog (..))
import App qualified
import BlockView (Action (..), Drawn (..), Writing (..), blockView)
import Control.Monad (forM, forM_, unless, when)
import Data.Foldable (for_)
import Data.IORef (writeIORef)
import Data.Map.Strict qualified as Map
import Data.Maybe (isJust)
import Lainbit.Editor (Line (..), Msg (Select), Screen (..))
import Lainbit.Editor qualified as Editor
import Lainbit.Notes (PageName)
import Lainbit.Outline (Block)
import NanoUI
  ( Color
  , Composition
  , NanoUI
  , columnWith
  , fitH
  , fixedW
  , gap
  , padAll
  , padLeft
  , uiMousePos
  , withKey
  )
import NanoUI.Monad (liftIO, requestFrame)
import Room (gutter)
import Route (Route (Open))
import Session (Active (..), Sheet (..), State (..))

blocks :: App -> State -> Float -> Float -> Color -> Maybe Composition -> PageName -> NanoUI ()
blocks app state left column tone preedit name = for_ (Map.lookup name state.sheets) $ \sheet -> do
  let isFront = name == state.front
      width = column + gutter
  found <- columnWith (padLeft (left - gutter) . fixedW (left - gutter + width) . fitH . gap 2 . padAll 0) $
    forM (Editor.screen sheet.model).body $ \line -> withKey line.key $ do
      let writing = do
            active <- state.active
            if isFront && active.key == line.key then Just (Writing active.entry preedit) else Nothing
      drawn <- blockView width tone line writing
      when (isJust writing) . liftIO $ do
        forM_ drawn.caret (writeIORef app.caret)
        writeIORef app.column (Just (Column drawn.ink drawn.limit))
      pure [(line.selected, action) | action <- drawn.actions]
  let actions = concat found
  unless (null actions) $ do
    liftIO (writeIORef app.goal Nothing)
    forM_ actions $ \(isSelected, action) -> case action of
      Say msg -> App.tell app name msg
      Edit change -> App.write app change
      Visit linked -> App.visit app (Open linked)
      Options key -> do
        unless isSelected (App.tell app name (Select key))
        at <- uiMousePos
        App.present app (BlockMenu at) ""
    requestFrame

outline :: App -> Float -> Color -> [Block] -> NanoUI ()
outline app width tone source = do
  found <- columnWith (fixedW width . fitH . gap 2 . padAll 0) $
    forM (Editor.screen (Editor.open "" [] source)).body $ \line -> withKey line.key $ do
      drawn <- blockView width tone line Nothing
      pure [linked | Visit linked <- drawn.actions]
  for_ (take 1 (concat found)) (App.visit app . Open)
