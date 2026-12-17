module Toolbar (toolbar) where

import App (App (..))
import App qualified
import Control.Monad (when)
import Data.Foldable (for_)
import Data.IORef (writeIORef)
import Data.Map.Strict qualified as Map
import Data.Maybe (isJust)
import Data.Text (Text)
import Icon (Icon, icon)
import Icon qualified
import Lainbit.Editor (Msg (..))
import Lainbit.Entry qualified as Entry
import Lainbit.Format (Style (..))
import Look (Shades (..), Tone (..))
import Look qualified
import NanoUI
  ( FontWeight (..)
  , NanoUI
  , PointerMode (PointerPass)
  , Rect (Rect)
  , canvas
  , drawRoundedRect
  , fixedWH
  , gap
  , layersWith
  , pinAt
  , pointer
  , respClicked
  , rowWith
  , tight
  , withKey
  )
import NanoUI.Monad (liftIO)
import Parts (Skin (..), bare, buttonWide, iconButton, paragraph, place, quiet)
import Prose qualified
import Room (Room (..))
import Session (Active (..), Sheet (..), State (..))

toolbar :: App -> State -> Room -> Shades -> NanoUI ()
toolbar app state room shades = for_ state.active $ \active -> when (room.width - room.side >= 720) $ do
  let range = Entry.range active.entry
      style chosen = App.say app (Apply chosen range)
      left = room.side + (room.width - room.side - width) / 2
  layersWith (place left (room.height - 70) width 46) $ do
    _ <- canvas (fixedWH width 46) (\area -> drawRoundedRect area 18 shades.raised)
    rowWith (pinAt 5 5 . gap 0 . tight) $ do
      symbol Icon.bold "Negrito (Ctrl+B)" (style Bold)
      divider "insert"
      insert "roxo" Icon.code "Código" (App.say app (InsertCode ""))
      insert "verde" Icon.task "Tarefa" (style Checkbox)
      insert "rosa" Icon.card "Cartão" (style Card)
      insert "amarelo" Icon.formula "Fórmula" (style Formula)
      insert "azul" Icon.link "Link" (style PageLink)
      divider "nest"
      symbol Icon.outdent "Recuar (Shift+Tab)" (App.say app (Nest (-1)))
      symbol Icon.indent "Avançar (Tab)" (App.say app (Nest 1))
      divider "history"
      symbol Icon.undo "Desfazer (Ctrl+Z)" (App.say app Undo)
      symbol Icon.redo "Refazer (Ctrl+Shift+Z)" (App.say app Redo)
      layersWith (fixedWH 76 36 . bare) $
        layersWith (place 10 7 66 22) $
          paragraph 66 (Prose.face 14 WeightNormal Look.muted) status
  where
    width = 36 * 5 + 92 * 5 + 14 * 3 + 76 + 10
    isWaiting = isJust (Map.lookup state.front state.sheets >>= (.unsaved))
    status = if isWaiting then "Salvando" else "Salvo"
    skin = (quiet Look.text shades.line) {tall = 36, radius = 13, edge = 8, weight = WeightNormal}

    divider :: Text -> NanoUI ()
    divider key =
      withKey key . (() <$) $
        canvas
          (fixedWH 14 36)
          (\(Rect x y _ _) -> drawRoundedRect (Rect (x + 6) (y + 8) 2 20) 1 shades.line)

    symbol :: Icon -> Text -> NanoUI () -> NanoUI ()
    symbol drawing title action = withKey title $ do
      pressed <- iconButton 36 skin drawing title
      when (respClicked pressed) (run action)

    insert :: Text -> Icon -> Text -> NanoUI () -> NanoUI ()
    insert tone drawing label action = withKey label $ do
      pressed <- layersWith (fixedWH 92 36 . bare) $ do
        resp <- buttonWide 92 skin {edge = 33} Nothing label
        icon (place 9 9 18 18 . pointer PointerPass) (Look.tone tone).color drawing
        pure resp
      when (respClicked pressed) (run action)

    run action = do
      liftIO (writeIORef app.goal Nothing)
      action
      App.follow app
