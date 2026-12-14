module Keyboard (keyboard) where

import App (App (..), Column (..), Dialog (..))
import App qualified
import Control.Monad (forM_, unless, void, when)
import Data.Foldable (for_)
import Data.IORef (readIORef, writeIORef)
import Data.Map.Strict qualified as Map
import Data.Maybe (isJust)
import Data.Text qualified as T
import Lainbit.Document (Row (..))
import Lainbit.Editor (Model (..), Msg (..))
import Lainbit.Editor qualified as Editor
import Lainbit.Entry (Entry (..), Motion (..))
import Lainbit.Entry qualified as Entry
import Lainbit.Format qualified as Format
import Lainbit.Keymap (KeyPress (..), keymap)
import Lainbit.Keymap qualified as Keymap
import Lainbit.Srs (Grade)
import Lainbit.Wrap qualified as Wrap
import Look qualified
import NanoUI
  ( Composition
  , Input (..)
  , InputPurpose (InputNormal)
  , Key (..)
  , Modifiers (..)
  , NanoUI
  , Rect (Rect)
  , V2 (V2)
  , askInput
  , fixedWH
  , getClipboard
  , holdFocus
  , modJump
  , modMacCommand
  , modPrimary
  , pinAt
  , setClipboard
  , useInputMethod
  )
import NanoUI.Monad (liftIO, nextId, requestFrame)
import NanoUI.Widgets.Custom
  ( CustomWidgetSpec (..)
  , KeyClaim (KeysAll)
  , customWidgetWithId
  , defaultCustomWidgetSpec
  )
import Prose qualified
import Route (Route (Review))
import Session (Active (..), Exam (..), Sheet (..), State (..))
import Session qualified

keyboard :: App -> NanoUI (Maybe Composition)
keyboard app = do
  receiver <- nextId
  state <- liftIO (Session.current app.session)
  dialog <- liftIO (readIORef app.dialog)
  let isFree = dialog == Closed
      writing = isFree && isJust state.active
      listening = isFree && maybe False Editor.engaged (frontModel state)
  when listening (holdFocus receiver)
  caret <- liftIO (readIORef app.caret)
  preedit <- if writing then useInputMethod receiver InputNormal caret else pure Nothing
  void . customWidgetWithId receiver $
    defaultCustomWidgetSpec
      { widgetLayout = pinAt 0 0 . fixedWH 1 1
      , widgetFocusable = listening
      , widgetKeys = KeysAll
      }
  input <- askInput
  if isFree then typing app input else forM_ (inputKeys input) (guide app dialog)
  pure preedit

frontModel :: State -> Maybe Model
frontModel state = (.model) <$> Map.lookup state.front state.sheets

guide :: App -> Dialog -> Key -> NanoUI ()
guide app dialog key = case (dialog, key) of
  (_, KeyEscape) -> App.close app
  (Palette at, KeyDown) -> choose (at + 1)
  (Palette at, KeyUp) -> choose (at - 1)
  _ -> pure ()
  where
    choose at = do
      liftIO (writeIORef app.dialog (Palette at))
      requestFrame

typing :: App -> Input -> NanoUI ()
typing app input = do
  let modifiers = inputModifiers input
      typed = inputChars input
  unless (T.null typed || commanded modifiers) $ do
    forget app
    App.write app (Entry.insert typed)
    App.follow app
  for_ (inputKeys input) (press app modifiers)

commanded :: Modifiers -> Bool
commanded modifiers = modPrimary modifiers && not (modAlt modifiers)

press :: App -> Modifiers -> Key -> NanoUI ()
press app modifiers key
  | modAlt modifiers && not (modPrimary modifiers) && key == KeyChar 'n' = App.newPage app Nothing
  | commanded modifiers && key == KeyChar 'k' = App.present app (Palette 0) ""
  | commanded modifiers && key == KeyChar '\\' = App.act app Session.toggleSidebar
  | otherwise = do
      state <- liftIO (Session.current app.session)
      forM_ (frontModel state) (edited state)
      when (state.route == Review) (grading state)
  where
    edited :: State -> Model -> NanoUI ()
    edited state model
      | commanded modifiers && key == KeyChar '/' = blockMenu model
      | otherwise = do
          case state.active of
            Just active -> do
              stepped <- step app model modifiers key active.entry
              unless stepped $ do
                forget app
                case mapped model (Just active.entry) modifiers key of
                  Just msg -> App.say app msg
                  Nothing -> local app model modifiers key active.entry
            Nothing -> for_ (mapped model Nothing modifiers key) (App.say app)
          when (Editor.engaged model && not (isTyping modifiers key)) (App.follow app)

    blockMenu :: Model -> NanoUI ()
    blockMenu model = do
      for_ (Editor.focusedRow model) (App.say app . Select . (.rowId))
      Rect x y _ h <- liftIO (readIORef app.caret)
      when (Editor.engaged model) (App.present app (BlockMenu (V2 x (y + h + 6))) "")

    grading :: State -> NanoUI ()
    grading state
      | state.exam.revealed = for_ (lookup key grades) (\grade -> App.act app (`Session.answer` grade))
      | key == KeySpace && not (null state.exam.queue) = App.act app Session.reveal
      | otherwise = pure ()

    grades :: [(Key, Grade)]
    grades = zip (map KeyChar "1234") [minBound .. maxBound]

isTyping :: Modifiers -> Key -> Bool
isTyping modifiers key = case key of
  KeyChar _ -> not (modPrimary modifiers || modAlt modifiers)
  KeySpace -> True
  _ -> False

mapped :: Model -> Maybe Entry -> Modifiers -> Key -> Maybe Msg
mapped model entry modifiers key = do
  known <- translated key
  keymap (map fst Look.palette) model $
    KeyPress
      { key = known
      , command = commanded modifiers
      , alt = modAlt modifiers && not (modPrimary modifiers)
      , shift = modShift modifiers
      , range = maybe (Editor.Range 0 0) Entry.range entry
      , wraps = False
      }

translated :: Key -> Maybe Keymap.Key
translated = \case
  KeyEnter -> Just Keymap.Enter
  KeyTab -> Just Keymap.Tab
  KeyBackspace -> Just Keymap.Backspace
  KeyDelete -> Just Keymap.Delete
  KeyEscape -> Just Keymap.Escape
  KeyUp -> Just Keymap.ArrowUp
  KeyDown -> Just Keymap.ArrowDown
  KeyChar c -> Just (Keymap.Letter c)
  _ -> Nothing

step :: App -> Model -> Modifiers -> Key -> Entry -> NanoUI Bool
step app model modifiers key entry = case direction of
  Just delta | plain && null (Editor.choices model) -> do
    column <- liftIO (readIORef app.column)
    case column of
      Nothing -> pure False
      Just space -> do
        rows <- wrapped space entry
        remembered <- liftIO (readIORef app.goal)
        x <- maybe (edge rows) pure remembered
        destination <- Wrap.vertical Prose.measure rows delta x entry.caret
        case destination of
          Nothing -> pure False
          Just offset -> do
            liftIO (writeIORef app.goal (Just x))
            App.write app (Entry.move (modShift modifiers) (At offset))
            pure True
  _ -> pure False
  where
    plain = not (modPrimary modifiers || modAlt modifiers)
    direction = case key of
      KeyUp -> Just (-1)
      KeyDown -> Just 1
      _ -> Nothing
    edge rows = case drop (Wrap.rowOf rows entry.caret) rows of
      row : _ -> Wrap.edgeOf Prose.measure row entry.caret
      [] -> pure 0

wrapped :: Column -> Entry -> NanoUI [Wrap.Row Prose.Ink]
wrapped space entry = Wrap.wrap Prose.measure space.limit [(space.ink, entry.text)]

local :: App -> Model -> Modifiers -> Key -> Entry -> NanoUI ()
local app model modifiers key entry = case key of
  KeyChar c | commanded modifiers -> clipboard app isCode c entry
  KeyLeft
    | modMacCommand modifiers -> toEdge (.start)
    | otherwise ->
        App.write app (Entry.move extending (if modJump modifiers then PreviousWord else Previous))
  KeyRight
    | modMacCommand modifiers -> toEdge (.stop)
    | otherwise -> App.write app (Entry.move extending (if modJump modifiers then NextWord else Next))
  KeyUp -> App.write app (Entry.move extending (At 0))
  KeyDown -> App.write app (Entry.move extending (At maxBound))
  KeyHome
    | modPrimary modifiers -> App.write app (Entry.move extending (At 0))
    | otherwise -> toEdge (.start)
  KeyEnd
    | modPrimary modifiers -> App.write app (Entry.move extending (At maxBound))
    | otherwise -> toEdge (.stop)
  KeyBackspace -> App.write app (Entry.erase (if modJump modifiers then PreviousWord else Previous))
  KeyDelete -> App.write app (Entry.erase (if modJump modifiers then NextWord else Next))
  KeyEnter -> App.write app (Entry.insert ("\n" <> (if isCode then indentation else "")))
  KeyTab | isCode && not extending -> App.write app (Entry.insert "  ")
  _ -> pure ()
  where
    extending = modShift modifiers
    isCode = maybe False (Format.isCode . (.text)) (Editor.focusedRow model)
    indentation = T.takeWhile (== ' ') (T.takeWhileEnd (/= '\n') (T.take entry.caret entry.text))

    toEdge :: (Wrap.Row Prose.Ink -> Int) -> NanoUI ()
    toEdge side = do
      column <- liftIO (readIORef app.column)
      for_ column $ \space -> do
        rows <- wrapped space entry
        for_ (take 1 (drop (Wrap.rowOf rows entry.caret) rows)) $ \row ->
          App.write app (Entry.move extending (At (side row)))

clipboard :: App -> Bool -> Char -> Entry -> NanoUI ()
clipboard app isCode letter entry = case letter of
  'a' -> App.write app Entry.selectAll
  'c' -> copy
  'x' -> copy >> unless (T.null chosen) (App.write app (Entry.insert ""))
  'v' -> do
    found <- getClipboard
    for_ found $ \copied -> do
      let source = T.dropWhileEnd (== '\n') (T.replace "\r\n" "\n" copied)
      if "\n" `T.isInfixOf` source && not isCode
        then do
          unless (T.null chosen) (App.write app (Entry.insert ""))
          App.say app (Paste source)
        else App.write app (Entry.insert source)
  _ -> pure ()
  where
    chosen = Entry.selected entry
    copy = unless (T.null chosen) (void (setClipboard chosen))

forget :: App -> NanoUI ()
forget app = liftIO (writeIORef app.goal Nothing)
