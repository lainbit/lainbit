module Lainbit.Keymap
  ( Key (..)
  , KeyPress (..)
  , keymap
  ) where

import Data.Char (digitToInt, isDigit, toLower)
import Data.List (findIndex)
import Data.Maybe (isJust, listToMaybe)
import Data.Text (Text)
import Data.Text qualified as T
import Lainbit.Document (Caret (..), Doc (..), Row (..))
import Lainbit.Document qualified as Document
import Lainbit.Editor (Menu (..), Model (..), Msg (..), Range (..), Selection (..))
import Lainbit.Editor qualified as Editor
import Lainbit.Format (Frame (..), Style (..))
import Lainbit.Format qualified as Format

data Key = Enter | Tab | Backspace | Delete | Escape | ArrowUp | ArrowDown | Letter Char
  deriving stock (Show, Eq)

data KeyPress = KeyPress
  { key :: Key
  , command :: Bool
  , alt :: Bool
  , shift :: Bool
  , range :: Range
  , wraps :: Bool
  }
  deriving stock (Show, Eq)

keymap :: [Text] -> Model -> KeyPress -> Maybe Msg
keymap palette model press = case (model.selection, Editor.focusedRow model) of
  (Just chosen, _) -> selectionKey palette model chosen press
  (Nothing, Just r) -> case menuKey model press of
    Just msg -> Just msg
    Nothing
      | Format.isCode r.text -> codeKey model r press
      | otherwise -> proseKey model r press
  (Nothing, Nothing)
    | press.command -> historyKey press
    | otherwise -> Nothing

menuKey :: Model -> KeyPress -> Maybe Msg
menuKey model press = do
  shown <- model.menu
  if null (Editor.choices model)
    then Nothing
    else case press.key of
      ArrowDown -> Just (Highlight (shown.highlighted + 1))
      ArrowUp -> Just (Highlight (shown.highlighted - 1))
      Enter -> Just (Choose shown.highlighted)
      Tab -> Just (Choose shown.highlighted)
      Escape -> Just CloseMenu
      _ -> Nothing

historyKey :: KeyPress -> Maybe Msg
historyKey press = case press.key of
  Letter c
    | toLower c == 'z' -> Just (if press.shift then Redo else Undo)
    | toLower c == 'y' -> Just Redo
  _ -> Nothing

proseKey :: Model -> Row -> KeyPress -> Maybe Msg
proseKey model r press
  | press.command = case press.key of
      Enter -> Just (Apply Checkbox press.range)
      Letter 'b' -> Just (Apply Bold press.range)
      Letter '.' -> Just (ToggleFold r.rowId)
      Letter 'a' | press.range == Range 0 (T.length shape.value) -> Just SelectAll
      _ -> historyKey press
  | press.alt = case press.key of
      ArrowUp -> Just (Move (-1))
      ArrowDown -> Just (Move 1)
      _ -> Nothing
  | otherwise = case press.key of
      Enter | not press.shift && not (insideFence shape.value press.range) -> Just (Break press.range)
      Tab -> Just (Nest (if press.shift then -1 else 1))
      Backspace
        | press.range == Range 0 0 && not (T.null shape.opening) -> Just Unstyle
        | press.range == Range 0 0 && canJoin model r -> Just JoinAbove
      ArrowUp
        | onFirstLine shape.value press ->
            if press.shift then Just (Select r.rowId) else goUp model r
      ArrowDown
        | onLastLine shape.value press ->
            if press.shift then Just (Select r.rowId) else goDown model r
      Escape -> Just (Select r.rowId)
      _ -> Nothing
  where
    shape = Format.frame r.text

codeKey :: Model -> Row -> KeyPress -> Maybe Msg
codeKey model r press
  | press.command = case press.key of
      Enter -> Just GoDown
      _ -> historyKey press
  | press.alt || press.shift = Nothing
  | otherwise = case press.key of
      Backspace | T.null code -> Just Unstyle
      ArrowUp | onFirstLine code press -> goUp model r
      ArrowDown | onLastLine code press -> Just GoDown
      _ -> Nothing
  where
    code = (Format.frame r.text).value

selectionKey :: [Text] -> Model -> Selection -> KeyPress -> Maybe Msg
selectionKey palette model chosen press
  | press.command = case press.key of
      Letter 'd' -> Just Duplicate
      Letter 'c' -> Just Copy
      Letter 'x' -> Just Cut
      Letter 'a' -> Just SelectAll
      _ -> historyKey press
  | press.alt = case press.key of
      ArrowUp -> Just (Move (-1))
      ArrowDown -> Just (Move 1)
      _ -> Nothing
  | otherwise = case press.key of
      ArrowUp -> step (-1)
      ArrowDown -> step 1
      Enter -> do
        r <- Document.rowAt chosen.tip (Editor.document model)
        pure (Focus r.rowId (T.length (Format.frame r.text).value))
      Escape -> Just Unselect
      Backspace -> Just Erase
      Delete -> Just Erase
      Tab -> Just (Nest (if press.shift then -1 else 1))
      Letter '0' -> Just (Paint Nothing)
      Letter c | isDigit c -> Paint . Just <$> listToMaybe (drop (digitToInt c - 1) palette)
      Letter _ -> Nothing
  where
    shown = (Editor.visible model).rows

    step :: Int -> Maybe Msg
    step delta = do
      index <- findIndex ((== chosen.tip) . (.rowId)) shown
      next <- if index + delta < 0 then Nothing else listToMaybe (drop (index + delta) shown)
      pure (if press.shift then ExtendTo next.rowId else Select next.rowId)

goUp :: Model -> Row -> Maybe Msg
goUp model r
  | isJust (Document.caretAbove r.rowId (Editor.visible model)) = Just GoUp
  | otherwise = Nothing

goDown :: Model -> Row -> Maybe Msg
goDown model r
  | isJust (Document.caretBelow r.rowId (Editor.visible model)) = Just GoDown
  | otherwise = Nothing

canJoin :: Model -> Row -> Bool
canJoin model r = case Document.caretAbove r.rowId doc of
  Nothing -> False
  Just at -> T.null r.text || maybe False (not . Format.isCode . (.text)) (Document.rowAt at.row doc)
  where
    doc = Editor.document model

insideFence :: Text -> Range -> Bool
insideFence source at = odd (T.count "```" (T.take at.start source))

onFirstLine :: Text -> KeyPress -> Bool
onFirstLine source press
  | at.start /= at.end = False
  | press.wraps = at.start == 0
  | otherwise = not ("\n" `T.isInfixOf` T.take at.start source)
  where
    at = press.range

onLastLine :: Text -> KeyPress -> Bool
onLastLine source press
  | at.start /= at.end = False
  | press.wraps = at.end == T.length source
  | otherwise = not ("\n" `T.isInfixOf` T.drop at.end source)
  where
    at = press.range
