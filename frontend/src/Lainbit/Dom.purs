module Lainbit.Dom
  ( KeyPress
  , Range
  , keyHandler
  , focusAt
  , selectAt
  , landOn
  , onPoint
  , onLeave
  , onSweep
  , onPressOutside
  , onLooseHistory
  , now
  , Highlight
  , watchSelection
  , keepInView
  , liftIntoView
  , focusTitle
  , awaitWriting
  , isAwaited
  , foldsOf
  , keepFolds
  , selectionIn
  , onWindowKey
  , onPageHide
  , onEdit
  , onShortcut
  , mathHtml
  , pageTitle
  , reveal
  , startWriting
  , placeMenu
  , journalDay
  , lastDays
  , weekday
  , stored
  , onDragOver
  , onEscape
  , onBlockKey
  , onPasteLines
  , onBlockPaste
  , onPress
  , copyText
  , blur
  , hour
  , onMenu
  , isNarrow
  , onAltShortcut
  , store
  ) where

import Prelude

import Data.Maybe (Maybe)
import Data.Nullable (Nullable, toMaybe, toNullable)
import Effect (Effect)
import React.Basic.Events (EventHandler)

type KeyPress =
  { key :: String
  , shift :: Boolean
  , alt :: Boolean
  , command :: Boolean
  , value :: String
  , start :: Int
  , end :: Int
  , first :: Boolean
  , last :: Boolean
  }

type Range = { start :: Int, end :: Int }

foreign import keyHandlerImpl :: (KeyPress -> Nullable (Effect Unit)) -> EventHandler
foreign import onWindowKeyImpl :: (String -> Nullable (Effect Unit)) -> Effect (Effect Unit)
foreign import focusAt :: String -> Int -> Effect Unit
foreign import selectionIn :: String -> Effect Range
foreign import onPageHide :: Effect Unit -> Effect (Effect Unit)

foreign import onEditImpl :: ({ value :: String, caret :: Int } -> Effect Unit) -> EventHandler
foreign import onShortcut :: String -> Effect Unit -> Effect (Effect Unit)
foreign import journalDayImpl :: String -> Nullable String
foreign import lastDays :: Int -> String -> Array String
foreign import weekday :: String -> String
foreign import storedImpl :: String -> Effect (Nullable String)
foreign import store :: String -> String -> Effect Unit
foreign import onDragOver :: (Number -> Effect Unit) -> EventHandler
foreign import onEscape :: Effect Unit -> Effect (Effect Unit)
foreign import onBlockKeyImpl :: (BlockKey -> Nullable (Effect Unit)) -> EventHandler
foreign import onPasteLines :: (String -> Range -> Effect Unit) -> EventHandler
foreign import onBlockPaste :: (String -> Effect Unit) -> EventHandler
foreign import onPress :: Effect Unit -> Effect Unit -> EventHandler
foreign import selectAt :: String -> Int -> Int -> Effect Unit
foreign import landOn :: String -> Boolean -> Effect Unit
foreign import onPointImpl :: String -> (Range -> Effect Unit) -> EventHandler
foreign import onLeave :: Effect Unit -> EventHandler
foreign import onSweep :: Effect Unit -> EventHandler
foreign import onPressOutside :: Effect Unit -> Effect (Effect Unit)
foreign import onLooseHistory :: Effect Unit -> Effect Unit -> Effect (Effect Unit)
type Highlight = { x :: Number, y :: Number, isBelow :: Boolean, start :: Int, end :: Int }

foreign import watchSelection :: String -> (Nullable Highlight -> Effect Unit) -> Effect (Effect Unit)
foreign import keepInView :: String -> Effect Unit
foreign import liftIntoView :: String -> Effect Unit
foreign import focusTitle :: String -> Effect Unit
foreign import awaitWriting :: String -> Effect Unit
foreign import isAwaited :: String -> Effect Boolean
foreign import now :: Effect Number
foreign import foldsOf :: String -> Effect (Array String)
foreign import keepFolds :: String -> Array String -> Effect Unit
foreign import onAltShortcut :: String -> Effect Unit -> Effect (Effect Unit)
foreign import isNarrow :: Effect Boolean
foreign import onMenu :: ({ x :: Number, y :: Number } -> Effect Unit) -> EventHandler
foreign import hour :: Effect Int
foreign import blur :: String -> Effect Unit
foreign import copyText :: String -> Effect Unit
foreign import placeMenu :: String -> Effect Unit
foreign import reveal :: String -> Effect Unit
foreign import startWriting :: String -> Effect Unit
foreign import pageTitle :: String -> String
foreign import mathHtml :: Boolean -> String -> String

onPoint :: String -> (Range -> Effect Unit) -> EventHandler
onPoint = onPointImpl

stored :: String -> Effect (Maybe String)
stored key = toMaybe <$> storedImpl key

journalDay :: String -> Maybe String
journalDay = toMaybe <<< journalDayImpl

type BlockKey = { key :: String, shift :: Boolean, alt :: Boolean, command :: Boolean }

onBlockKey :: (BlockKey -> Maybe (Effect Unit)) -> EventHandler
onBlockKey decide = onBlockKeyImpl (toNullable <<< decide)

keyHandler :: (KeyPress -> Maybe (Effect Unit)) -> EventHandler
keyHandler decide = keyHandlerImpl (toNullable <<< decide)

onWindowKey :: (String -> Maybe (Effect Unit)) -> Effect (Effect Unit)
onWindowKey decide = onWindowKeyImpl (toNullable <<< decide)

onEdit :: ({ value :: String, caret :: Int } -> Effect Unit) -> EventHandler
onEdit = onEditImpl
