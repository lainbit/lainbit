module Lainbit.Editor.Typing
  ( Swap
  , Typed
  , Keystroke
  , typed
  ) where

import Prelude
import Prim hiding (Row)

import Data.Maybe (Maybe(..), fromMaybe, maybe)
import Data.String.CodeUnits (length)
import Lainbit.Editor.Rows (prefixLength)
import Lainbit.Format as Format
import Lainbit.Outline (Caret, Row, RowId)
import Lainbit.Rich (Mark)
import Lainbit.Rich as Rich

type Swap = { id :: RowId, without :: String, literal :: { text :: String, caret :: Int } }

type Keystroke =
  { row :: Row
  , value :: String
  , caret :: Int
  , resting :: Maybe Caret
  , swapped :: Maybe Swap
  , styles :: Array Mark
  }

type Typed =
  { text :: String
  , offset :: Int
  , swap :: Maybe Swap
  , isLiteral :: Boolean
  }

typed :: Keystroke -> Typed
typed { row, value, caret, resting, swapped, styles } =
  { text
  , offset
  , swap: swap <#> \found -> { id: row.id, without: found.without, literal: retyped }
  , isLiteral: prefixLength text == length before && Rich.shown (Format.body text) == value
  }
  where
  before = Format.prefix (Format.kindOf row.text)
  retyped = Rich.retype
    { source: Format.body row.text
    , value
    , caret
    , resting: resting >>= \spot -> if spot.id == row.id then Just spot.offset else Nothing
    , styles
    }
  isTyping = length value == length (Rich.shown (Format.body row.text)) + 1
  swap = if isTyping then Format.typography retyped else Nothing
  restored = swapped >>= \previous -> if previous.id == row.id && retyped.text == previous.without then Just previous.literal else Nothing
  result = fromMaybe (maybe retyped (\found -> { text: found.text, caret: found.caret }) swap) restored
  written = before <> result.text
  text = Format.autoformat written
  offset = length before + result.caret + length text - length written
