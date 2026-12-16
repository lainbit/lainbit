module Lainbit.View.Notes.Marks
  ( checkbox
  , bullet
  , numbered
  , callout
  , folder
  , handle
  ) where

import Prelude

import Effect (Effect)
import Lainbit.View.Icon as Icon
import Lainbit.Words.Notes (words)
import React.Basic (JSX)
import React.Basic.DOM as R
import React.Basic.DOM.Events (preventDefault, stopPropagation)
import React.Basic.Events (handler, handler_)

checkbox :: Boolean -> Effect Unit -> JSX
checkbox checked onFlip = R.input
  { type: "checkbox"
  , className: "task"
  , checked
  , onClick: handler stopPropagation \_ -> pure unit
  , onChange: handler_ onFlip
  }

bullet :: Int -> JSX
bullet depth = R.span { className: "list-mark", children: [ R.span { className: shape } ] }
  where
  shape = case depth `mod` 3 of
    1 -> "list-dot is-hollow"
    2 -> "list-dot is-square"
    _ -> "list-dot"

numbered :: String -> JSX
numbered shown = R.span { className: "list-mark list-number", children: [ R.text shown ] }

callout :: JSX
callout = R.span { className: "callout-icon", children: [ R.text "💡" ] }

folder :: { isOpen :: Boolean, isEmpty :: Boolean, onClick :: Effect Unit } -> JSX
folder { isOpen, isEmpty, onClick } = R.button
  { className: "list-mark fold" <> (if isOpen then " is-open" else "") <> (if isEmpty then " is-empty" else "")
  , type: "button"
  , title: if isOpen then words.closeToggle else words.openToggle
  , onMouseDown: handler preventDefault \_ -> pure unit
  , onClick: handler_ onClick
  , children: [ Icon.caret ]
  }

handle :: { foldable :: Boolean, isCollapsed :: Boolean, onToggle :: Effect Unit } -> JSX
handle { foldable, isCollapsed, onToggle }
  | foldable = R.button
      { className: if isCollapsed then "handle has-children is-collapsed" else "handle has-children"
      , type: "button"
      , title: if isCollapsed then words.expand else words.collapse
      , onClick: handler_ onToggle
      , children: [ dot ]
      }
  | otherwise = R.span { className: "handle", children: [ dot ] }

dot :: JSX
dot = R.span { className: "bullet", children: [] }
