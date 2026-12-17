module Lainbit.View.Notes.Completions (completions) where

import Prelude

import Data.Array as Array
import Effect (Effect)
import Lainbit.Completion (Item)
import Lainbit.Dom (onMouseOver)
import Lainbit.Editor.Focus (Menu)
import Lainbit.Words.Notes (words)
import React.Basic (JSX)
import React.Basic.DOM as R
import React.Basic.DOM.Events (preventDefault)
import React.Basic.Events (handler)

type Props =
  { choices :: Array Item
  , menu :: Menu
  , onPoint :: Int -> Effect Unit
  , onChoose :: Item -> Effect Unit
  , onClose :: Effect Unit
  }

completions :: Props -> JSX
completions props = R.div
  { id: "completions"
  , className: "menu"
  , role: "listbox"
  , children: listed <>
      [ R.div
          { key: "foot"
          , className: "menu-foot"
          , onMouseDown: handler preventDefault \_ -> props.onClose
          , children: [ R.span_ [ R.text words.closeMenu ], R.span_ [ R.text "esc" ] ]
          }
      ]
  }
  where
  listed
    | Array.null props.choices = [ R.div { key: "empty", className: "menu-empty", children: [ R.text words.noCommand ] } ]
    | otherwise = Array.concat (Array.mapWithIndex (choice props) props.choices)

choice :: Props -> Int -> Item -> Array JSX
choice props index item = heading <> [ itemRow props index item ]
  where
  before = map _.group (Array.index props.choices (index - 1))
  heading
    | item.group /= "" && before /= pure item.group = [ R.div { key: "group-" <> item.group, className: "menu-group", children: [ R.text item.group ] } ]
    | otherwise = []

itemRow :: Props -> Int -> Item -> JSX
itemRow props index item = R.div
  { key: show index
  , id: if isActive then "chosen-completion" else ""
  , className: if isActive then "menu-item is-active" else "menu-item"
  , role: "option"
  , onMouseMove: onMouseOver (unless isActive (props.onPoint index))
  , onMouseDown: handler preventDefault \_ -> props.onChoose item
  , children:
      [ item.icon
      , R.span { className: "menu-label", children: [ R.text item.label ] }
      , R.span { className: "muted", children: [ R.text item.hint ] }
      ]
  }
  where
  isActive = index == props.menu.selected
