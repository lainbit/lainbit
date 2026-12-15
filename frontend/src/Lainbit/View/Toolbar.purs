module Lainbit.View.Toolbar (Actions, toolbar) where

import Prelude

import Effect (Effect)
import Lainbit.View.Icon as Icon
import Lainbit.Words.Editor (words)
import React.Basic (JSX)
import React.Basic.DOM as R
import React.Basic.DOM.Events (preventDefault)
import React.Basic.Events (handler, handler_)

type Actions =
  { bold :: Effect Unit
  , italic :: Effect Unit
  , highlight :: Effect Unit
  , code :: Effect Unit
  , task :: Effect Unit
  , card :: Effect Unit
  , formula :: Effect Unit
  , link :: Effect Unit
  , outdent :: Effect Unit
  , indent :: Effect Unit
  , undo :: Effect Unit
  , redo :: Effect Unit
  }

toolbar :: String -> Actions -> JSX
toolbar status actions = R.div
  { className: "toolbar"
  , role: "toolbar"
  , onMouseDown: handler preventDefault \_ -> pure unit
  , children:
      [ symbol Icon.bold words.marks.bold actions.bold
      , symbol Icon.italic words.marks.italic actions.italic
      , symbol Icon.highlight words.marks.highlight actions.highlight
      , divider
      , insert "tone-purple" Icon.block words.toolbar.code actions.code
      , insert "tone-green" Icon.task words.toolbar.task actions.task
      , insert "tone-pink" Icon.card words.toolbar.card actions.card
      , insert "tone-yellow" Icon.formula words.toolbar.formula actions.formula
      , insert "tone-blue" Icon.link words.toolbar.link actions.link
      , divider
      , symbol Icon.outdent words.toolbar.outdent actions.outdent
      , symbol Icon.indent words.toolbar.indent actions.indent
      , divider
      , symbol Icon.undo words.toolbar.undo actions.undo
      , symbol Icon.redo words.toolbar.redo actions.redo
      , R.span { className: "save-state", children: [ R.text status ] }
      ]
  }
  where
  divider = R.span { className: "toolbar-divider" }

  symbol icon title effect = R.button
    { type: "button", title, onClick: handler_ effect, children: [ icon ] }

  insert tone icon label effect = R.button
    { className: tone, type: "button", onClick: handler_ effect, children: [ icon, R.text label ] }
