module Lainbit.View.Toolbar (Actions, toolbar) where

import Prelude

import Effect (Effect)
import Lainbit.View.Icon as Icon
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
      [ symbol Icon.bold "Negrito (Ctrl+B)" actions.bold
      , symbol Icon.italic "Itálico (Ctrl+I)" actions.italic
      , symbol Icon.highlight "Marca-texto (Ctrl+Shift+H)" actions.highlight
      , divider
      , insert "tone-purple" Icon.block "Código" actions.code
      , insert "tone-green" Icon.task "Tarefa" actions.task
      , insert "tone-pink" Icon.card "Cartão" actions.card
      , insert "tone-yellow" Icon.formula "Fórmula" actions.formula
      , insert "tone-blue" Icon.link "Link" actions.link
      , divider
      , symbol Icon.outdent "Recuar (Shift+Tab)" actions.outdent
      , symbol Icon.indent "Avançar (Tab)" actions.indent
      , divider
      , symbol Icon.undo "Desfazer (Ctrl+Z)" actions.undo
      , symbol Icon.redo "Refazer (Ctrl+Shift+Z)" actions.redo
      , R.span { className: "save-state", children: [ R.text status ] }
      ]
  }
  where
  divider = R.span { className: "toolbar-divider" }

  symbol icon title effect = R.button
    { type: "button", title, onClick: handler_ effect, children: [ icon ] }

  insert tone icon label effect = R.button
    { className: tone, type: "button", onClick: handler_ effect, children: [ icon, R.text label ] }
