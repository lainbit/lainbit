module Lainbit.View.Exam.Timer (mkTimer) where

import Prelude

import Data.Maybe (Maybe(..))
import Lainbit.Exam.Clock as Clock
import React.Basic (empty)
import React.Basic.DOM as R
import React.Basic.Events (handler_)
import React.Basic.Hooks (Component, component, useEffectOnce, useState', (/\))
import React.Basic.Hooks as React

mkTimer :: Component Unit
mkTimer = component "ExamTimer" \_ -> React.do
  clock /\ setClock <- useState' Nothing

  useEffectOnce do
    Clock.current >>= setClock
    Clock.listen (Clock.current >>= setClock)

  pure case clock of
    Nothing -> empty
    Just now -> R.div
      { className: "exam-timer" <> (if now.left == 0 then " is-over" else if now.running then " is-running" else "")
      , children:
          [ R.a
              { href: now.href
              , children:
                  [ R.strong { role: "timer", children: [ R.text (if now.left == 0 then "Acabou o tempo" else Clock.face now.left) ] }
                  , R.span_ [ R.text now.label ]
                  ]
              }
          , if now.left == 0 then empty else R.button { type: "button", onClick: handler_ Clock.toggle, children: [ R.text (if now.running then "Pausar" else "Continuar") ] }
          , R.button { type: "button", onClick: handler_ Clock.stop, children: [ R.text (if now.left == 0 then "Fechar" else "Parar") ] }
          ]
      }
