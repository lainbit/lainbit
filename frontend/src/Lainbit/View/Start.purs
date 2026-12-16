module Lainbit.View.Start (start) where

import Prelude

import Effect (Effect)
import Foreign.Object as Object
import Lainbit.Art (art, edge)
import Lainbit.Focus (Focus(..), studies, toggle)
import Lainbit.Route (Corner(..), Route(..), navigate)
import Lainbit.Types (Course(..))
import Lainbit.View.Icon as Icon
import Lainbit.View.Places (focusMarks, focusOptions)
import React.Basic (JSX)
import React.Basic.DOM as R
import React.Basic.Events (handler_)

type Props = { focus :: Focus, setFocus :: Focus -> Effect Unit, ready :: Boolean }

start :: Props -> JSX
start { focus, setFocus, ready } = R.div
  { className: "exam"
  , children:
      [ R.header
          { className: "cover tone-green"
          , children:
              [ edge
              , art "bit"
              , R.h1_ [ R.text "Vamos começar" ]
              , R.p_ [ R.text "Conta o que você estuda e o caderno se ajeita pra isso. Suas notas funcionam de qualquer jeito, então dá pra pular e só escrever." ]
              ]
          }
      , R.div
          { className: "sheet setup tone-green"
          , children:
              [ R.section_
                  [ R.h2_ [ R.text "O que você vai estudar?" ]
                  , R.p { className: "setup-note", children: [ R.text "Pode marcar os dois. Dá para mudar depois na barra lateral." ] }
                  , R.div { className: "area-choices", children: map area focusOptions }
                  ]
              , R.div
                  { className: "essay-tools"
                  , children:
                      [ R.button { type: "button", className: "primary", onClick: handler_ go, children: [ R.text "Continuar" ] }
                      , R.button { type: "button", className: "quiet", onClick: handler_ (setFocus focus *> navigate Journal), children: [ R.text "Pular, só quero anotar" ] }
                      ]
                  }
              ]
          }
      ]
  }
  where
  area o = R.button
    { key: o.title
    , type: "button"
    , role: "checkbox"
    , _aria: Object.singleton "checked" (if studies focus o.course then "true" else "false")
    , className: "area-choice" <> if studies focus o.course then " is-chosen" else ""
    , onClick: handler_ (setFocus (toggle o.course focus))
    , children:
        [ focusMarks o.marks
        , R.span { className: "focus-text", children: [ R.strong_ [ R.text o.title ], R.small_ [ R.text o.hint ] ] }
        , R.span { className: "focus-check", children: [ Icon.check ] }
        ]
    }

  go = do
    setFocus focus
    navigate case focus of
      Only Computing -> Path
      _ | not ready -> Exam Setup
      _ -> Journal
