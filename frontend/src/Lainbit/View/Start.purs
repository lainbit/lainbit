module Lainbit.View.Start (start) where

import Prelude

import Effect (Effect)
import Foreign.Object as Object
import Lainbit.Art (art, edge)
import Lainbit.Focus (Focus, courses, studies, toggle)
import Lainbit.Route (Corner(..), Route(..), navigate)
import Lainbit.Types (Course(..))
import Lainbit.View.Icon as Icon
import Lainbit.View.Places (focusOptions)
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
              , R.p_ [ R.text "Me conta o que você está estudando que eu organizo o resto. Se quiser só anotar, tudo bem também, é só pular." ]
              ]
          }
      , R.div
          { className: "sheet setup tone-green"
          , children:
              [ R.section_
                  [ R.h2_ [ R.text "O que você está estudando?" ]
                  , R.p { className: "setup-note", children: [ R.text "Pode marcar mais de um. Dá pra mudar depois." ] }
                  , R.div { className: "welcome-choices", children: map area focusOptions }
                  ]
              , R.div
                  { className: "essay-tools"
                  , children:
                      [ R.button { type: "button", className: "primary", onClick: handler_ go, children: [ R.text "Continuar" ] }
                      , R.button { type: "button", className: "quiet", onClick: handler_ (setFocus focus *> navigate Journal), children: [ R.text "Agora não, só quero anotar" ] }
                      ]
                  }
              ]
          }
      ]
  }
  where
  area o =
    let
      look = paint o.course
    in
      R.button
        { key: o.title
        , type: "button"
        , role: "checkbox"
        , _aria: Object.singleton "checked" (if studies focus o.course then "true" else "false")
        , className: "welcome-choice " <> look.tone <> if studies focus o.course then " is-chosen" else ""
        , onClick: handler_ (setFocus (toggle o.course focus))
        , children:
            [ R.span { className: "welcome-art", children: [ art look.art ] }
            , R.span { className: "welcome-text", children: [ R.strong_ [ R.text o.title ], R.small_ [ R.text look.hint ] ] }
            , R.span { className: "focus-check", children: [ Icon.check ] }
            ]
        }

  paint Enem = { tone: "tone-orange", art: "flame", hint: "Enem, Fuvest e outras provas, com um pouquinho por dia" }
  paint Computing = { tone: "tone-purple", art: "Algorithms", hint: "Tudo de uma faculdade de computação, em cursos gratuitos" }
  paint CivilService = { tone: "tone-blue", art: "CivilService", hint: "As básicas de todo edital e as disciplinas de cada carreira, em cursos gratuitos" }

  go = do
    setFocus focus
    navigate case courses focus of
      [ Computing ] -> Path
      [ CivilService ] -> Careers ""
      _ | not ready -> Exam Setup
      _ -> Journal
