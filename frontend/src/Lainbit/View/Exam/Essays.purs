module Lainbit.View.Exam.Essays (mkEssays) where

import Prelude

import Data.Array as Array
import Data.Foldable (sum)
import Data.Maybe (Maybe(..), maybe)
import Data.String (trim)
import Lainbit.Art (art, edge)
import Lainbit.Dom (onEdit)
import Lainbit.Exam (Essay, isMarked)
import Lainbit.Exam.Days (brief, fromIso, toIso)
import Lainbit.Exam.Store as Store
import Lainbit.Exam.Themes (Theme, guide, themes)
import Lainbit.Route (Corner(..), Route(..), href, navigate)
import Lainbit.View.Exam.Desk (Desk, strip)
import React.Basic (empty)
import React.Basic.DOM as R
import React.Basic.DOM.Events (preventDefault)
import React.Basic.Events (handler, handler_)
import React.Basic.Hooks (Component, component, useState', (/\))
import React.Basic.Hooks as React

mkEssays :: Component Desk
mkEssays = component "ExamEssays" \desk -> React.do
  own /\ setOwn <- useState' ""

  let
    { plan } = desk
    takes id = Array.any (\exam -> exam.id == id) plan.exams
    written = Array.reverse (Array.sortWith _.day plan.essays)
    offered = case Array.filter (takes <<< _.exam) themes of
      [] -> themes
      found -> found

    begin :: Theme -> _
    begin theme = do
      id <- Store.freshId
      desk.revise \now -> now
        { essays = Array.snoc now.essays
            { id, day: toIso desk.day, exam: theme.exam, theme: theme.text, source: theme.source, answers: [], text: "", marks: [], finished: Nothing }
        }
      navigate (Exam (EssayOn id))

    beginOwn = when (trim own /= "") (begin { exam: if takes "enem" then "enem" else maybe "other" _.id (Array.head plan.exams), source: "", text: trim own })

    essayRow :: Essay -> _
    essayRow essay = R.li
      { key: essay.id
      , children:
          [ R.a
              { href: href (Exam (EssayOn essay.id))
              , children:
                  [ R.span { className: "theme-source", children: [ R.text (maybe "" brief (fromIso essay.day)) ] }
                  , R.strong_ [ R.text essay.theme ]
                  , R.span { className: "theme-mark", children: [ R.text (markOf essay) ] }
                  ]
              }
          ]
      }

    markOf essay
      | isMarked essay = show (sum essay.marks)
      | essay.finished /= Nothing = "pronta"
      | otherwise = "rascunho"

    themeRow theme = R.li
      { key: theme.source
      , children:
          [ R.button
              { type: "button"
              , onClick: handler_ (begin theme)
              , children:
                  [ R.span { className: "theme-source", children: [ R.text theme.source ] }
                  , R.strong_ [ R.text theme.text ]
                  ]
              }
          ]
      }

  pure $ R.div
    { className: "exam"
    , children:
        [ R.header
            { className: "cover tone-coral"
            , children:
                [ edge
                , art "Writing"
                , R.h1_ [ R.text "Redação" ]
                , R.p_ [ R.text "Uma por semana já cria o costume." ]
                ]
            }
        , strip Essays
        , R.div
            { className: "sheet tone-coral"
            , children:
                [ if Array.null written then empty else R.section_ [ R.h2_ [ R.text "As suas" ], R.ul { className: "essay-themes", children: map essayRow written } ]
                , R.section_
                    [ R.h2_ [ R.text "Escolha um tema" ]
                    , R.form
                        { className: "own-theme"
                        , onSubmit: handler preventDefault \_ -> beginOwn
                        , children:
                            [ R.input
                                { type: "text"
                                , value: own
                                , placeholder: "Escreva o tema que o professor passou"
                                , title: "Tema próprio"
                                , onChange: onEdit (setOwn <<< _.value)
                                }
                            , R.button { type: "submit", className: "primary", disabled: trim own == "", children: [ R.text "Começar" ] }
                            ]
                        }
                    , R.p { className: "muted", children: [ R.text "Ou um que já caiu na prova" ] }
                    , R.ul { className: "essay-themes", children: map themeRow offered }
                    ]
                , if takes "enem" then R.p_ [ R.a { href: guide.url, target: "_blank", rel: "noreferrer", children: [ R.text guide.label ] } ] else empty
                ]
            }
        ]
    }
