module Lainbit.View.Places (Focus, focusOptions, focusMarks, mkFocusSwitch, places, studies, toggled) where

import Prelude

import Data.Array as Array
import Data.Maybe (Maybe(..), fromMaybe)
import Lainbit.View.Icon as Icon
import React.Basic.Hooks (Component, component, useState', (/\))
import React.Basic.Hooks as React
import Effect (Effect)
import Foreign.Object as Object
import React.Basic.Events (handler_)
import Lainbit.Route (Route(..), href)
import Lainbit.Types (Stats)
import React.Basic (JSX, empty)
import React.Basic.DOM as R

type Props = { route :: Route, stats :: Maybe Stats }

places :: Props -> JSX
places { route, stats } = R.nav
  { className: "exam-group places"
  , children:
      [ R.ul_
          [ place { label: "Diário", target: Journal, mark: "is-bear", isHere: route == Journal, extra: empty }
          , place { label: "Revisar", target: Review, mark: "is-cards", isHere: route == Review, extra: due }
          ]
      ]
  }
  where
  due = case stats of
    Just { dueCards } | dueCards > 0 -> R.span { className: "due", children: [ R.text (show dueCards) ] }
    _ -> empty

  place { label, target, mark, isHere, extra } = R.li
    { key: label
    , children:
        [ R.a
            { className: "tree-row exam-row" <> if isHere then " is-active" else ""
            , href: href target
            , children:
                [ R.span { className: "exam-mark " <> mark }
                , R.span { className: "tree-name", children: [ R.text label ] }
                , extra
                ]
            }
        ]
    }

type Focus = { focus :: String, choose :: String -> Effect Unit }

focusOptions :: Array { value :: String, title :: String, hint :: String, marks :: Array String }
focusOptions =
  [ { value: "vestibular", title: "Vestibular", hint: "Enem, Fuvest e outras provas", marks: [ "is-flame" ] }
  , { value: "computacao", title: "Computação", hint: "Um curso de faculdade inteiro", marks: [ "is-laptop" ] }
  ]

toggled :: String -> String -> String
toggled focus own
  | focus == "ambos" = if own == "vestibular" then "computacao" else "vestibular"
  | focus == own = own
  | otherwise = "ambos"

studies :: String -> String -> Boolean
studies focus own = focus == "ambos" || focus == own

focusMarks :: Array String -> JSX
focusMarks marks = R.span
  { className: "focus-marks" <> if Array.length marks > 1 then " is-pair" else ""
  , children: map (\mark -> R.span { key: mark, className: "focus-mark " <> mark, children: [] }) marks
  }

mkFocusSwitch :: Component Focus
mkFocusSwitch = component "FocusSwitch" \{ focus, choose } -> React.do
  isOpen /\ setOpen <- useState' false

  let
    current = fromMaybe { value: "ambos", title: "Vestibular e Computação", hint: "", marks: [ "is-flame", "is-laptop" ] } (Array.find (\o -> o.value == focus) focusOptions)

    isOn o = studies focus o.value

    isLast o = focus == o.value

    option o = R.li
      { key: o.value
      , children:
          [ R.button
              { type: "button"
              , className: "focus-option" <> if isOn o then " is-chosen" else ""
              , role: "menuitemcheckbox"
              , _aria: Object.singleton "checked" (if isOn o then "true" else "false")
              , title: if isLast o then "Pelo menos uma fica marcada" else ""
              , onClick: handler_ (choose (toggled focus o.value))
              , children:
                  [ focusMarks o.marks
                  , R.span { className: "focus-text", children: [ R.strong_ [ R.text o.title ], R.small_ [ R.text o.hint ] ] }
                  , R.span { className: "focus-check", children: [ Icon.check ] }
                  ]
              }
          ]
      }

  pure $ R.div
    { className: "focus" <> if isOpen then " is-open" else ""
    , children:
        [ R.button
            { type: "button"
            , className: "focus-current"
            , title: "Trocar o que você estuda"
            , _aria: Object.fromHomogeneous { expanded: if isOpen then "true" else "false", haspopup: "menu" }
            , onClick: handler_ (setOpen (not isOpen))
            , children:
                [ focusMarks current.marks
                , R.span
                    { className: "focus-text"
                    , children: [ R.small_ [ R.text "Você estuda" ], R.strong_ [ R.text (current.title) ] ]
                    }
                , Icon.chevron
                ]
            }
        , if isOpen then R.div
            { className: "focus-options"
            , children:
                [ R.p { className: "focus-hint", children: [ R.text "Marque uma ou as duas. O que ficar desmarcado some da barra." ] }
                , R.ul { role: "menu", children: map option focusOptions }
                , R.button { type: "button", className: "focus-done", onClick: handler_ (setOpen false), children: [ R.text "Pronto" ] }
                ]
            }
          else empty
        ]
    }
