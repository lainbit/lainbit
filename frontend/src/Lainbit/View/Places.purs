module Lainbit.View.Places (focusSwitch, places) where

import Prelude

import Data.Maybe (Maybe(..))
import Effect (Effect)
import Foreign.Object as Object
import React.Basic.Events (handler_)
import Lainbit.Route (Route(..), href)
import Lainbit.Types (Stats)
import Lainbit.Words.App (words)
import React.Basic (JSX, empty)
import React.Basic.DOM as R

type Props = { route :: Route, stats :: Maybe Stats }

places :: Props -> JSX
places { route, stats } = R.nav
  { className: "exam-group places"
  , children:
      [ R.ul_
          [ place { label: words.journal, target: Journal, mark: "is-bear", isHere: route == Journal, extra: empty }
          , place { label: words.review, target: Review, mark: "is-cards", isHere: route == Review, extra: due }
          ]
      ]
  }
  where
  due = case stats of
    Just { dueCards } | dueCards > 0 -> R.span { className: "due", children: [ R.text (show dueCards) ] }
    _ -> empty

  place { label, target, mark, isHere, extra } = R.li
    { key: href target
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

focusSwitch :: { focus :: String, choose :: String -> Effect Unit } -> JSX
focusSwitch { focus, choose } = R.div
  { className: "focus"
  , role: "group"
  , _aria: Object.singleton "labelledby" "focus-label"
  , children:
      [ R.span { id: "focus-label", className: "focus-label", children: [ R.text "Você estuda" ] }
      , R.div
          { className: "focus-switch"
          , children:
              [ chip "vestibular" "computacao" "Vestibular"
              , chip "computacao" "vestibular" "Computação"
              ]
          }
      ]
  }
  where
  isOn own = focus == "ambos" || focus == own

  chip own other label = R.button
    { type: "button"
    , className: if isOn own then "focus-chip is-on" else "focus-chip"
    , _aria: Object.singleton "pressed" (if isOn own then "true" else "false")
    , title: hint own other label
    , onClick: handler_ (choose (next own other))
    , children: [ R.text label ]
    }

  next own other
    | focus == "ambos" = other
    | focus == own = own
    | otherwise = "ambos"

  hint own other label
    | focus == "ambos" = "Esconder " <> (if other == "vestibular" then "Computação" else "Vestibular") <> " e ficar só com " <> label
    | focus == own = "Você está estudando só " <> label
    | otherwise = "Estudar " <> label <> " também"
