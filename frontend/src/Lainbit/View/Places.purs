module Lainbit.View.Places (places) where

import Prelude

import Data.Maybe (Maybe(..))
import Lainbit.Route (Route(..), href)
import Lainbit.Types (Stats)
import React.Basic (JSX, empty)
import React.Basic.DOM as R

type Props = { route :: Route, inTrail :: Boolean, stats :: Maybe Stats }

places :: Props -> JSX
places { route, inTrail, stats } = R.nav
  { className: "exam-group places"
  , children:
      [ R.ul_
          [ place { label: "Diário", target: Journal, mark: "is-bear", isHere: route == Journal, extra: empty }
          , place { label: "Páginas", target: Library, mark: "is-sheet", isHere: route == Library || route == Graph, extra: empty }
          , place { label: "Revisar", target: Review, mark: "is-cards", isHere: route == Review, extra: due }
          , place { label: "Trilha de computação", target: Trail, mark: "is-laptop", isHere: inTrail, extra: empty }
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
