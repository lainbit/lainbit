module Lainbit.View.Areas (mkAreas, Corner(..)) where

import Prelude

import Data.Maybe (Maybe(..))
import Effect (Effect)
import Foreign.Object as Object
import Lainbit.Storage as Storage
import Lainbit.Route (Route(..), href)
import Lainbit.View.Icon as Icon
import React.Basic (empty)
import React.Basic.DOM as R
import React.Basic.Events (handler_)
import React.Basic.Hooks (Component, component, useEffect, useState', (/\))
import React.Basic.Hooks as React
import Lainbit.Words.Study (words)

data Corner = OnPath | InAreas | InProjects

derive instance Eq Corner

type Props = { here :: Maybe Corner, learned :: Int, total :: Int }

mkAreas :: Component Props
mkAreas = do
  saved <- Storage.readText foldedKey
  component "Areas" \{ here, learned, total } -> React.do
    folded /\ setFolded <- useState' (saved == Just "sim")

    useEffect (here /= Nothing) do
      when (here /= Nothing) (setFolded false)
      pure (pure unit)

    let
      fold :: Effect Unit
      fold = do
        Storage.writeText foldedKey (if folded then "nao" else "sim")
        setFolded (not folded)

      count
        | total == 0 = empty
        | otherwise = R.span
            { className: "area-count"
            , title: words.areas.done learned total
            , children: [ R.text (show learned <> "/" <> show total) ]
            }

      entry { corner, target, label, mark, extra } = R.li
        { key: label
        , children:
            [ R.a
                { className: "tree-row exam-row" <> if here == Just corner then " is-active" else ""
                , href: href target
                , children:
                    [ R.span { className: "exam-mark is-" <> mark }
                    , R.span { className: "tree-name", children: [ R.text label ] }
                    , extra
                    ]
                }
            ]
        }

    pure $ R.section
      { className: "exam-group areas"
      , children:
          [ R.div
              { className: "exam-head"
              , children:
                  [ R.button
                      { type: "button"
                      , className: if folded then "exam-fold" else "exam-fold is-open"
                      , _aria: Object.singleton "expanded" (if folded then "false" else "true")
                      , onClick: handler_ fold
                      , children: [ R.text words.computing, Icon.chevron ]
                      }
                  ]
              }
          , if folded then empty
            else R.ul_
              [ entry { corner: OnPath, target: Path, label: words.areas.course, mark: "Algorithms", extra: count }
              , entry { corner: InAreas, target: Trail "", label: words.areas.areas, mark: "Foundations", extra: empty }
              , entry { corner: InProjects, target: Projects, label: words.areas.projects, mark: "Software", extra: empty }
              ]
          ]
      }

foldedKey :: String
foldedKey = "lainbit.computing.folded"
