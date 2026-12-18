module Lainbit.View.Careers (mkCareers) where

import Prelude

import Data.Array as Array
import Data.Maybe (Maybe(..))
import Effect (Effect)
import Foreign.Object as Object
import Lainbit.Route (Route(..), href)
import Lainbit.Storage as Storage
import Lainbit.Types (Course(..), Track)
import Lainbit.View.Icon as Icon
import React.Basic (empty)
import React.Basic.DOM as R
import React.Basic.Events (handler_)
import React.Basic.Hooks (Component, component, useEffect, useState', (/\))
import React.Basic.Hooks as React

type Props = { here :: String, drilling :: Boolean, inside :: Boolean, tracks :: Array Track }

mkCareers :: Component Props
mkCareers = do
  saved <- Storage.readText foldedKey
  component "Careers" \{ here, drilling, inside, tracks } -> React.do
    folded /\ setFolded <- useState' (saved == Just "folded")

    useEffect inside do
      when inside (setFolded false)
      pure (pure unit)

    let
      fold :: Effect Unit
      fold = do
        Storage.writeText foldedKey (if folded then "open" else "folded")
        setFolded (not folded)

      count track
        | track.learned == 0 = empty
        | otherwise = R.span { className: "area-count", children: [ R.text (show track.learned <> "/" <> show track.total) ] }

      drillEntry = R.li
        { key: "questoes"
        , children:
            [ R.a
                { className: "tree-row exam-row" <> if drilling then " is-active" else ""
                , href: href (Drills "")
                , children:
                    [ R.span { className: "exam-mark is-sheet" }
                    , R.span { className: "tree-name", children: [ R.text "Questões" ] }
                    ]
                }
            ]
        }

      entry track = R.li
        { key: track.track
        , children:
            [ R.a
                { className: "tree-row exam-row" <> if inside && not drilling && here == track.track then " is-active" else ""
                , href: href (Careers track.track)
                , children:
                    [ R.span { className: "exam-mark is-" <> track.track }
                    , R.span { className: "tree-name", children: [ R.text track.name ] }
                    , count track
                    ]
                }
            ]
        }

    pure $ R.section
      { className: "exam-group careers"
      , children:
          [ R.div
              { className: "exam-head"
              , children:
                  [ R.button
                      { type: "button"
                      , className: if folded then "exam-fold" else "exam-fold is-open"
                      , _aria: Object.singleton "expanded" (if folded then "false" else "true")
                      , onClick: handler_ fold
                      , children: [ R.text "Concursos", Icon.chevron ]
                      }
                  ]
              }
          , if folded then empty
            else R.ul_ ([ drillEntry ] <> map entry (Array.filter (\t -> t.course == CivilService) tracks))
          ]
      }

foldedKey :: String
foldedKey = "lainbit.careers.folded"
