module Lainbit.View.Areas (mkAreas) where

import Prelude

import Data.Maybe (Maybe(..), isJust)
import Effect (Effect)
import Foreign.Object as Object
import Lainbit.Dom (store, stored)
import Lainbit.Route (Route(..), href)
import Lainbit.Types (Track)
import Lainbit.View.Icon as Icon
import React.Basic (empty)
import React.Basic.DOM as R
import React.Basic.Events (handler_)
import React.Basic.Hooks (Component, component, useEffect, useState', (/\))
import React.Basic.Hooks as React

mkAreas :: Component { tracks :: Array Track, shown :: Maybe String }
mkAreas = do
  saved <- stored openKey
  component "Areas" \{ tracks, shown } -> React.do
    open /\ setOpen <- useState' (saved == Just "sim")

    useEffect (isJust shown) do
      when (isJust shown) (setOpen true)
      pure (pure unit)

    let
      toggle :: Effect Unit
      toggle = do
        store openKey (if open then "nao" else "sim")
        setOpen (not open)

      area track = R.li
        { key: track.track
        , children:
            [ R.a
                { className: "tree-row exam-row" <> if shown == Just track.track then " is-active" else ""
                , href: href (Trail track.track)
                , children:
                    [ R.span { className: "exam-mark is-" <> track.track }
                    , R.span { className: "tree-name", children: [ R.text track.name ] }
                    , if track.learned == 0 then empty
                      else R.span { className: "area-count", children: [ R.text (show track.learned <> " de " <> show track.total) ] }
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
                      , className: if open then "exam-fold is-open" else "exam-fold"
                      , _aria: Object.singleton "expanded" (if open then "true" else "false")
                      , onClick: handler_ toggle
                      , children: [ R.text "Computação", Icon.chevron ]
                      }
                  ]
              }
          , if open then R.ul_ (map area tracks) else empty
          ]
      }

openKey :: String
openKey = "lainbit.areas.open"
