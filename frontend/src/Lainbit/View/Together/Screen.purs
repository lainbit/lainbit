module Lainbit.View.Together.Screen (mkScreen) where

import Prelude

import Data.Foldable (for_)
import Data.Nullable (Nullable, null)
import Lainbit.Together.Media (Stream)
import Lainbit.Together.Media as Media
import Lainbit.View.Together.Head (headOf)
import Lainbit.Words.Together (words)
import React.Basic.DOM as R
import React.Basic.Events (handler_)
import React.Basic.Hooks (Component, UnsafeReference(..), component, readRefMaybe, useEffect, useRef)
import React.Basic.Hooks as React
import Web.DOM.Node (Node)

mkScreen :: Component { name :: String, tone :: String, stream :: Stream }
mkScreen = component "TogetherScreen" \{ name, tone, stream } -> React.do
  node <- useRef (null :: Nullable Node)

  useEffect (UnsafeReference stream) do
    found <- readRefMaybe node
    for_ found (Media.attach stream)
    pure (pure unit)

  pure $ R.figure
    { className: "together-screen tone-" <> tone
    , children:
        [ R.video { ref: node, muted: true, autoPlay: true, playsInline: true }
        , R.figcaption_
            [ headOf tone
            , R.strong_ [ R.text (words.screenOf name) ]
            , R.button { type: "button", onClick: handler_ (readRefMaybe node >>= \found -> for_ found Media.enlarge), children: [ R.text words.enlarge ] }
            ]
        ]
    }
