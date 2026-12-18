module Lainbit.View.Together.Modal (mkModal) where

import Prelude

import Effect (Effect)
import Foreign.Object as Object
import Lainbit.Dom.Element (withId)
import Lainbit.Dom.Popover (raise)
import Lainbit.View.Drawer as Drawer
import Lainbit.View.Icon as Icon
import Lainbit.View.Together.Scene (sceneId)
import Lainbit.Words.Together (words)
import React.Basic (JSX)
import React.Basic.DOM as R
import React.Basic.Events (handler_)
import React.Basic.Hooks (Component, component, useEffectOnce)
import React.Basic.Hooks as React

mkModal :: Component { label :: String, close :: Effect Unit, content :: JSX }
mkModal = component "TogetherModal" \{ label, close, content } -> React.do
  useEffectOnce do
    withId veilId raise
    Drawer.hold modalId sceneId close

  pure $ R.div
    { id: veilId
    , className: "together-veil"
    , children:
        [ R.div
            { id: modalId
            , className: "together-modal"
            , role: "dialog"
            , tabIndex: -1
            , _aria: Object.fromHomogeneous { modal: "true", label }
            , children:
                [ R.button { type: "button", className: "together-close", title: words.close, _aria: Object.singleton "label" words.close, onClick: handler_ close, children: [ Icon.close ] }
                , R.div { className: "together-modal-body", children: [ content ] }
                ]
            }
        ]
    }

veilId :: String
veilId = "together-veil"

modalId :: String
modalId = "together-modal"
