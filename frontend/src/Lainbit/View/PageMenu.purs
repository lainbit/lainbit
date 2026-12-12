module Lainbit.View.PageMenu (Props, mkPageMenu) where

import Prelude

import Data.Maybe (Maybe(..), maybe)
import Effect (Effect)
import Foreign.Object as Object
import Lainbit.Dom (focusAt, onEscape)
import Lainbit.Tree (Steps, Target)
import Lainbit.Types (PageInfo)
import Lainbit.View.Icon as Icon
import Lainbit.View.Swatches (swatches)
import React.Basic (JSX, empty)
import React.Basic.DOM as R
import React.Basic.Events (handler_)
import React.Basic.Hooks (Component, component, useEffectOnce, useState', (/\))
import React.Basic.Hooks as React

type Props =
  { page :: PageInfo
  , x :: Number
  , y :: Number
  , steps :: Steps
  , isTopic :: Boolean
  , onSet :: String -> Maybe String -> Effect Unit
  , onMove :: Target -> Effect Unit
  , onBeside :: Effect Unit
  , onCreate :: Effect Unit
  , onRename :: Effect Unit
  , onDuplicate :: Effect Unit
  , onRemove :: Effect Unit
  , onClose :: Effect Unit
  }

mkPageMenu :: Component Props
mkPageMenu = component "PageMenu" \props -> React.do
  confirming /\ setConfirming <- useState' false

  useEffectOnce do
    focusAt "page-menu" 0
    onEscape props.onClose

  let
    { page, steps } = props
    pinned = Object.member "fixada" page.properties

    closing effect = do
      props.onClose
      effect

    action icon label effect = R.button { type: "button", role: "menuitem", onClick: handler_ effect, children: [ icon, R.text label ] }

    step icon title target = R.button
      { type: "button"
      , title
      , disabled: target == Nothing
      , onClick: handler_ (maybe (pure unit) props.onMove target)
      , children: [ icon ]
      }

  pure $ R.div
    { className: "page-menu-layer"
    , children:
        [ R.div { className: "scrim", onMouseDown: handler_ props.onClose }
        , R.div
            { id: "page-menu"
            , className: "popover page-menu"
            , role: "menu"
            , tabIndex: -1
            , style: R.css { "--x": show props.x <> "px", "--y": show props.y <> "px" }
            , children:
                [ swatches (Object.lookup "cor" page.properties) (props.onSet "cor")
                , R.div
                    { className: "options"
                    , children:
                        [ action Icon.plus "Página aqui dentro" (closing props.onCreate)
                        , action Icon.panel "Abrir ao lado" (closing props.onBeside)
                        , if props.isTopic then empty else action Icon.pencil "Renomear" (closing props.onRename)
                        , action Icon.copy "Duplicar" (closing props.onDuplicate)
                        , action Icon.pin (if pinned then "Desafixar" else "Fixar no topo") (closing (props.onSet "fixada" (if pinned then Nothing else Just "sim")))
                        , removal confirming (setConfirming true) closing props action
                        ]
                    }
                , R.div
                    { className: "steps"
                    , children:
                        [ R.span_ [ R.text "Mover" ]
                        , step Icon.up "Para cima" steps.up
                        , step Icon.down "Para baixo" steps.down
                        , step Icon.outdent "Tirar de dentro" steps.outward
                        , step Icon.indent "Pôr dentro da página de cima" steps.inward
                        ]
                    }
                ]
            }
        ]
    }

removal :: Boolean -> Effect Unit -> (Effect Unit -> Effect Unit) -> Props -> (JSX -> String -> Effect Unit -> JSX) -> JSX
removal confirming ask closing props action
  | props.isTopic = empty
  | confirming = R.button { className: "danger", type: "button", onClick: handler_ (closing props.onRemove), children: [ Icon.trash, R.text "Excluir mesmo" ] }
  | otherwise = action Icon.trash "Excluir" ask
