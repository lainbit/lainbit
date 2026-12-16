module Lainbit.View.PageMenu (Props, mkPageMenu) where

import Prelude

import Data.Maybe (Maybe(..), maybe)
import Effect (Effect)
import Lainbit.Dom (focusAt, onEscape)
import Lainbit.Properties as Properties
import Lainbit.Tree (Steps, Target)
import Lainbit.Types (PageInfo)
import Lainbit.View.Icon as Icon
import Lainbit.View.Swatches (swatches)
import Lainbit.Words.Pages (words)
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
  , onSet :: Properties.Property -> Maybe String -> Effect Unit
  , onMove :: Target -> Effect Unit
  , onBeside :: Effect Unit
  , onCreate :: Effect Unit
  , onRename :: Effect Unit
  , onDuplicate :: Effect Unit
  , onShare :: Effect Unit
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
    pinned = Properties.has Properties.Pinned page.properties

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
                [ swatches (Properties.lookup Properties.Color page.properties) (props.onSet Properties.Color)
                , R.div
                    { className: "options"
                    , children:
                        [ action Icon.plus words.pageInside (closing props.onCreate)
                        , action Icon.panel words.openBeside (closing props.onBeside)
                        , if props.isTopic then empty else action Icon.pencil words.rename (closing props.onRename)
                        , action Icon.copy words.duplicate (closing props.onDuplicate)
                        , action Icon.link words.share (closing props.onShare)
                        , action Icon.pin (if pinned then words.unpin else words.pinToTop) (closing (props.onSet Properties.Pinned (Properties.flag (not pinned))))
                        , removal confirming (setConfirming true) closing props action
                        ]
                    }
                , R.div
                    { className: "steps"
                    , children:
                        [ R.span_ [ R.text words.move ]
                        , step Icon.up words.moveUp steps.up
                        , step Icon.down words.moveDown steps.down
                        , step Icon.outdent words.moveOut steps.outward
                        , step Icon.indent words.moveIn steps.inward
                        ]
                    }
                ]
            }
        ]
    }

removal :: Boolean -> Effect Unit -> (Effect Unit -> Effect Unit) -> Props -> (JSX -> String -> Effect Unit -> JSX) -> JSX
removal confirming ask closing props action
  | props.isTopic = empty
  | confirming = R.button { className: "danger", type: "button", onClick: handler_ (closing props.onRemove), children: [ Icon.trash, R.text words.reallyRemove ] }
  | otherwise = action Icon.trash words.remove ask
