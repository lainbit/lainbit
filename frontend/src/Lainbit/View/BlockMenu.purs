module Lainbit.View.BlockMenu (blockMenu) where

import Prelude

import Data.Maybe (Maybe, maybe)
import Effect (Effect)
import Lainbit.Format (Kind(..), isSameKind, label)
import Lainbit.View.Icon as Icon
import Lainbit.View.Swatches (swatches)
import React.Basic (JSX, empty)
import React.Basic.DOM as R
import React.Basic.DOM.Events (stopPropagation)
import React.Basic.Events (handler, handler_)

type Props =
  { kind :: Maybe Kind
  , color :: Maybe String
  , onKind :: Kind -> Effect Unit
  , onColor :: Maybe String -> Effect Unit
  , onUp :: Effect Unit
  , onDown :: Effect Unit
  , onDuplicate :: Effect Unit
  , onRemove :: Effect Unit
  , onClose :: Effect Unit
  }

blockMenu :: Props -> JSX
blockMenu props = R.div
  { className: "popover-layer"
  , onClick: handler stopPropagation \_ -> pure unit
  , children:
      [ R.div { className: "scrim", onMouseDown: handler_ props.onClose }
      , R.div
          { id: "block-menu"
          , className: "popover block-menu"
          , role: "menu"
          , tabIndex: -1
          , children:
              [ swatches props.color props.onColor
              , maybe empty kinds props.kind
              , R.div
                  { className: "options"
                  , children:
                      [ action Icon.up "Mover para cima" "Alt ↑" props.onUp
                      , action Icon.down "Mover para baixo" "Alt ↓" props.onDown
                      , action Icon.copy "Duplicar" "Ctrl D" props.onDuplicate
                      , action Icon.trash "Excluir" "Delete" props.onRemove
                      ]
                  }
              ]
          }
      ]
  }
  where
  kinds current = R.div
    { className: "kinds"
    , children:
        [ kindButton current Text Icon.text
        , kindButton current Title Icon.title
        , kindButton current Subtitle Icon.subtitle
        , kindButton current Heading Icon.heading
        , kindButton current Bullet Icon.list
        , kindButton current (Number "1. ") Icon.numbers
        , kindButton current Task Icon.task
        , kindButton current Toggle Icon.chevron
        , kindButton current Quote Icon.quote
        , kindButton current Callout Icon.callout
        ]
    }

  kindButton current kind icon = R.button
    { className: if isSameKind current kind then "is-active" else ""
    , type: "button"
    , onClick: handler_ (props.onKind kind)
    , children: [ icon, R.text (label kind) ]
    }

  action icon name keys effect = R.button
    { type: "button"
    , onClick: handler_ effect
    , children: [ icon, R.text name, R.span { className: "keys", children: [ R.text keys ] } ]
    }
