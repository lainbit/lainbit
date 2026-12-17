module Lainbit.View.Outliner.SelectionBar (selectionBar) where

import Prelude

import Data.Maybe (Maybe(..))
import Effect (Effect)
import Lainbit.Dom.Event (preventing)
import Lainbit.View.Icon as Icon
import Lainbit.View.Swatches (swatches)
import Lainbit.Words.Outliner (words)
import React.Basic (JSX)
import React.Basic.DOM as R
import React.Basic.Events (handler_)

type Props =
  { blocks :: Int
  , wordCount :: Int
  , onColor :: Maybe String -> Effect Unit
  , onDuplicate :: Effect Unit
  , onRemove :: Effect Unit
  , onClose :: Effect Unit
  }

selectionBar :: Props -> JSX
selectionBar props = R.div
  { className: "selection-bar"
  , onMouseDown: preventing (pure unit)
  , children:
      [ R.strong_ [ R.text (words.blocks props.blocks) ]
      , R.span { className: "selection-count", children: [ R.text (words.wordCount props.wordCount) ] }
      , swatches Nothing props.onColor
      , action words.duplicate Icon.copy props.onDuplicate
      , action words.remove Icon.trash props.onRemove
      , action words.close Icon.close props.onClose
      ]
  }

action :: String -> JSX -> Effect Unit -> JSX
action title icon effect = R.button { type: "button", title, onClick: handler_ effect, children: [ icon ] }
