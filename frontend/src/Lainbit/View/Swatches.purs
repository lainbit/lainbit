module Lainbit.View.Swatches (swatches) where

import Prelude

import Data.Maybe (Maybe(..))
import Effect (Effect)
import Foreign.Object as Object
import Lainbit.Look (colors)
import React.Basic (JSX)
import React.Basic.DOM as R
import React.Basic.Events (handler_)

swatches :: Maybe String -> (Maybe String -> Effect Unit) -> JSX
swatches current choose = R.div
  { className: "swatches paints"
  , role: "group"
  , _aria: Object.singleton "label" "Cor"
  , children: [ swatch Nothing "" "Cor padrão" ] <> map (\color -> swatch (Just color.name) color.tone color.name) colors
  }
  where
  swatch value tone label = R.button
    { key: label
    , className: "swatch paint " <> tone <> (if value == current then " is-active" else "")
    , type: "button"
    , title: label
    , _aria: Object.singleton "pressed" (if value == current then "true" else "false")
    , onClick: handler_ (choose value)
    , children: [ R.span { className: "paint-bear" } ]
    }
