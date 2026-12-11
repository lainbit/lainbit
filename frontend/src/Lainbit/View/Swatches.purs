module Lainbit.View.Swatches (swatches) where

import Prelude

import Data.Maybe (Maybe(..))
import Effect (Effect)
import Lainbit.Look (colors)
import React.Basic (JSX)
import React.Basic.DOM as R
import React.Basic.Events (handler_)

swatches :: Maybe String -> (Maybe String -> Effect Unit) -> JSX
swatches current choose = R.div
  { className: "swatches"
  , children: [ swatch Nothing "" "Cor padrão" ] <> map (\color -> swatch (Just color.name) color.tone color.name) colors
  }
  where
  swatch value tone label = R.button
    { key: label
    , className: "swatch " <> tone <> (if value == current then " is-active" else "")
    , type: "button"
    , title: label
    , onClick: handler_ (choose value)
    }
