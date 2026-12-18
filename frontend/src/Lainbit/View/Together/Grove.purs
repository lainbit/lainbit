module Lainbit.View.Together.Grove (Grove, mkGrove, bloomed, painted, seat) where

import Prelude

import Data.Array as Array
import Data.Int (round, toNumber)
import Data.Maybe (fromMaybe)
import Data.String.CodeUnits as Units
import Foreign.Object as Object
import React.Basic (JSX, element, empty)
import React.Basic.DOM as R
import React.Basic.Hooks (Component, memo', reactComponent)

type Tuft = { picture :: Int, left :: Number, top :: Number, width :: Number }

seat :: Int -> String
seat place = "is-seat-" <> show place

type Grove = { bloom :: Number, isFalling :: Boolean }

bloomed :: Number -> Number
bloomed share = toNumber (round (share * 200.0)) / 200.0

mkGrove :: Component Grove
mkGrove = element <$> memo' eq (reactComponent "Grove" (pure <<< draw))

draw :: Grove -> JSX
draw { bloom, isFalling } = R.div
  { className: "grove"
  , children:
      [ R.img { className: "grove-moon", src: "grove/moon.webp", alt: "", width: "680", height: "680", draggable: false }
      , R.img { className: "grove-island", src: "grove/island.webp", alt: "", width: "1000", height: "363", draggable: false }
      , R.div { className: "grove-tree", children: map tuft behind <> [ R.img { className: "grove-bones", src: "grove/tree.webp", alt: "", width: "870", height: "530", draggable: false } ] <> map tuft before }
      , if isFalling then R.div { className: "grove-petals", children: map petal (Array.range 1 14) } else empty
      ]
  }
  where
  behind = Array.filter (\one -> one.picture < backs) tufts
  before = Array.filter (\one -> one.picture >= backs) tufts

  tuft one = R.img
    { key: show one.picture
    , className: "grove-tuft"
    , src: "grove/tuft-" <> show one.picture <> ".webp"
    , alt: ""
    , draggable: false
    , style: R.css { left: percent one.left, top: percent one.top, width: percent one.width, transform: "scale(" <> show (grown one.picture) <> ")" }
    }

  grown picture =
    let
      turn = toNumber (fromMaybe 0 (Array.elemIndex picture order)) / toNumber (Array.length order)
      share = max 0.0 (min 1.0 ((bloom - turn * 0.86) / 0.14))
    in
      toNumber (round (share * 1000.0)) / 1000.0

  petal index = R.span { key: show index, className: "grove-petal", children: [] }

painted :: String -> JSX
painted time = R.strong
  { className: "together-time"
  , role: "timer"
  , _aria: Object.singleton "label" time
  , children: Array.mapWithIndex digit (Units.toCharArray time)
  }
  where
  digit index glyph = R.span
    { key: show index
    , className: if glyph == ':' then "is-colon" else ""
    , children: [ R.text (Units.singleton glyph) ]
    }

percent :: Number -> String
percent amount = show amount <> "%"

backs :: Int
backs = 9

order :: Array Int
order = [ 13, 10, 7, 16, 18, 5, 14, 1, 11, 6, 3, 19, 12, 0, 9, 2, 15, 4, 17, 8 ]

tufts :: Array Tuft
tufts = Array.mapWithIndex (\picture { left, top, width } -> { picture, left, top, width })
  [ { left: 38.28, top: 3.38, width: 34.32 }
  , { left: 54.62, top: 12.24, width: 30.24 }
  , { left: 27.02, top: 12.88, width: 27.21 }
  , { left: 71.16, top: 26.02, width: 24.57 }
  , { left: 42.35, top: 22.7, width: 32.1 }
  , { left: 20.57, top: 25.19, width: 17.66 }
  , { left: 7.41, top: 15.82, width: 16.96 }
  , { left: 80.63, top: 19.71, width: 17.7 }
  , { left: 41.23, top: 0.45, width: 25.93 }
  , { left: 63.94, top: 33.93, width: 24.34 }
  , { left: 35.05, top: 19.13, width: 31.64 }
  , { left: 19.88, top: 23.79, width: 17.66 }
  , { left: 12.15, top: 26.72, width: 14.64 }
  , { left: 7.22, top: 32.14, width: 9.59 }
  , { left: 52.87, top: 27.3, width: 24.77 }
  , { left: 29.77, top: 32.53, width: 17.97 }
  , { left: 41.46, top: 39.54, width: 14.75 }
  , { left: 45.57, top: 9.95, width: 28.18 }
  , { left: 31.79, top: 12.63, width: 21.04 }
  , { left: 69.95, top: 16.01, width: 20.34 }
  ]
