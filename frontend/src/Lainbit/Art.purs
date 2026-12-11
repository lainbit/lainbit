module Lainbit.Art (art, edge) where

import Prelude

import React.Basic (JSX)
import React.Basic.DOM as R

art :: String -> JSX
art scene = R.img { className: "art", src: "art/" <> scene <> ".webp", alt: "", draggable: false }

edge :: JSX
edge = R.img { className: "branch", src: "scenery/branch.webp", alt: "", draggable: false }
