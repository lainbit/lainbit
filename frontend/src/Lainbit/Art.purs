module Lainbit.Art (art, prop, edge) where

import Prelude

import React.Basic (JSX)
import React.Basic.DOM as R

art :: String -> JSX
art scene = R.img { className: "art", src: "art/" <> scene <> ".webp", alt: "", draggable: false }

prop :: String -> JSX
prop scene = R.img { className: "prop", src: "props/" <> scene <> ".webp", alt: "", draggable: false }

edge :: JSX
edge = R.img { className: "branch", src: "scenery/branch.webp", alt: "", draggable: false }
