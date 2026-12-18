module Lainbit.View.Together.Head (headOf, peeking) where

import Prelude

import React.Basic (JSX)
import React.Basic.DOM as R

peeking :: String -> JSX
peeking tone = R.img { className: "together-peeking", src: "friends/" <> tone <> "-head.webp", alt: "", width: "168", height: "144", draggable: false }

headOf :: String -> JSX
headOf tone = R.img { className: "together-head tone-" <> tone, src: "friends/" <> tone <> "-head.webp", alt: "", width: "168", height: "144", draggable: false }
