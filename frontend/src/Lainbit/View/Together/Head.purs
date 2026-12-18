module Lainbit.View.Together.Head (headNamed, headOf, names, peeking) where

import Prelude

import Data.Array as Array
import Data.Maybe (Maybe(..))
import React.Basic (JSX)
import React.Basic.DOM as R

peeking :: String -> JSX
peeking tone = R.img { className: "together-peeking", src: "friends/" <> tone <> "-head.webp", alt: "", width: "168", height: "144", draggable: false }

headOf :: String -> JSX
headOf tone = R.img { className: "together-head tone-" <> tone, src: "friends/" <> tone <> "-head.webp", alt: "", width: "168", height: "144", draggable: false }

headNamed :: forall one. String -> { name :: String, tone :: String | one } -> JSX
headNamed state { name, tone } = R.img { key: tone, className: "together-head tone-" <> tone <> state, src: "friends/" <> tone <> "-head.webp", alt: name, title: name, width: "168", height: "144", draggable: false }

names :: Array String -> String
names found = case Array.unsnoc found of
  Just { init, last } | not (Array.null init) -> Array.intercalate ", " init <> " e " <> last
  _ -> Array.intercalate "" found
