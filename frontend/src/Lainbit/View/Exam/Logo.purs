module Lainbit.View.Exam.Logo (logo) where

import Prelude

import Data.Array as Array
import Data.Maybe (Maybe(..))
import React.Basic (JSX)
import React.Basic.DOM as R
import React.Basic.DOM.SVG as SVG

logo :: String -> JSX
logo id = case fileOf id of
  Just file -> R.span { className: "exam-logo", children: [ R.img { src: "exams/" <> file, alt: "", draggable: false } ] }
  Nothing -> R.span { className: "exam-logo is-drawn", children: [ bubbles ] }

fileOf :: String -> Maybe String
fileOf = case _ of
  "enem" -> Just "enem.svg"
  "fuvest" -> Just "fuvest.webp"
  "unicamp" -> Just "unicamp.svg"
  "unesp" -> Just "unesp.svg"
  _ -> Nothing

bubbles :: JSX
bubbles = SVG.svg { viewBox: "0 0 64 20", children: Array.mapWithIndex bubble [ "10", "32", "54" ] }
  where
  bubble index cx = SVG.circle { key: cx, className: if index == 1 then "is-filled" else "", cx, cy: "10", r: "7" }
