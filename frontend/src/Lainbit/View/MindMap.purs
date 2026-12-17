module Lainbit.View.MindMap (Node(..), isMap, branchesOf, mindMap) where

import Prelude

import Data.Array as Array
import Data.Maybe (Maybe(..), fromMaybe)
import Data.String (Pattern(..), split)
import Effect (Effect)
import Lainbit.Outline (Doc, RowId)
import Lainbit.Outline as Outline
import Lainbit.View.Icon as Icon
import Lainbit.Words.Outliner (words)
import React.Basic (JSX, empty)
import React.Basic.DOM as R
import React.Basic.Events (handler_)

newtype Node = Node { id :: RowId, text :: String, kids :: Array Node }

isMap :: Outline.Row -> Boolean
isMap row = Array.elem "#map" (split (Pattern " ") row.text)

branchesOf :: RowId -> Doc -> Array Node
branchesOf id doc = fromMaybe [] do
  at <- Array.findIndex (\row -> row.id == id) doc.rows
  root <- Array.index doc.rows at
  let { init: inside } = Array.span (\row -> row.indent > root.indent) (Array.drop (at + 1) doc.rows)
  pure (nodes inside)

nodes :: Array Outline.Row -> Array Node
nodes rows = case Array.uncons rows of
  Nothing -> []
  Just { head, tail } ->
    let
      { init: inside, rest } = Array.span (\row -> row.indent > head.indent) tail
    in
      Array.cons (Node { id: head.id, text: head.text, kids: nodes inside }) (nodes rest)

tones :: Array String
tones = [ "tone-pink", "tone-blue", "tone-green", "tone-orange", "tone-purple", "tone-yellow", "tone-coral", "tone-lime" ]

mindMap :: { root :: Array JSX, branches :: Array Node, render :: String -> Array JSX, onList :: Effect Unit } -> JSX
mindMap { root, branches, render, onList } = R.div
  { className: "mind-map"
  , contentEditable: false
  , children:
      [ R.div
          { className: "mind-node is-root"
          , children:
              [ R.div { className: "mind-label", children: root }
              , kids (Array.mapWithIndex (\index node -> branch (fromMaybe "" (Array.index tones (index `mod` Array.length tones))) node) branches)
              ]
          }
      , R.button
          { type: "button"
          , className: "mind-list"
          , onClick: handler_ onList
          , children: [ Icon.list, R.text words.picture.outline ]
          }
      ]
  }
  where
  branch tone (Node node) = R.div
    { key: show node.id
    , className: "mind-node " <> tone
    , children:
        [ R.div { className: "mind-label", children: render node.text }
        , kids (map (branch "") node.kids)
        ]
    }
  kids children = if Array.null children then empty else R.div { className: "mind-kids", children }
