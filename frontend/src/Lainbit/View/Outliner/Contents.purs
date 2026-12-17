module Lainbit.View.Outliner.Contents (Entry, contents) where

import Prelude

import Effect (Effect)
import Lainbit.Dom.Event (stopping)
import Lainbit.Outline (RowId)
import Lainbit.Words.Outliner (words)
import React.Basic (JSX)
import React.Basic.DOM as R

type Entry = { id :: RowId, level :: Int, text :: String }

contents :: (RowId -> Effect Unit) -> Array Entry -> JSX
contents onJump entries = R.nav
  { className: "contents"
  , children: case entries of
      [] -> [ R.span { className: "muted", children: [ R.text words.contentsEmpty ] } ]
      _ -> map entry entries
  }
  where
  entry { id, level, text } = R.button
    { key: show id
    , type: "button"
    , style: R.css { "--level": level }
    , onClick: stopping $ onJump id
    , children: [ R.text text ]
    }
