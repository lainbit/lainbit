module Lainbit.View.Notes.Contents (Entry, contents) where

import Prelude

import Effect (Effect)
import Lainbit.Outline (RowId)
import Lainbit.Words.Notes (words)
import React.Basic (JSX)
import React.Basic.DOM as R
import React.Basic.DOM.Events (stopPropagation)
import React.Basic.Events (handler)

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
    , onClick: handler stopPropagation \_ -> onJump id
    , children: [ R.text text ]
    }
