module Lainbit.View.Shared (mkShared) where

import Prelude

import Data.Array as Array
import Data.Maybe (Maybe(..))
import Data.String (Pattern(..), contains, split)
import Effect (Effect)
import Lainbit.Api as Api
import Lainbit.Markup as Markup
import Lainbit.Route (Route(..), navigate)
import Lainbit.Share (Shared, unpack)
import Lainbit.Tree as Tree
import Lainbit.Types (PageInfo)
import Lainbit.Words.Pages (words)
import React.Basic.DOM as R
import React.Basic.Events (handler_)
import React.Basic.Hooks (Component, component, useEffect, useState', (/\))
import React.Basic.Hooks as React

type Props = { code :: String, pages :: Array PageInfo, onError :: String -> Effect Unit, onKept :: Effect Unit }

data Loading = Waiting | Broken | Ready Shared

mkShared :: Component Props
mkShared = component "Shared" \{ code, pages, onError, onKept } -> React.do
  loading /\ setLoading <- useState' Waiting
  saving /\ setSaving <- useState' false

  useEffect code do
    setLoading Waiting
    Api.run (const (setLoading Broken)) (unpack code) (setLoading <<< Ready)
    pure (pure unit)

  let
    keep shared = do
      let name = Tree.fresh shared.name pages
      setSaving true
      Api.run (\problem -> setSaving false *> onError problem) (Api.savePage name shared.blocks) \_ -> do
        setSaving false
        onKept
        navigate (Page name)

    line index block = R.p
      { key: show index
      , className: "shared-line"
      , style: R.css { paddingLeft: show (block.indent * 26) <> "px" }
      , children: Markup.render block.text
      }

    cardsIn shared = Array.length (Array.filter (\block -> contains (Pattern "#card") block.text) shared.blocks)

  pure case loading of
    Waiting -> R.p { className: "muted shared-page", children: [ R.text words.opening ] }
    Broken -> R.div { className: "shared-page", children: [ R.p_ [ R.text words.badLink ] ] }
    Ready shared -> R.article
      { className: "shared-page"
      , children:
          [ R.p { className: "shared-kicker", children: [ R.text words.sharedWithYou ] }
          , R.h1_ [ R.text shared.name ]
          , R.div
              { className: "shared-keep"
              , children:
                  [ R.p { className: "muted", children: [ R.text (words.sharedHint (cardsIn shared)) ] }
                  , R.button { type: "button", className: "primary", disabled: saving, onClick: handler_ (keep shared), children: [ R.text (if saving then words.keeping else words.keepCopy) ] }
                  ]
              }
          , R.div { className: "shared-body", children: Array.mapWithIndex line (Array.filter (\block -> not (contains (Pattern ":: ") block.text && block.indent == 0 && isProperty block.text)) shared.blocks) }
          ]
      }
  where
  isProperty text = Array.all (contains (Pattern ":: ")) (split (Pattern "\n") text)
