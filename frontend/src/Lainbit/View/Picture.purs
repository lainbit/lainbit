module Lainbit.View.Picture (mkPicture) where

import Prelude

import Effect (Effect)
import Effect.Aff (launchAff_)
import Effect.Class (liftEffect)
import Lainbit.Dom (onEdit)
import Lainbit.Picture (Found(..), Picture, hearKept, look)
import Lainbit.View.Icon as Icon
import Lainbit.Words.Outliner (words)
import React.Basic.DOM as R
import React.Basic.Events (handler_)
import React.Basic.Hooks (Component, component, useEffect, useState', (/\))
import React.Basic.Hooks as React

type Props =
  { picture :: Picture
  , onCaption :: String -> Effect Unit
  , onRemove :: Effect Unit
  }

mkPicture :: Component Props
mkPicture = component "Picture" \{ picture, onCaption, onRemove } -> React.do
  shown /\ setShown <- useState' Busy

  useEffect picture.source do
    let
      load = launchAff_ do
        found <- look picture.source
        liftEffect (setShown found)
    load
    hearKept picture.source load

  pure $ R.figure
    { className: "picture"
    , contentEditable: false
    , children:
        [ case shown of
            Found url -> R.img { src: url, alt: picture.caption, draggable: false }
            Busy -> R.div { className: "picture-wait", children: [ R.text words.picture.loading ] }
            Gone -> R.div { className: "picture-wait", children: [ R.text words.picture.missing ] }
        , R.input
            { className: "picture-caption"
            , type: "text"
            , value: picture.caption
            , placeholder: words.picture.caption
            , onChange: onEdit \edit -> onCaption edit.value
            }
        , R.button
            { type: "button"
            , className: "picture-drop"
            , title: words.picture.remove
            , onClick: handler_ onRemove
            , children: [ Icon.trash ]
            }
        ]
    }
