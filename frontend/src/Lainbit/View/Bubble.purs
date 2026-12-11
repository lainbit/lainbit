module Lainbit.View.Bubble (Props, mkBubble) where

import Prelude

import Data.Maybe (Maybe(..))
import Data.Nullable (toMaybe)
import Effect (Effect)
import Foreign.Object as Object
import Lainbit.Dom (Highlight, keepInView, watchSelection)
import Lainbit.Format (Marks, Result, Span)
import Lainbit.Format as Format
import Lainbit.View.Icon as Icon
import React.Basic (empty)
import React.Basic.DOM as R
import React.Basic.DOM.Events (preventDefault)
import React.Basic.Events (handler, handler_)
import React.Basic.Hooks (Component, component, useEffect, useLayoutEffect, useState', (/\))
import React.Basic.Hooks as React

type Props =
  { area :: String
  , text :: String
  , format :: (Span -> Result) -> Effect Unit
  , onMore :: Effect Unit
  }

mkBubble :: Component Props
mkBubble = component "Bubble" \{ area, text, format, onMore } -> React.do
  highlight /\ setHighlight <- useState' (Nothing :: Maybe Highlight)

  useEffect area (watchSelection area (setHighlight <<< toMaybe))

  useLayoutEffect highlight do
    keepInView "bubble"
    pure (pure unit)

  let
    view at =
      let
        marks = Format.marksAt { text, start: at.start, end: at.end }
      in
        R.div
          { id: "bubble"
          , className: if at.isBelow then "bubble is-below" else "bubble"
          , role: "toolbar"
          , style: R.css { left: at.x, top: at.y }
          , onMouseDown: handler preventDefault \_ -> pure unit
          , children:
              [ button (_.bold) marks Icon.bold "Negrito (Ctrl+B)" Format.bold
              , button (_.italic) marks Icon.italic "Itálico (Ctrl+I)" Format.italic
              , button (_.strike) marks Icon.strike "Riscado (Ctrl+Shift+S)" Format.strike
              , button (_.code) marks Icon.code "Código (Ctrl+E)" Format.code
              , button (_.formula) marks Icon.formula "Fórmula" Format.formula
              , button (const false) marks Icon.link "Ligar a uma página" Format.link
              , R.span { className: "toolbar-divider" }
              , R.button
                  { type: "button"
                  , className: if marks.blank then "named is-active" else "named"
                  , title: "Esconder este pedaço num cartão"
                  , onClick: handler_ (format Format.blank)
                  , children: [ Icon.blank, R.text "Lacuna" ]
                  }
              , R.button { type: "button", title: "Cor e tipo do bloco (Ctrl+/)", onClick: handler_ onMore, children: [ Icon.more ] }
              ]
          }

    button :: (Marks -> Boolean) -> Marks -> _ -> String -> (Span -> Result) -> _
    button isOn marks icon title style = R.button
      { type: "button"
      , className: if isOn marks then "is-active" else ""
      , title
      , _aria: Object.singleton "pressed" (if isOn marks then "true" else "false")
      , onClick: handler_ (format style)
      , children: [ icon ]
      }

  pure case highlight of
    Just at -> view at
    Nothing -> empty
