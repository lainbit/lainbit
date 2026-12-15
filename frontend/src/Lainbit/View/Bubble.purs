module Lainbit.View.Bubble (Props, mkBubble) where

import Prelude

import Data.Array as Array
import Data.Foldable (for_)
import Data.Maybe (Maybe(..), fromMaybe, isJust)
import Data.String (Pattern(..), contains, stripPrefix, trim)
import Effect (Effect)
import Foreign.Object as Object
import Lainbit.Dom (Highlight, fieldKeys, focusAt, keepInView, selectAt, watchSelection)
import Lainbit.Format as Format
import Lainbit.Rich (Mark(..), Range)
import Lainbit.Rich as Rich
import Lainbit.View.Icon as Icon
import React.Basic (JSX, empty)
import React.Basic.DOM as R
import React.Basic.DOM.Events (preventDefault, stopPropagation, targetValue)
import React.Basic.Events (handler, handler_)
import React.Basic.Hooks (Component, component, readRef, useEffect, useLayoutEffect, useRef, useState', writeRef, (/\))
import React.Basic.Hooks as React

type Props =
  { area :: String
  , source :: String
  , kind :: String
  , linkRequests :: Int
  , onMark :: Mark -> Effect Unit
  , onFormula :: Effect Unit
  , onPage :: Effect Unit
  , onLink :: Maybe String -> Range -> Effect Unit
  , onMore :: Effect Unit
  }

type Linking = { at :: Highlight, url :: String }

mkBubble :: Component Props
mkBubble = component "Bubble" \props -> React.do
  highlight /\ setHighlight <- useState' (Nothing :: Maybe Highlight)
  linking /\ setLinking <- useState' (Nothing :: Maybe Linking)
  handled <- useRef props.linkRequests

  let
    addressAt :: Highlight -> Maybe String
    addressAt at = Rich.linkIn props.source { start: at.start, end: at.end }

    startLinking :: Highlight -> Effect Unit
    startLinking at = setLinking (Just { at, url: fromMaybe "" (addressAt at) })

  useEffect props.area (watchSelection props.area setHighlight)

  useLayoutEffect { highlight, isLinking: isJust linking } do
    keepInView "bubble"
    pure (pure unit)

  useEffect { requests: props.linkRequests, isShown: isJust highlight } do
    seen <- readRef handled
    when (props.linkRequests > seen) do
      for_ highlight \at -> do
        writeRef handled props.linkRequests
        startLinking at
    pure (pure unit)

  useEffect (isJust linking) do
    when (isJust linking) (focusAt "bubble-link" 0)
    pure (pure unit)

  let
    frame :: Highlight -> Array JSX -> JSX
    frame at children = R.div
      { id: "bubble"
      , className: if at.isBelow then "bubble is-below" else "bubble"
      , role: "toolbar"
      , style: R.css { left: at.x, top: at.y }
      , onMouseDown: handler preventDefault \_ -> pure unit
      , children
      }

    buttons at = R.div
      { className: "bubble-buttons"
      , children:
          [ R.button
              { type: "button"
              , className: "named"
              , title: "Tipo e cor do bloco (Ctrl+/)"
              , onClick: handler_ props.onMore
              , children: [ R.text props.kind, Icon.chevron ]
              }
          , R.span { className: "toolbar-divider" }
          , mark Bold Icon.bold "Negrito (Ctrl+B)"
          , mark Italic Icon.italic "Itálico (Ctrl+I)"
          , mark Strike Icon.strike "Riscado (Ctrl+Shift+S)"
          , mark Highlight Icon.highlight "Marca-texto (Ctrl+Shift+H)"
          , mark Code Icon.code "Código (Ctrl+E)"
          , button (Format.isFormula { text: props.source, start: source.start, end: source.end }) Icon.formula "Fórmula" props.onFormula
          , R.span { className: "toolbar-divider" }
          , button (isJust (addressAt at)) Icon.link "Link (Ctrl+K)" (startLinking at)
          , button false Icon.page "Ligar a uma página" props.onPage
          , R.button
              { type: "button"
              , className: if Array.elem Blank marks then "named is-active" else "named"
              , title: "Esconder este pedaço num cartão"
              , onClick: handler_ (props.onMark Blank)
              , children: [ Icon.blank, R.text "Lacuna" ]
              }
          ]
      }
      where
      range = { start: at.start, end: at.end }
      marks = Rich.marksIn props.source range
      source = Rich.sourceRange props.source range
      mark style icon title = button (Array.elem style marks) icon title (props.onMark style)

    button :: Boolean -> JSX -> String -> Effect Unit -> JSX
    button isOn icon title effect = R.button
      { type: "button"
      , className: if isOn then "is-active" else ""
      , title
      , _aria: Object.singleton "pressed" (if isOn then "true" else "false")
      , onClick: handler_ effect
      , children: [ icon ]
      }

    linkForm :: Linking -> JSX
    linkForm { at, url } = R.div
      { className: "bubble-link"
      , children:
          [ Icon.link
          , R.input
              { id: "bubble-link"
              , type: "text"
              , value: url
              , placeholder: "Cole o endereço do link"
              , autoComplete: "off"
              , spellCheck: false
              , onMouseDown: handler stopPropagation \_ -> pure unit
              , onChange: handler targetValue \typed -> setLinking (Just { at, url: fromMaybe "" typed })
              , onBlur: handler_ (setLinking Nothing)
              , onKeyDown: fieldKeys { onEnter: save, onEscape: back }
              }
          , if known then button false Icon.trash "Tirar o link" (finish Nothing) else empty
          ]
      }
      where
      range = { start: at.start, end: at.end }
      known = isJust (addressAt at)
      finish address = do
        setLinking Nothing
        props.onLink address range
      back = do
        setLinking Nothing
        selectAt props.area at.start at.end
      save = if trim url == "" then finish Nothing else for_ (addressFrom url) (finish <<< Just)

  pure case linking, highlight of
    Just open, _ -> frame open.at [ linkForm open ]
    _, Just at -> frame at [ buttons at ]
    _, _ -> empty

addressFrom :: String -> Maybe String
addressFrom typed =
  if has " " || has ")" then Nothing
  else if startsWith "http://" || startsWith "https://" then Just url
  else if has "." && not (has ":") then Just ("https://" <> url)
  else Nothing
  where
  url = trim typed
  has piece = contains (Pattern piece) url
  startsWith lead = isJust (stripPrefix (Pattern lead) url)
