module Lainbit.View.Customize (Props, mkCustomize) where

import Prelude

import Data.Array as Array
import Data.Maybe (fromMaybe)
import Effect (Effect)
import Foreign.Object as Object
import Lainbit.Device as Device
import Lainbit.Dom (onEdit)
import Lainbit.Look (toneOf)
import Lainbit.Settings (Choice, Preview(..), Setting, Settings, sections, value)
import Lainbit.View.Drawer as Drawer
import Lainbit.View.Icon as Icon
import React.Basic (JSX, empty, fragment)
import React.Basic.DOM as R
import React.Basic.Events (handler_)
import React.Basic.Hooks (Component, component, useEffect, useEffectOnce, useState', (/\))
import React.Basic.Hooks as React

type Props =
  { onError :: String -> Effect Unit
  , settings :: Settings
  , change :: Settings -> Effect Unit
  , isOpen :: Boolean
  , opener :: String
  , close :: Effect Unit
  }

mkCustomize :: Component Props
mkCustomize = component "Customize" \{ onError, settings, change, isOpen, opener, close } -> React.do
  shown /\ setShown <- useState' "Cores"

  useEffectOnce (Drawer.pullDown drawerId close)
  useEffect isOpen (if isOpen then Drawer.hold drawerId opener close else pure (pure unit))

  let
    choose setting chosen = change (Object.insert setting.key chosen settings)

    tab title = R.button
      { key: title
      , type: "button"
      , role: "tab"
      , _aria: Object.singleton "selected" (if title == shown then "true" else "false")
      , className: if title == shown then "is-active" else ""
      , onClick: handler_ (setShown title)
      , children: [ R.text title ]
      }

    controls title = fragment (map (control settings choose) (Array.concatMap _.settings (Array.filter (\s -> s.title == title) sections)))

  pure $ R.div
    { id: drawerId
    , className: if isOpen then "customize is-open" else "customize"
    , role: "dialog"
    , tabIndex: -1
    , _aria: Object.fromHomogeneous { modal: "true", labelledby: titleId }
    , children:
        [ R.header_
            [ R.h2 { id: titleId, children: [ R.text "Personalizar" ] }
            , R.button { type: "button", title: "Fechar (Esc)", onClick: handler_ close, children: [ Icon.close ] }
            ]
        , R.div
            { className: "customize-tabs"
            , role: "tablist"
            , children: map tab (map _.title sections <> (if Device.active then [ ownNotes ] else []))
            }
        , React.keyed shown $ R.div
            { className: "customize-body"
            , role: "tabpanel"
            , _aria: Object.singleton "label" shown
            , children:
                [ controls shown
                , if shown == ownNotes then copies onError else empty
                , if shown == "Página" then ownStyle settings change else empty
                ]
            }
        , if Object.isEmpty settings || shown == ownNotes then empty
          else R.button { type: "button", className: "reset", onClick: handler_ (change Object.empty), children: [ Icon.undo, R.text "Voltar tudo ao padrão" ] }
        ]
    }

drawerId :: String
drawerId = "customize"

titleId :: String
titleId = "customize-title"

ownNotes :: String
ownNotes = "Notas"

control :: Settings -> (Setting -> String -> Effect Unit) -> Setting -> JSX
control settings choose setting = case setting.preview of
  Switch -> R.button
    { key: setting.key
    , type: "button"
    , role: "switch"
    , _aria: Object.singleton "checked" (if isOn then "true" else "false")
    , className: if isOn then "switch is-on" else "switch"
    , onClick: handler_ (choose setting (if isOn then "nao" else "sim"))
    , children: [ R.text setting.label, R.span { className: "switch-track", children: [] } ]
    }
  _ -> R.div
    { key: setting.key
    , className: "setting"
    , role: "group"
    , _aria: Object.singleton "label" setting.label
    , children:
        [ R.h3_ [ R.text setting.label ]
        , R.div
            { className: case setting.preview of
                Theme -> "themes"
                Color -> "swatches"
                Font -> "fonts"
                _ -> "segmented"
            , children: map option setting.choices
            }
        ]
    }
  where
  current = value settings setting
  isOn = current == "sim"

  option :: Choice -> JSX
  option choice = R.button
    { key: choice.value
    , type: "button"
    , title: choice.label
    , _aria: Object.singleton "pressed" (if choice.value == current then "true" else "false")
    , className: (if setting.preview == Color then "swatch " <> toneOf choice.value else "") <> (if choice.value == current then " is-active" else "")
    , onClick: handler_ (choose setting choice.value)
    , children: case setting.preview of
        Color -> []
        Theme -> [ miniature choice.value, R.text choice.label ]
        Font -> [ R.span { className: "letters", _data: Object.singleton "titles" choice.value, children: [ R.strong_ [ R.text "Aa" ] ] }, R.text choice.label ]
        _ -> [ R.text choice.label ]
    }

miniature :: String -> JSX
miniature theme = R.span
  { className: "miniature"
  , _data: Object.singleton "theme" theme
  , children:
      [ R.span { className: "miniature-cover", children: [] }
      , R.span { className: "miniature-title", children: [] }
      , R.span { className: "miniature-line", children: [] }
      , R.span { className: "miniature-button", children: [] }
      ]
  }

ownStyle :: Settings -> (Settings -> Effect Unit) -> JSX
ownStyle settings change = R.details
  { className: "own-style"
  , children:
      [ R.summary_ [ R.text "CSS próprio", Icon.chevron ]
      , R.textarea
          { className: "custom-css"
          , title: "CSS próprio"
          , spellCheck: false
          , rows: 6
          , placeholder: ".banner { border-radius: 0; }"
          , value: fromMaybe "" (Object.lookup "css" settings)
          , onChange: onEdit \edit -> change (Object.insert "css" edit.value settings)
          }
      ]
  }

copies :: (String -> Effect Unit) -> JSX
copies onError = R.div
  { className: "own-notes"
  , children:
      [ R.p_ [ R.text "Suas notas ficam só neste navegador, sem conta. Limpar os dados dele ou trocar de aparelho apaga tudo daqui, então baixe uma cópia de vez em quando." ]
      , R.button { type: "button", className: "primary", onClick: handler_ Device.download, children: [ R.text "Baixar cópia" ] }
      , R.button { type: "button", onClick: handler_ (Device.restore onError), children: [ R.text "Trazer de uma cópia" ] }
      ]
  }
