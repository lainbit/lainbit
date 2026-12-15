module Lainbit.View.Customize (Props, mkCustomize) where

import Prelude

import Data.Array as Array
import Data.Foldable (fold)
import Data.Maybe (Maybe(..), fromMaybe, isJust, maybe)
import Data.Tuple (Tuple(..))
import Effect (Effect)
import Foreign.Object as Object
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
  { settings :: Settings
  , change :: Settings -> Effect Unit
  , isOpen :: Boolean
  , opener :: String
  , close :: Effect Unit
  , copies :: Maybe JSX
  }

mkCustomize :: Component Props
mkCustomize = component "Customize" \{ settings, change, isOpen, opener, close, copies } -> React.do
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
      , children: [ tabIcon title, R.span_ [ R.text title ] ]
      }

    controls title = fragment (map (control settings choose) (Array.concatMap _.settings (Array.filter (\s -> s.title == title) sections)))

  pure $ R.div
    { id: drawerId
    , className: if isOpen then "customize is-open" else "customize"
    , role: "dialog"
    , tabIndex: -1
    , _aria: Object.fromHomogeneous { modal: "true", labelledby: titleId }
    , children:
        [ R.header
            { className: "customize-banner"
            , children:
                [ R.div
                    { className: "customize-heading"
                    , children:
                        [ R.h2 { id: titleId, children: [ R.text "Personalizar" ] }
                        , R.p_ [ R.text "Deixe o lainbit com a sua cara" ]
                        ]
                    }
                , R.img { className: "customize-bear", src: "art/bit.webp", alt: "", draggable: false }
                , R.button { type: "button", className: "customize-close", title: "Fechar (Esc)", onClick: handler_ close, children: [ Icon.close ] }
                ]
            }
        , R.div
            { className: "customize-tabs"
            , role: "tablist"
            , children: map tab (map _.title sections <> (if isJust copies then [ ownNotes ] else []))
            }
        , React.keyed shown $ R.div
            { className: "customize-body"
            , role: "tabpanel"
            , _aria: Object.singleton "label" shown
            , children:
                [ if shown == "Texto" || shown == "Página" then preview else empty
                , if shown == "Cores" then presetRow settings change else empty
                , controls shown
                , if shown == ownNotes then fold copies else empty
                , if shown == "Página" then ownStyle settings change else empty
                ]
            }
        , if Object.isEmpty settings || shown == ownNotes then empty
          else R.button { type: "button", className: "reset", onClick: handler_ (change Object.empty), children: [ Icon.undo, R.text "Voltar tudo ao padrão" ] }
        ]
    }

tabIcon :: String -> JSX
tabIcon = case _ of
  "Cores" -> Icon.paint
  "Texto" -> Icon.text
  "Página" -> Icon.page
  "Diário" -> Icon.day
  _ -> Icon.copy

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
    , children:
        [ R.span
            { className: "switch-text"
            , children: [ R.span_ [ R.text setting.label ], maybe empty (\text -> R.small_ [ R.text text ]) (hintOf setting.key) ]
            }
        , R.span { className: "switch-track", children: [] }
        ]
    }
  _ -> R.div
    { key: setting.key
    , className: "setting"
    , role: "group"
    , _aria: Object.singleton "label" setting.label
    , children:
        [ R.h3_ [ R.text setting.label ]
        , maybe empty (\text -> R.p { className: "setting-hint", children: [ R.text text ] }) (hintOf setting.key)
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
        Color -> if choice.value == current then [ Icon.check ] else []
        Theme -> [ miniature choice.value, R.text choice.label ]
        Font -> [ R.span { className: "letters", _data: Object.singleton "titles" choice.value, children: [ R.strong_ [ R.text "Aa" ] ] }, R.text choice.label ]
        _ -> [ R.text choice.label ]
    }

hintOf :: String -> Maybe String
hintOf = case _ of
  "theme" -> Just "O fundo e as cores de tudo."
  "accent" -> Just "A cor dos botões, destaques e do dia de hoje."
  "body" -> Just "Lexend foi feita para facilitar a leitura."
  "size" -> Just "Letra maior cansa menos a vista em sessões longas."
  "spacing" -> Just "Mais espaço deixa um texto denso mais leve de ler."
  "width" -> Just "Linhas mais curtas ajudam a não se perder no texto."
  "guides" -> Just "Liga os itens de uma lista aos itens de dentro."
  "dock" -> Just "Barra de formatação fixa embaixo, também no computador."
  "focus" -> Just "O app mostra só o que você estuda. Dá para trocar na barra lateral."
  "start" -> Just "A primeira tela quando você abre o lainbit."
  "week" -> Just "Os últimos 7 dias no topo do Diário."
  "today" -> Just "O próximo assunto para estudar."
  "streak" -> Just "Quantos dias seguidos você estudou."
  "art" -> Just "O ursinho da capa."
  _ -> Nothing

type Preset = { name :: String, hint :: String, values :: Array (Tuple String String) }

presets :: Array Preset
presets =
  [ { name: "Leitura fácil", hint: "Lexend, letra grande, mais espaço", values: [ Tuple "titles" "lexend", Tuple "body" "lexend", Tuple "size" "grande", Tuple "spacing" "solto" ] }
  , { name: "Foco total", hint: "Página estreita, sem distrações", values: [ Tuple "width" "estreita", Tuple "week" "nao", Tuple "today" "nao", Tuple "streak" "nao", Tuple "art" "nao" ] }
  , { name: "Madrugada", hint: "Fundo preto, cansa menos no escuro", values: [ Tuple "theme" "preto", Tuple "accent" "azul" ] }
  , { name: "Papel", hint: "Claro e quentinho, como caderno", values: [ Tuple "theme" "papel", Tuple "titles" "nunito", Tuple "body" "figtree" ] }
  ]

presetRow :: Settings -> (Settings -> Effect Unit) -> JSX
presetRow settings change = R.div
  { className: "presets"
  , children:
      [ R.h3_ [ R.text "Modos prontos" ]
      , R.div
          { className: "preset-list"
          , children: map preset presets
          }
      ]
  }
  where
  isOn p = Array.all (\(Tuple key chosen) -> Object.lookup key settings == Just chosen) p.values
  preset p = R.button
    { key: p.name
    , type: "button"
    , className: if isOn p then "preset is-active" else "preset"
    , _aria: Object.singleton "pressed" (if isOn p then "true" else "false")
    , onClick: handler_ (change (if isOn p then Array.foldr (\(Tuple key _) -> Object.delete key) settings p.values else Array.foldr (\(Tuple key chosen) -> Object.insert key chosen) settings p.values))
    , children: [ R.strong_ [ R.text p.name ], R.small_ [ R.text p.hint ] ]
    }

preview :: JSX
preview = R.div
  { className: "customize-preview"
  , _aria: Object.singleton "hidden" "true"
  , children:
      [ R.strong { className: "preview-title", children: [ R.text "Leis de Mendel" ] }
      , R.p_ [ R.text "Cada característica vem de ", R.mark_ [ R.text "dois fatores" ], R.text ", um do pai e outro da mãe." ]
      , R.ul_ [ R.li_ [ R.text "F1: 100% Aa" ], R.li_ [ R.text "F2: 3 dominantes para 1 recessivo" ] ]
      , R.span { className: "preview-card", children: [ Icon.card, R.text "Cartão · hoje" ] }
      ]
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
