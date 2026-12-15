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
import Lainbit.Words.Settings (words)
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
  shown /\ setShown <- useState' "colors"

  useEffectOnce (Drawer.pullDown drawerId close)
  useEffect isOpen (if isOpen then Drawer.hold drawerId opener close else pure (pure unit))

  let
    choose setting chosen = change (Object.insert setting.key chosen settings)

    tab { id, title } = R.button
      { key: id
      , type: "button"
      , role: "tab"
      , _aria: Object.singleton "selected" (if id == shown then "true" else "false")
      , className: if id == shown then "is-active" else ""
      , onClick: handler_ (setShown id)
      , children: [ tabIcon id, R.span_ [ R.text title ] ]
      }

    tabs = map (\s -> { id: s.id, title: s.title }) sections <> (if isJust copies then [ { id: ownNotes, title: words.ownNotes } ] else [])

    shownTitle = maybe "" _.title (Array.find (\t -> t.id == shown) tabs)

    controls id = fragment (map (control settings choose) (Array.concatMap _.settings (Array.filter (\s -> s.id == id) sections)))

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
                        [ R.h2 { id: titleId, children: [ R.text words.customize ] }
                        , R.p_ [ R.text words.tagline ]
                        ]
                    }
                , R.img { className: "customize-bear", src: "art/bit.webp", alt: "", draggable: false }
                , R.button { type: "button", className: "customize-close", title: words.close, onClick: handler_ close, children: [ Icon.close ] }
                ]
            }
        , R.div
            { className: "customize-tabs"
            , role: "tablist"
            , children: map tab tabs
            }
        , React.keyed shown $ R.div
            { className: "customize-body"
            , role: "tabpanel"
            , _aria: Object.singleton "label" shownTitle
            , children:
                [ if shown == "text" || shown == "page" then preview else empty
                , if shown == "colors" then presetRow settings change else empty
                , controls shown
                , if shown == ownNotes then fold copies else empty
                , if shown == "page" then ownStyle settings change else empty
                ]
            }
        , if Object.isEmpty settings || shown == ownNotes then empty
          else R.button { type: "button", className: "reset", onClick: handler_ (change Object.empty), children: [ Icon.undo, R.text words.reset ] }
        ]
    }

tabIcon :: String -> JSX
tabIcon = case _ of
  "colors" -> Icon.paint
  "text" -> Icon.text
  "page" -> Icon.page
  "journal" -> Icon.day
  _ -> Icon.copy

drawerId :: String
drawerId = "customize"

titleId :: String
titleId = "customize-title"

ownNotes :: String
ownNotes = "notes"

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
    , _data: Object.singleton "key" setting.key
    , children:
        [ R.h3_ [ R.text setting.label ]
        , maybe empty (\text -> R.p { className: "setting-hint", children: [ R.text text ] }) (hintOf setting.key)
        , R.div
            { className: case setting.preview of
                Theme -> "themes"
                Color -> "swatches"
                Font -> "fonts"
                Speech -> "tongues"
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
        Speech -> [ tongue choice.value, R.text choice.label ]
        _ -> [ R.text choice.label ]
    }

hintOf :: String -> Maybe String
hintOf = case _ of
  "theme" -> Just words.hints.theme
  "accent" -> Just words.hints.accent
  "language" -> Just words.hints.language
  "body" -> Just words.hints.body
  "size" -> Just words.hints.size
  "spacing" -> Just words.hints.spacing
  "width" -> Just words.hints.width
  "guides" -> Just words.hints.guides
  "dock" -> Just words.hints.dock
  "focus" -> Just words.hints.focus
  "start" -> Just words.hints.start
  "week" -> Just words.hints.week
  "today" -> Just words.hints.today
  "streak" -> Just words.hints.streak
  "art" -> Just words.hints.art
  _ -> Nothing

type Preset = { name :: String, hint :: String, values :: Array (Tuple String String) }

presets :: Array Preset
presets =
  [ { name: words.presets.easyReading.name, hint: words.presets.easyReading.hint, values: [ Tuple "titles" "lexend", Tuple "body" "lexend", Tuple "size" "grande", Tuple "spacing" "solto" ] }
  , { name: words.presets.fullFocus.name, hint: words.presets.fullFocus.hint, values: [ Tuple "width" "estreita", Tuple "week" "nao", Tuple "today" "nao", Tuple "streak" "nao", Tuple "art" "nao" ] }
  , { name: words.presets.lateNight.name, hint: words.presets.lateNight.hint, values: [ Tuple "theme" "preto", Tuple "accent" "azul" ] }
  , { name: words.presets.paper.name, hint: words.presets.paper.hint, values: [ Tuple "theme" "papel", Tuple "titles" "nunito", Tuple "body" "figtree" ] }
  ]

presetRow :: Settings -> (Settings -> Effect Unit) -> JSX
presetRow settings change = R.div
  { className: "presets"
  , children:
      [ R.h3_ [ R.text words.presetsTitle ]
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
      [ R.strong { className: "preview-title", children: [ R.text words.preview.title ] }
      , R.p_ [ R.text words.preview.before, R.mark_ [ R.text words.preview.marked ], R.text words.preview.after ]
      , R.ul_ [ R.li_ [ R.text words.preview.first ], R.li_ [ R.text words.preview.second ] ]
      , R.span { className: "preview-card", children: [ Icon.card, R.text words.preview.card ] }
      ]
  }

tongue :: String -> JSX
tongue code = R.span
  { className: "tongue"
  , lang: code
  , children:
      [ R.span { className: "tongue-bubble", children: [ R.text (greeting code) ] }
      , R.img { className: "tongue-bear", src: "art/bit.webp", alt: "", draggable: false }
      ]
  }
  where
  greeting = case _ of
    "pt" -> "Olá!"
    _ -> "Hi!"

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
      [ R.summary_ [ R.text words.ownStyle, Icon.chevron ]
      , R.textarea
          { className: "custom-css"
          , title: words.ownStyle
          , spellCheck: false
          , rows: 6
          , placeholder: ".banner { border-radius: 0; }"
          , value: fromMaybe "" (Object.lookup "css" settings)
          , onChange: onEdit \edit -> change (Object.insert "css" edit.value settings)
          }
      ]
  }
