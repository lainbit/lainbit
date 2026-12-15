module Lainbit.View.BlockMenu (mkBlockMenu) where

import Prelude

import Data.Array as Array
import Data.Maybe (Maybe(..), fromMaybe, maybe)
import Effect (Effect)
import Lainbit.Dom (menuKeys, nudgeIntoView, onMouseOver, reveal)
import Lainbit.Format (Kind(..), isSameKind, label)
import Lainbit.Look as Look
import Lainbit.Search (finds)
import Lainbit.View.Icon as Icon
import Lainbit.Words.Editor (words)
import React.Basic (JSX, empty)
import React.Basic.DOM as R
import React.Basic.DOM.Events (stopPropagation, targetValue)
import React.Basic.Events (handler, handler_)
import React.Basic.Hooks (Component, component, useEffect, useLayoutEffect, useState', (/\))
import React.Basic.Hooks as React

type Props =
  { kind :: Maybe Kind
  , color :: Maybe String
  , size :: { words :: Int, letters :: Int }
  , onKind :: Kind -> Effect Unit
  , onColor :: Maybe String -> Effect Unit
  , onUp :: Effect Unit
  , onDown :: Effect Unit
  , onDuplicate :: Effect Unit
  , onRemove :: Effect Unit
  , onClose :: Effect Unit
  }

data Panel = Kinds | Paints

derive instance Eq Panel

data Act = Open Panel | Run (Effect Unit)

type Entry =
  { icon :: JSX
  , name :: String
  , words :: String
  , keys :: String
  , group :: String
  , isOn :: Boolean
  , act :: Act
  }

mkBlockMenu :: Component Props
mkBlockMenu = component "BlockMenu" \props -> React.do
  query /\ setQuery <- useState' ""
  panel /\ setPanel <- useState' Nothing
  rootAt /\ setRootAt <- useState' 0
  panelAt /\ setPanelAt <- useState' 0

  useLayoutEffect panel do
    nudgeIntoView "block-submenu"
    pure (pure unit)

  useEffect { rootAt, panelAt, panel } do
    reveal "chosen-action"
    pure (pure unit)

  let
    isSearching = query /= ""
    kinds = maybe [] (kindEntries props.onKind) props.kind
    paints = paintEntries props.onColor props.color
    actions = actionEntries props
    roots = (if Array.null kinds then [] else [ door Kinds ]) <> [ door Paints ] <> actions
    found = Array.filter (\entry -> finds query (entry.name <> " " <> entry.words)) (kinds <> actions <> paints)
    main = if isSearching then found else roots

    entriesOf = case _ of
      Kinds -> kinds
      Paints -> paints

    open next = do
      setPanel (Just next)
      setPanelAt 0

    perform entry = case entry.act of
      Open next -> open next
      Run effect -> effect

    onKey key = case panel, key of
      _, "Escape" -> Just props.onClose
      Just shown, "ArrowDown" -> Just (setPanelAt (step 1 panelAt (entriesOf shown)))
      Just shown, "ArrowUp" -> Just (setPanelAt (step (-1) panelAt (entriesOf shown)))
      Just shown, "Enter" -> perform <$> Array.index (entriesOf shown) panelAt
      Just _, "ArrowLeft" -> Just (setPanel Nothing)
      Nothing, "ArrowDown" -> Just (setRootAt (step 1 rootAt main))
      Nothing, "ArrowUp" -> Just (setRootAt (step (-1) rootAt main))
      Nothing, "Enter" -> perform <$> Array.index main rootAt
      Nothing, "ArrowRight" -> Array.index main rootAt >>= \entry -> case entry.act of
        Open next -> Just (open next)
        Run _ -> Nothing
      _, _ -> Nothing

    search typed = do
      setQuery typed
      setPanel Nothing
      setRootAt 0

    hover index entry = do
      setRootAt index
      case entry.act of
        Open next | panel /= Just next -> open next
        Open _ -> pure unit
        Run _ -> setPanel Nothing

    rootRow index entry = entryRow
      { isActive: index == rootAt, isCurrent: index == rootAt && panel == Nothing }
      { onHover: hover index entry, onPick: setRootAt index *> perform entry }
      entry

    panelRow index entry = entryRow
      { isActive: index == panelAt, isCurrent: index == panelAt }
      { onHover: setPanelAt index, onPick: perform entry }
      entry

    submenu shown = R.div
      { id: "block-submenu"
      , className: "submenu"
      , role: "menu"
      , children:
          [ R.button
              { type: "button"
              , className: "action submenu-back"
              , onClick: handler_ (setPanel Nothing)
              , children: [ Icon.chevron, R.text (nameOf shown) ]
              }
          ] <> grouped panelRow (entriesOf shown)
      }

  pure $ R.div
    { className: "popover-layer"
    , onClick: handler stopPropagation \_ -> pure unit
    , onKeyDown: menuKeys onKey
    , children:
        [ R.div { className: "scrim", onMouseDown: handler_ props.onClose }
        , R.div
            { id: "block-menu"
            , className: if panel == Nothing then "block-menu" else "block-menu has-submenu"
            , role: "menu"
            , tabIndex: -1
            , children:
                [ R.div
                    { className: "block-menu-main"
                    , children:
                        [ R.input
                            { id: "block-search"
                            , type: "text"
                            , value: query
                            , placeholder: words.menu.search
                            , autoComplete: "off"
                            , spellCheck: false
                            , onChange: handler targetValue \typed -> search (fromMaybe "" typed)
                            }
                        , if isSearching then empty
                          else R.div { className: "menu-group", children: [ R.text (maybe words.menu.block label props.kind) ] }
                        ]
                          <> (if isSearching then grouped rootRow main else Array.mapWithIndex rootRow main)
                          <> [ if Array.null main then nothingFound else footer props.size ]
                    }
                , maybe empty submenu panel
                ]
            }
        ]
    }

step :: forall a. Int -> Int -> Array a -> Int
step by from entries = (from + by) `mod` max 1 (Array.length entries)

door :: Panel -> Entry
door panel =
  { icon: if panel == Kinds then Icon.swap else Icon.paint
  , name: nameOf panel
  , words: ""
  , keys: ""
  , group: ""
  , isOn: false
  , act: Open panel
  }

nameOf :: Panel -> String
nameOf = case _ of
  Kinds -> words.menu.turnInto
  Paints -> words.menu.color

kindEntries :: (Kind -> Effect Unit) -> Kind -> Array Entry
kindEntries choose current =
  [ kind Text Icon.text "normal paragrafo text paragraph plain"
  , kind Title Icon.title "titulo 1 h1 title heading"
  , kind Subtitle Icon.subtitle "titulo 2 h2 subtitle heading"
  , kind Heading Icon.heading "titulo 3 h3 topic heading"
  , kind Bullet Icon.list "marcadores pontos bullet list dots"
  , kind (Number "1. ") Icon.numbers "lista numeros numbered list numbers"
  , kind Task Icon.task "lista checkbox fazer task todo to-do"
  , kind Toggle Icon.triangle "lista alternante esconder toggle list hide collapse"
  , kind Quote Icon.quote "frase quote"
  , kind Callout Icon.callout "dica aviso caixa callout tip note box"
  ]
  where
  kind value icon aliases =
    { icon
    , name: label value
    , words: aliases
    , keys: ""
    , group: ""
    , isOn: isSameKind current value
    , act: Run (choose value)
    }

paintEntries :: (Maybe String -> Effect Unit) -> Maybe String -> Array Entry
paintEntries choose current =
  [ paint words.menu.textColor words.menu.defaultText "" "paint-mark" Nothing ]
    <> map inked Look.colors
    <> map filled Look.colors
  where
  inked { name, tone } = paint words.menu.textColor (words.menu.inked (words.colorName name)) (aliasesOf name) ("paint-mark " <> tone) (Just (Look.inked name))
  filled { name, tone } = paint words.menu.backgroundColor (words.menu.filled (words.colorName name)) (aliasesOf name) ("paint-mark is-filled " <> tone) (Just name)

  aliasesOf name = name <> " " <> englishOf name

  englishOf name = case name of
    "azul" -> "blue"
    "amarelo" -> "yellow"
    "roxo" -> "purple"
    "verde" -> "green"
    "laranja" -> "orange"
    "rosa" -> "pink"
    "lima" -> "lime"
    "areia" -> "sand"
    _ -> ""

  paint group name aliases className value =
    { icon: R.span { className, children: [ R.text "A" ] }
    , name
    , words: "cor pintar texto fundo color paint text background " <> aliases
    , keys: ""
    , group
    , isOn: value == current
    , act: Run (choose value)
    }

actionEntries :: Props -> Array Entry
actionEntries props =
  [ action Icon.copy words.menu.duplicate "duplicar copiar repetir duplicate copy repeat" "Ctrl+D" props.onDuplicate
  , action Icon.up words.menu.moveUp "mover para cima subir move up" "Alt+↑" props.onUp
  , action Icon.down words.menu.moveDown "mover para baixo descer move down" "Alt+↓" props.onDown
  , action Icon.trash words.menu.remove "excluir apagar deletar remover delete remove erase" "Del" props.onRemove
  ]
  where
  action icon name aliases keys effect =
    { icon, name, words: aliases, keys, group: "", isOn: false, act: Run effect }

grouped :: (Int -> Entry -> JSX) -> Array Entry -> Array JSX
grouped draw entries = Array.concat (Array.mapWithIndex withHeading entries)
  where
  withHeading index entry = heading index entry <> [ draw index entry ]

  heading index entry
    | entry.group == "" || before index == Just entry.group = []
    | otherwise = [ R.div { key: entry.group, className: "menu-group", children: [ R.text entry.group ] } ]

  before index = _.group <$> Array.index entries (index - 1)

entryRow
  :: { isActive :: Boolean, isCurrent :: Boolean }
  -> { onHover :: Effect Unit, onPick :: Effect Unit }
  -> Entry
  -> JSX
entryRow { isActive, isCurrent } { onHover, onPick } entry = R.button
  { key: entry.name
  , id: if isCurrent then "chosen-action" else ""
  , type: "button"
  , role: "menuitem"
  , className: if isActive then "action is-active" else "action"
  , onMouseMove: onMouseOver onHover
  , onClick: handler_ onPick
  , children: [ entry.icon, R.span { className: "menu-label", children: [ R.text entry.name ] }, ending ]
  }
  where
  ending = case entry.act of
    Open _ -> Icon.chevron
    Run _
      | entry.isOn -> Icon.check
      | otherwise -> R.span { className: "keys", children: [ R.text entry.keys ] }

nothingFound :: JSX
nothingFound = R.p { className: "muted", children: [ R.text words.menu.nothingFound ] }

footer :: { words :: Int, letters :: Int } -> JSX
footer size = R.p
  { className: "block-size"
  , children: [ R.text (words.menu.size size.words size.letters) ]
  }
