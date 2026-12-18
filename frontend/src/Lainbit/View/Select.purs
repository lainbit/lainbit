module Lainbit.View.Select
  ( Align(..)
  , Option
  , Props
  , select
  ) where

import Prelude

import Control.Alt ((<|>))
import Data.Array as Array
import Data.Array.NonEmpty as NonEmpty
import Data.Foldable (for_)
import Data.Maybe (Maybe(..), fromMaybe, isJust, isNothing, maybe)
import Data.Nullable (Nullable, null)
import Data.String (Pattern(..), Replacement(..), contains, length, replaceAll, split, stripPrefix, trim)
import Data.String.CodeUnits as CodeUnits
import Effect (Effect)
import Effect.Unsafe (unsafePerformEffect)
import Foreign.Object as Object
import Lainbit.Dom.Event (Press, handling, hasMoved, isComposing, pressOf, prevent, stop, stopInReact, stopping, target)
import Lainbit.Search (fold)
import Lainbit.View.Icon as Icon
import Lainbit.Words.Editor (words)
import Lainbit.View.Select.Panel (focusTrigger, present, showActive)
import Lainbit.View.Select.Typing (pendingText, remember)
import React.Basic (JSX, empty)
import React.Basic.DOM as R
import React.Basic.DOM.Events (targetValue)
import React.Basic.Events (EventHandler, handler, handler_)
import React.Basic.Hooks (Component, component, readRefMaybe, useId, useLayoutEffect, useRef, useState, (/\))
import React.Basic.Hooks as React
import Web.DOM (Node)
import Web.HTML.HTMLInputElement as Input

data Align = Start | End

derive instance Eq Align

type Option = { value :: String, label :: String, hint :: String }

type Props =
  { id :: String
  , label :: String
  , className :: String
  , align :: Align
  , value :: String
  , options :: Array Option
  , onChange :: String -> Effect Unit
  }

onKeys :: (Press -> Maybe (Effect Unit)) -> EventHandler
onKeys decide = handling \event -> do
  composing <- isComposing event
  unless composing do
    press <- pressOf event
    case decide press of
      Nothing -> stopInReact event
      Just effect -> do
        stop event
        when (press.key /= "Tab") (prevent event)
        effect

onPoint :: Effect Unit -> EventHandler
onPoint effect = handling \event -> do
  moved <- hasMoved event
  when moved effect

keepFocus :: EventHandler
keepFocus = handling \event -> do
  pressed <- target event
  when (isNothing (pressed >>= Input.fromElement)) (prevent event)

select :: Props -> JSX
select = unsafePerformEffect mkSelect

mkSelect :: Component Props
mkSelect = component "Select" \props -> React.do
  root <- useRef (null :: Nullable Node)
  unique <- useId
  state /\ setState <- useState { isOpen: false, wasOpened: false, active: 0, query: "" }

  let
    count = Array.length props.options
    isSearchable = count > manyOptions
    current = fromMaybe 0 (Array.findIndex (\option -> option.value == props.value) props.options)
    isTyping = state.query /= ""
    shown = matching state.query props.options

    listId = unique <> "list"
    optionId index = unique <> show index
    activeId = if Array.null shown then "" else optionId state.active

    withRoot effect = readRefMaybe root >>= \node -> for_ node effect

    open active = setState _ { isOpen = true, wasOpened = true, active = active, query = "" }

    close = setState _ { isOpen = false }

    dismiss = do
      withRoot focusTrigger
      close

    pick option = do
      dismiss
      when (option.value /= props.value) (props.onChange option.value)

    pickActive = for_ (Array.index shown state.active) pick

    move index = setState _ { active = clamp 0 (Array.length shown - 1) index }

    search query = setState _ { query = query, active = if query == "" then current else 0 }

    jump letter = do
      { text, advances } <- remember letter
      for_ (startingWith text (if advances then state.active + 1 else state.active) props.options) move

    spaced = do
      text <- pendingText
      if text == "" then pickActive else jump " "

    whenClosed press
      | press.command = Nothing
      | Array.elem press.key [ "ArrowDown", "ArrowUp" ] = Just (open current)
      | press.alt = Nothing
      | Array.elem press.key [ "Enter", " " ] = Just (open current)
      | length press.key == 1 = startingWith (fold press.key) (current + 1) props.options <#> \index -> do
          void (remember press.key)
          open index
      | otherwise = Nothing

    whenOpen press
      | press.command = Nothing
      | otherwise = case press.key of
          "ArrowDown" -> Just (move (state.active + 1))
          "ArrowUp" -> Just (move (state.active - 1))
          "PageDown" -> Just (move (state.active + 8))
          "PageUp" -> Just (move (state.active - 8))
          "Home" | not isTyping -> Just (move 0)
          "End" | not isTyping -> Just (move (Array.length shown - 1))
          "Enter" -> Just pickActive
          "Escape" | isTyping -> Just (search "")
          "Escape" -> Just dismiss
          "Tab" -> Just dismiss
          " " | not isSearchable -> Just spaced
          key | not isSearchable && length key == 1 -> Just (jump key)
          _ -> Nothing

    optionView index option = R.li
      { key: option.value
      , id: optionId index
      , className: "select-option"
          <> (if index == state.active then " is-active" else "")
          <> (if option.value == props.value then " is-chosen" else "")
      , role: "option"
      , title: option.label
      , _aria: Object.singleton "selected" (if option.value == props.value then "true" else "false")
      , onMouseMove: onPoint (when (index /= state.active) (move index))
      , onClick: handler_ (pick option)
      , children:
          [ R.span { className: "select-label", children: emphasized state.query option.label }
          , hintView option
          , if option.value == props.value then Icon.check else empty
          ]
      }

    hintView option = if option.hint == "" then empty else R.span { className: "select-hint", children: [ R.text option.hint ] }

    searchView = R.label
      { className: "select-search"
      , children:
          [ Icon.search
          , R.input
              { type: "text"
              , role: "combobox"
              , value: state.query
              , placeholder: words.select.search
              , autoComplete: "off"
              , spellCheck: false
              , onChange: handler targetValue (maybe (pure unit) search)
              , _aria: Object.fromHomogeneous
                  { label: words.select.searchIn props.label
                  , expanded: "true"
                  , autocomplete: "list"
                  , controls: listId
                  , activedescendant: activeId
                  }
              }
          , if isTyping then R.button
              { className: "select-clear"
              , type: "button"
              , tabIndex: -1
              , title: words.select.clear
              , onClick: handler_ (search "")
              , _aria: Object.singleton "label" words.select.clear
              , children: [ Icon.close ]
              }
            else empty
          ]
      }

  useLayoutEffect state.isOpen do
    node <- readRefMaybe root
    case node of
      Just parent | state.isOpen -> present { atEnd: props.align == End, close } parent
      _ -> pure (pure unit)

  useLayoutEffect { active: state.active, query: state.query, isOpen: state.isOpen } do
    when state.isOpen (withRoot showActive)
    pure (pure unit)

  pure $ R.div
    { className: "select " <> props.className <> (if state.isOpen then " is-open" else "")
    , ref: root
    , onMouseDown: stopping (pure unit)
    , onClick: stopping (pure unit)
    , onFocus: stopping (pure unit)
    , onBlur: stopping (pure unit)
    , onKeyDown: onKeys (if state.isOpen then whenOpen else whenClosed)
    , children:
        [ R.button
            { id: if props.id == "" then unique <> "trigger" else props.id
            , className: "select-trigger"
            , type: "button"
            , title: props.label
            , onClick: handler_ (if state.isOpen then dismiss else open current)
            , _aria: Object.fromHomogeneous
                { haspopup: "listbox"
                , expanded: if state.isOpen then "true" else "false"
                , controls: listId
                , label: props.label <> ": " <> maybe props.value _.label (Array.index props.options current)
                }
            , children: case Array.index props.options current of
                Nothing -> [ Icon.chevron ]
                Just option ->
                  [ R.span { className: "select-label", children: [ R.text option.label ] }
                  , hintView option
                  , Icon.chevron
                  ]
            }
        , R.div
            { className: "select-panel"
            , onMouseDown: keepFocus
            , children:
                if not state.wasOpened then []
                else
                  [ if isSearchable then searchView else empty
                  , R.ul
                      { id: listId
                      , className: "select-options"
                      , role: "listbox"
                      , tabIndex: -1
                      , _aria: Object.fromHomogeneous { label: props.label, activedescendant: activeId }
                      , children: Array.mapWithIndex optionView shown
                      }
                  , if Array.null shown then R.p { className: "select-nothing", role: "status", children: [ R.text (words.select.nothingFound (trim state.query)) ] } else empty
                  ]
            }
        ]
    }

manyOptions :: Int
manyOptions = 12

matching :: String -> Array Option -> Array Option
matching query options =
  if Array.null asked then options
  else if Array.null containing then Array.filter (contains (Pattern (tight query)) <<< tight <<< _.label) options
  else found.yes <> found.no
  where
  asked = askedWords query
  containing = Array.filter (hasAll <<< fold <<< _.label) options
  found = Array.partition (isAtWordStart <<< fold <<< _.label) containing
  hasAll label = Array.all (\word -> contains (Pattern word) label) asked
  isAtWordStart label = Array.all (\word -> contains (Pattern (" " <> word)) (" " <> label)) asked
  tight = replaceAll (Pattern " ") (Replacement "") <<< fold

askedWords :: String -> Array String
askedWords = Array.filter (_ /= "") <<< split (Pattern " ") <<< fold

emphasized :: String -> String -> Array JSX
emphasized query label =
  if Array.null ranges || CodeUnits.length folded /= CodeUnits.length label then [ R.text label ]
  else map piece (Array.groupBy (\one other -> one.isFound == other.isFound) letters)
  where
  folded = fold label
  ranges = Array.mapMaybe rangeOf (askedWords query)
  rangeOf word = (CodeUnits.indexOf (Pattern (" " <> word)) (" " <> folded) <|> CodeUnits.indexOf (Pattern word) folded)
    <#> \from -> { from, to: from + CodeUnits.length word }
  letters = Array.mapWithIndex (\index letter -> { letter, isFound: Array.any (\range -> index >= range.from && index < range.to) ranges }) (CodeUnits.toCharArray label)
  piece run = if (NonEmpty.head run).isFound then R.mark { children: [ text ] } else R.span { children: [ text ] }
    where
    text = R.text (CodeUnits.fromCharArray (map _.letter (NonEmpty.toArray run)))

startingWith :: String -> Int -> Array Option -> Maybe Int
startingWith text from options = first startsLabel <|> first startsWord
  where
  count = Array.length options
  order = map (\step -> (from + step) `mod` count) (Array.range 0 (count - 1))
  first test = Array.find (\index -> maybe false (test <<< fold <<< _.label) (Array.index options index)) order
  startsLabel = isJust <<< stripPrefix (Pattern text)
  startsWord = contains (Pattern (" " <> text))
