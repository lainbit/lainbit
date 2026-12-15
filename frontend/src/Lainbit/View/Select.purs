module Lainbit.View.Select
  ( Align(..)
  , Option
  , Props
  , select
  ) where

import Prelude

import Control.Alt ((<|>))
import Data.Array as Array
import Data.Foldable (for_)
import Data.Maybe (Maybe(..), fromMaybe, isJust, isNothing, maybe)
import Data.Nullable (Nullable, null)
import Data.String (Pattern(..), contains, length, split, stripPrefix)
import Effect (Effect)
import Effect.Uncurried (mkEffectFn1)
import Effect.Unsafe (unsafePerformEffect)
import Foreign.Object as Object
import Lainbit.Browser (get, set, thing)
import Lainbit.Dom.Event (Press, isComposing, pressOf, prevent, stop, target)
import Lainbit.Search (fold)
import Lainbit.View.Icon as Icon
import Lainbit.Words.Editor (words)
import Lainbit.View.Select.Panel (focusTrigger, present, showActive)
import Lainbit.View.Select.Typing (pendingText, remember)
import React.Basic (JSX, empty)
import React.Basic.DOM as R
import React.Basic.DOM.Events (stopPropagation, targetValue)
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
onKeys decide = mkEffectFn1 \synthetic -> do
  let event = thing synthetic
  composing <- isComposing event
  unless composing do
    press <- pressOf event
    case decide press of
      Nothing -> set "isPropagationStopped" (\(_ :: Unit) -> true) event
      Just effect -> do
        stop event
        when (press.key /= "Tab") (prevent event)
        effect

onPoint :: Effect Unit -> EventHandler
onPoint effect = mkEffectFn1 \synthetic -> do
  across <- get "movementX" (thing synthetic)
  down <- get "movementY" (thing synthetic)
  when (across /= 0.0 || down /= 0.0) effect

keepFocus :: EventHandler
keepFocus = mkEffectFn1 \synthetic -> do
  let event = thing synthetic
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
          "Home" -> Just (move 0)
          "End" -> Just (move (Array.length shown - 1))
          "Enter" -> Just pickActive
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
          [ R.span { className: "select-label", children: [ R.text option.label ] }
          , hintView option
          , if option.value == props.value then Icon.check else empty
          ]
      }

    hintView option = if option.hint == "" then empty else R.span { className: "select-hint", children: [ R.text option.hint ] }

    searchView = R.div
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
    , onMouseDown: handler stopPropagation \_ -> pure unit
    , onClick: handler stopPropagation \_ -> pure unit
    , onFocus: handler stopPropagation \_ -> pure unit
    , onBlur: handler stopPropagation \_ -> pure unit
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
                  , if Array.null shown then R.p { className: "select-nothing", children: [ R.text words.select.nothingFound ] } else empty
                  ]
            }
        ]
    }

manyOptions :: Int
manyOptions = 12

matching :: String -> Array Option -> Array Option
matching query options
  | query == "" = options
  | otherwise = found.yes <> found.no
      where
      asked = split (Pattern " ") (fold query)
      found = Array.partition (isAtWordStart <<< fold <<< _.label) (Array.filter (hasAll <<< fold <<< _.label) options)
      hasAll label = Array.all (\word -> contains (Pattern word) label) asked
      isAtWordStart label = Array.all (\word -> contains (Pattern (" " <> word)) (" " <> label)) asked

startingWith :: String -> Int -> Array Option -> Maybe Int
startingWith text from options = first startsLabel <|> first startsWord
  where
  count = Array.length options
  order = map (\step -> (from + step) `mod` count) (Array.range 0 (count - 1))
  first test = Array.find (\index -> maybe false (test <<< fold <<< _.label) (Array.index options index)) order
  startsLabel = isJust <<< stripPrefix (Pattern text)
  startsWord = contains (Pattern (" " <> text))
