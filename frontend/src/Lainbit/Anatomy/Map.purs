module Lainbit.Anatomy.Map (Chart, Marks, View, loadChart, mkFigures, thumb) where

import Prelude

import Data.Argonaut.Decode (decodeJson)
import Data.Array as Array
import Data.Either (hush)
import Data.Foldable (for_)
import Data.Nullable (Nullable, null)
import Data.String (Pattern(..), split)
import Data.Maybe (Maybe(..), fromMaybe)
import Effect (Effect)
import Effect.Aff (Aff)
import Lainbit.Dom.Element (box)
import Lainbit.Dom.Event (handling, point)
import Lainbit.Fetch as Fetch
import React.Basic (JSX, empty)
import React.Basic.DOM as R
import React.Basic.DOM.SVG as Svg
import React.Basic.Events (handler_)
import React.Basic.Hooks (Component, component, readRefMaybe, useEffectOnce, readRef, useRef, writeRef, useState', (/\))
import React.Basic.Hooks as React
import Web.DOM (Node)
import Web.DOM.Element as Element

foreign import data Lens :: Type

foreign import lensImpl :: Element.Element -> Effect Lens

foreign import byImpl :: Lens -> Number -> Effect Unit

foreign import resetImpl :: Lens -> Effect Unit

foreign import disposeImpl :: Lens -> Effect Unit

type View = { areas :: Array (Array String), muscles :: Array (Array String) }

type Chart = { box :: String, views :: { front :: View, back :: View } }

thumb :: Chart -> Boolean -> Array String -> JSX
thumb chart back zones = Svg.svg
  { viewBox: chart.box
  , className: "anatomy-thumb"
  , children: Array.mapWithIndex piece (if back then chart.views.back else chart.views.front).areas
  }
  where
  piece index = case _ of
    [ zone, path ] -> Svg.path
      { key: show index
      , d: path
      , className: if Array.elem zone zones then "is-lit" else ""
      }
    _ -> empty

loadChart :: Aff (Maybe Chart)
loadChart = do
  found <- Fetch.json "anatomy/map.json"
  pure (found >>= (decodeJson >>> hush))

type Marks =
  { area :: String
  , areaName :: String -> String
  , muscle :: String
  , lit :: Array String
  , hunting :: Boolean
  , right :: String
  , wrong :: String
  , essential :: Array String
  , onArea :: String -> Effect Unit
  , onMuscle :: String -> Effect Unit
  }

type Tip = { label :: String, x :: Number, y :: Number, flip :: Boolean }

mkFigures :: Component { chart :: Chart, marks :: Marks }
mkFigures = component "BodyMap" \{ chart, marks } -> React.do
  tip /\ setTip <- useState' (Nothing :: Maybe Tip)
  frame <- useRef (null :: Nullable Node)
  lens <- useRef (Nothing :: Maybe Lens)

  useEffectOnce do
    node <- readRefMaybe frame
    for_ (node >>= Element.fromNode) \element -> lensImpl element >>= (writeRef lens <<< Just)
    pure (readRef lens >>= flip for_ disposeImpl)

  let
    over label = handling \event -> do
      at <- point event
      node <- readRefMaybe frame
      for_ (node >>= Element.fromNode) \element -> do
        edge <- box element
        setTip (if marks.hunting then Nothing else Just { label, x: at.x - edge.left, y: at.y - edge.top, flip: at.x - edge.left > edge.width / 2.0 })

    leave = handler_ (setTip Nothing)

    brief name = fromMaybe name (Array.head (split (Pattern ",") name))

    kept name = Array.null marks.essential || Array.elem (brief name) marks.essential

    shownName name = if Array.null marks.essential then name else brief name

    zoomed factor = handler_ (readRef lens >>= flip for_ (flip byImpl factor))

    control key text action = R.button { key, type: "button", className: "anatomy-zoom-step", title: key, onClick: action, children: [ R.text text ] }

    figure label view = R.figure
      { key: label
      , children:
          [ Svg.svg
              { viewBox: chart.box
              , children: Array.mapWithIndex area view.areas <> Array.mapWithIndex muscle view.muscles
              }
          , R.figcaption_ [ R.text label ]
          ]
      }

    area index = case _ of
      [ zone, path ] -> Svg.path
        { key: "area" <> show index
        , d: path
        , className: "map-area" <> shade zone
        , onClick: handler_ (marks.onArea zone)
        , onMouseMove: over (marks.areaName zone)
        , onMouseLeave: leave
        }
      _ -> empty

    shade zone
      | marks.right /= "" = if zone == marks.right then " is-right" else if zone == marks.wrong then " is-wrong" else ""
      | marks.area /= zone = ""
      | Array.null marks.lit && marks.muscle == "" = " is-lit"
      | otherwise = " is-near"

    muscle index = case _ of
      [ name, _, path ] | kept name -> Svg.path
        { key: "muscle" <> show index
        , d: path
        , className: "map-muscle" <> tone name
        , onClick: handler_ (marks.onMuscle name)
        , onMouseMove: over (shownName name)
        , onMouseLeave: leave
        }
      _ -> empty

    tone name
      | marks.right /= "" = " is-faint"
      | marks.muscle /= "" = if marks.muscle == name then " is-lit" else " is-dim"
      | Array.null marks.lit = if marks.area == "" then "" else " is-dim"
      | Array.elem name marks.lit = " is-lit"
      | otherwise = " is-dim"

  pure $ R.div
    { className: "anatomy-map" <> if marks.hunting then " is-hunting" else ""
    , ref: frame
    , children:
        [ R.div { className: "anatomy-sheet", children: [ figure "Anterior (frente)" chart.views.front, figure "Posterior (costas)" chart.views.back ] }
        , R.div
            { className: "anatomy-zoom"
            , children:
                [ control "Aproximar" "+" (zoomed 1.4)
                , control "Afastar" "−" (zoomed (1.0 / 1.4))
                , control "Ver inteiro" "↺" (handler_ (readRef lens >>= flip for_ resetImpl))
                ]
            }
        , case tip of
            Just found -> R.span
              { className: "anatomy-tip is-floating"
              , style: R.css { left: show (if found.flip then found.x - 14.0 else found.x + 14.0) <> "px", top: show (found.y + 14.0) <> "px", translate: if found.flip then "-100%" else "0" }
              , children: [ R.text found.label ]
              }
            Nothing -> empty
        ]
    }
