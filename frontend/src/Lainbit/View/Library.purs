module Lainbit.View.Library (mkLibrary) where

import Prelude

import Data.Array as Array
import Data.Maybe (Maybe(..), maybe)
import Effect (Effect)
import Foreign.Object as Object
import Lainbit.Art (art, edge)
import Lainbit.Dom (pageTitle)
import Lainbit.Graph (Edge, Picture, Placed)
import Lainbit.Graph as Graph
import Lainbit.Look as Look
import Lainbit.Markup as Markup
import Lainbit.Properties (Properties)
import Lainbit.Properties as Properties
import Lainbit.Route (Route(..), href)
import Lainbit.Types (PageInfo, Topic)
import Lainbit.View.Icon as Icon
import Lainbit.Words.Pages (words)
import React.Basic (JSX, empty)
import React.Basic.DOM as R
import React.Basic.DOM.SVG as SVG
import React.Basic.Events (handler_)
import React.Basic.Hooks (Component, component, useMemo, useState', (/\))
import React.Basic.Hooks as React

type Props =
  { pages :: Array PageInfo
  , topics :: Array Topic
  , asGraph :: Boolean
  , onNew :: Effect Unit
  }

mkLibrary :: Component Props
mkLibrary = component "Library" \{ pages, topics, asGraph, onNew } -> React.do
  hovered /\ setHovered <- useState' (Nothing :: Maybe Int)
  drawing <- useMemo { pages, asGraph } \_ -> if asGraph then Just (Graph.picture pageTitle pages) else Nothing

  let
    topicOf name = Array.find (\t -> t.title == name) topics
    propertiesOf name = maybe Object.empty _.properties (Array.find (\p -> p.name == name) pages)

  pure $ R.div
    { className: "library"
    , children:
        [ R.header
            { className: "cover tone-purple"
            , children:
                [ edge
                , art "Portuguese"
                , R.h1_ [ R.text words.pages ]
                , R.div
                    { className: "actions"
                    , children:
                        [ R.button { type: "button", onClick: handler_ onNew, children: [ Icon.plus, R.text words.newPage ] }
                        , R.a { className: if asGraph then "choice" else "choice is-active", href: href Library, children: [ R.text words.gallery ] }
                        , R.a { className: if asGraph then "choice is-active" else "choice", href: href Graph, children: [ R.text words.map ] }
                        ]
                    }
                ]
            }
        , case drawing of
            Just picture -> graphView topicOf propertiesOf hovered setHovered picture
            Nothing -> R.div { className: "note-grid", children: map (noteCard topicOf) (Array.sortWith (not <<< isPinned) (Array.filter (not <<< _.journal) pages)) }
        ]
    }

isPinned :: PageInfo -> Boolean
isPinned page = Properties.has Properties.Pinned page.properties

noteCard :: (String -> Maybe Topic) -> PageInfo -> JSX
noteCard topicOf page = R.a
  { key: page.name
  , className: "note-card " <> look.tone
  , href: href (Page page.name)
  , children:
      [ look.art
      , R.h2_ [ maybe empty (\icon -> R.span { className: "page-icon", children: [ R.text icon ] }) (Properties.lookup Properties.Icon page.properties), R.text page.name ]
      , R.p_ [ R.text (Markup.plain page.preview) ]
      , if isPinned page then Icon.pin else empty
      ]
  }
  where
  look = Look.page (topicOf page.name) page.name page.properties

graphView :: (String -> Maybe Topic) -> (String -> Properties) -> Maybe Int -> (Maybe Int -> Effect Unit) -> Picture -> JSX
graphView topicOf propertiesOf hovered setHovered { nodes, edges, width, height } = R.div
  { className: "graph"
  , children:
      [ SVG.svg
          { viewBox: "0 0 " <> show width <> " " <> show height
          , style: R.css { width }
          , children: map edgeView edges <> Array.mapWithIndex nodeView nodes
          }
      ]
  }
  where
  touches :: Int -> Edge -> Boolean
  touches index edge = edge.source == index || edge.target == index

  near index = case hovered of
    Nothing -> true
    Just center -> index == center || Array.any (\edge -> touches center edge && touches index edge) edges

  edgeView :: Edge -> JSX
  edgeView edge = case Array.index nodes edge.source, Array.index nodes edge.target of
    Just a, Just b -> SVG.line
      { className: case hovered of
          Just center | touches center edge -> "edge is-near"
          _ -> "edge"
      , x1: show a.x
      , y1: show a.y
      , x2: show b.x
      , y2: show b.y
      }
    _, _ -> empty

  nodeView :: Int -> Placed -> JSX
  nodeView index node = SVG.a
    { key: node.name
    , href: href (Page node.name)
    , className: "node " <> (Look.page (topicOf node.name) node.name (propertiesOf node.name)).tone <> (if near index then "" else " is-far")
    , onMouseEnter: handler_ (setHovered (Just index))
    , onMouseLeave: handler_ (setHovered Nothing)
    , children:
        [ SVG.rect
            { x: show (node.x - node.width / 2.0)
            , y: show (node.y - 24.0)
            , width: show node.width
            , height: "48"
            , rx: "16"
            }
        , SVG.text { x: show node.x, y: show node.y, children: [ R.text (pageTitle node.name) ] }
        ]
    }
