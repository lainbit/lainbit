module Lainbit.Mobile.Screen.Library
  ( library
  , atlas
  ) where

import Data.List (sortOn)
import Data.Map.Strict qualified as Map
import Data.Maybe (maybeToList)
import Data.Text qualified as T
import Lainbit.Calendar (titleOf)
import Lainbit.Mobile.Atlas (Chart (..), Edge (..), Place (..), nodeHeight)
import Lainbit.Mobile.Look
import Lainbit.Mobile.Model
import Lainbit.Mobile.Pieces
import Lainbit.Mobile.Tokens
import Lainbit.Notes (PageInfo (..), pageInfo)
import Native.Runtime (Window (..))
import Native.View hiding (Place)

library :: Model -> View Msg
library model =
  column
    [keyed "library", padding 0 0 120 0]
    [ heading Library
    , column [keyed "notes", margin 0 20 0 20] [gridOf 2 14 24 (map card shown)]
    ]
  where
    shown =
      sortOn
        (\info -> (not (isPinned info), T.toLower info.name))
        [info | page <- model.pages, let info = pageInfo page, not info.journal]

heading :: Screen -> View Msg
heading screen =
  cover
    purple
    (Just (drawing "Portuguese"))
    30
    152
    []
    [ headline purple "Páginas"
    , actions [create, choice "Galeria" Library, choice "Mapa" Atlas]
    ]
  where
    choice title target =
      button
        ( [ keyed title
          , padding 8 14 8 14
          , corner radius.control
          , ink paper
          , onTap (Tab target)
          ]
            <> [fill (faded paper 0.18) | screen == target]
            <> controlText
        )
        title
    create =
      row
        [ keyed "create"
        , padding 9 16 9 16
        , corner radius.card
        , gap 8
        , fill paper
        , onTap (NewPage Nothing)
        ]
        [ icon "plus" 20 darkInk [keyed "plus"]
        , label ([keyed "text", ink darkInk] <> controlText) "Nova página"
        ]

atlas :: Model -> View Msg
atlas model =
  column
    [keyed "atlas", padding 0 0 120 0]
    [ heading Atlas
    , stack
        [keyed "map", wide, height (max (model.window.down * 0.56) (fit drawn.down))]
        [ stack
            [ keyed "drawing"
            , width (fit drawn.across)
            , height (fit drawn.down)
            , place Middle Middle
            ]
            (map edgeLine joined <> map node drawn.places)
        ]
    ]
  where
    drawn = model.charted
    fit = (* min 1 ((model.window.across - 40) / drawn.across))
    joined = [(from, to) | edge <- drawn.edges, from <- placed edge.source, to <- placed edge.target]
    placed name = filter ((== name) . (.name)) drawn.places
    edgeLine (from, to) =
      let (over, under) = (to.x - from.x, to.y - from.y)
          long = sqrt (over * over + under * under)
          thick = 3
       in column
            [ keyed (from.name <> "-" <> to.name)
            , width (fit long)
            , height (fit thick)
            , fill line
            , turned (atan2 under over * 180 / pi)
            , place Start Start
            , margin (fit (from.y + to.y - thick) / 2) 0 0 (fit (from.x + to.x - long) / 2)
            ]
            []
    node at =
      let (hue, _) = lookOf model at.name
       in stack
            [ keyed at.name
            , width (fit at.width)
            , height (fit nodeHeight)
            , corner (fit 16)
            , fill hue.tone
            , place Start Start
            , margin (fit (at.y - nodeHeight / 2)) 0 0 (fit (at.x - at.width / 2))
            , onTap (Open at.name)
            ]
            [ label
                ( [ keyed "name"
                  , ink hue.front
                  , single
                  , place Middle Middle
                  ]
                    <> body 600 (fit 16)
                )
                (titleOf at.name)
            ]

isPinned :: PageInfo -> Bool
isPinned info = Map.member "fixada" info.properties

card :: PageInfo -> View Msg
card info =
  column
    [keyed info.name, grow, place Start Start, onTap (Open info.name)]
    [ stack
        [keyed "cover", wide, height 112, corner radius.card, fill hue.air]
        ( [ image
              [ keyed "scene"
              , wide
              , height 145.5
              , place Start End
              , filledAt 0.3 1
              ]
              ("scenery/" <> hue.scene <> "-thumb.webp")
          ]
            <> [ image
                   [ keyed "art"
                   , wide
                   , tall
                   , contain
                   , padding 14 0 0 0
                   ]
                   shown
               | shown <- maybeToList picture
               ]
            <> [ icon
                   "pin-filled"
                   20
                   darkInk
                   [ keyed "pin"
                   , place End Start
                   , margin 12 12 0 0
                   ]
               | isPinned info
               ]
        )
    , label
        ( [ keyed "name"
          , ink foreground
          , leading 23.75
          , tracking (-0.025)
          , margin 12 0 0 0
          ]
            <> display 700 19
        )
        (foldMap (<> " ") (Map.lookup "icone" info.properties) <> info.name)
    , label
        ( [ keyed "preview"
          , ink muted
          , atMost 2
          , margin 3 0 0 0
          ]
            <> asideText
            <> [leading 21.75]
        )
        (plainly info.preview)
    ]
  where
    (hue, picture) = pageLook info.name info.properties
