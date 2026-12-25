module Lainbit.Mobile.Writing.MindMap
  ( mindMap
  , opening
  ) where

import Data.Text (Text)
import Lainbit.Editor (Line (..), Msg (ToggleFold))
import Lainbit.MindMap (Node (..), titleOf)
import Lainbit.Mobile.Look
import Lainbit.Mobile.Model qualified as Model
import Lainbit.Mobile.Rich (runs)
import Lainbit.Mobile.Tokens hiding (line)
import Lainbit.Mobile.Writing.Block
import Native.View

opening :: Block -> View Model.Msg
opening block =
  switch
    block
    "Ver como mapa"
    "branches"
    [hug, margin 4 0 0 28, padding 5 12 5 9, corner 16, fill panel]

mindMap :: Block -> [Node] -> View Model.Msg
mindMap block nodes =
  column
    [keyed "mind-map", wide, margin 10 0 4 0, corner 20, fill panel]
    [ slide
        [keyed "slide", wide]
        ( row
            [keyed "tree", padding 26 24 14 24]
            (root : [branches (faded muted 0.5) (zip (cycle tones) nodes) | not (null nodes)])
        )
    , switch block "Ver como lista" "list" [hug, margin 0 0 12 16]
    ]
  where
    root =
      rich
        ( [ keyed "root"
          , limit 230
          , padding 11 18 11 18
          , corner 16
          , fill accent
          , ink darkInk
          ]
            <> display 700 17
            <> [leading 21.25]
        )
        (runs "display" darkInk (titleOf block.line.source))
    tones = map (.tone) [pink, blue, green, orange, purple, yellow, coral, lime]

branches :: Color -> [(Color, Node)] -> View Model.Msg
branches trunk nodes =
  row
    [keyed "branches"]
    [ twig "stem" trunk
    , column [keyed "kids"] (zipWith kid [1 ..] nodes)
    ]
  where
    count = length nodes
    kid index (tone, node) =
      row
        [keyed (number node.key)]
        ( [ column
              [keyed "trunk", width 2, tall]
              [ column ([keyed "upper", width 2, grow] <> [fill trunk | index > 1]) []
              , column ([keyed "lower", width 2, grow] <> [fill trunk | index < count]) []
              ]
          | count > 1
          ]
            <> [ twig "twig" trunk
               , row
                   [keyed "node", padding 5 0 5 0]
                   (leaf tone node : [branches (faded tone 0.7) (map (tone,) node.kids) | not (null node.kids)])
               ]
        )

twig :: Text -> Color -> View msg
twig name color = column [keyed name, width 20, height 2, fill color, place Middle Middle] []

leaf :: Color -> Node -> View msg
leaf tone node =
  rich
    ( [ keyed "leaf"
      , limit 230
      , padding 7 13 7 13
      , corner radius.control
      , fill (mix tone bg 0.24)
      , stroke 1.5 (faded tone 0.55)
      , ink foreground
      ]
        <> body 400 15
        <> [leading 20.25]
    )
    (runs "body" tone node.text)

switch :: Block -> Text -> Text -> [Attr Model.Msg] -> View Model.Msg
switch block title shape attrs =
  row
    ([keyed shape, gap 6, onTap (write block [ToggleFold block.line.key])] <> attrs)
    [ icon shape 16 muted [keyed "icon"]
    , label ([keyed "text", single, ink muted] <> body 600 13) title
    ]
