module Lainbit.Mobile.Writing.Table
  ( table
  ) where

import Data.Text (Text)
import Lainbit.Mobile.Look (number)
import Lainbit.Mobile.Rich (runs)
import Lainbit.Mobile.Tokens
import Lainbit.Table (Table (..))
import Native.View

table :: Double -> Double -> Color -> Table -> [Attr msg] -> View msg
table textPoints room links found attrs =
  stack
    ([keyed "table", margin 6 0 22 0, corner radius.block, stroke 1 line] <> attrs)
    [ slide
        [keyed "slide", wide]
        ( column
            [keyed "rows"]
            ( tableLine 600 [fill (faded raised 0.6)] "heading" found.heading
                : concat (zipWith below [0 ..] found.rows)
            )
        )
    ]
  where
    points = textPoints * 0.94
    across = fromIntegral (length found.heading)
    breadth = max 110 ((room - 1 - across) / across)
    below :: Int -> [Text] -> [View msg]
    below index cells =
      [ column [keyed ("rule-" <> number index), wide, height 1, fill line] []
      , tableLine 400 [] (number index) cells
      ]
    tableLine weight ground rowKey cells = row (keyed rowKey : ground) (concat (zipWith (cell weight) [0 ..] cells))
    cell :: Double -> Int -> Text -> [View msg]
    cell weight index content =
      [column [keyed ("edge-" <> number index), width 1, tall, fill line] [] | index > 0]
        <> [ rich
               ( [ keyed (number index)
                 , width breadth
                 , padding 8 12 8 12
                 , ink foreground
                 ]
                   <> body weight points
                   <> [leading (points * 1.5)]
               )
               (runs "body" links content)
           ]
