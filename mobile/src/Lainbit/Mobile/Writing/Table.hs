module Lainbit.Mobile.Writing.Table
  ( table
  ) where

import Data.Text (Text)
import Data.Text qualified as T
import Lainbit.Editor (Field (..), Line (..), Msg (..))
import Lainbit.Mobile.Look (number)
import Lainbit.Mobile.Model (Model (..))
import Lainbit.Mobile.Model qualified as Model
import Lainbit.Mobile.Rich (runs)
import Lainbit.Mobile.Settings (textSize)
import Lainbit.Mobile.Tokens
import Lainbit.Mobile.Writing.Block
import Lainbit.Table (Cell (..), Table (..))
import Lainbit.Table qualified as Table
import Native.Runtime (Window (..))
import Native.View hiding (column, row)
import Native.View qualified as View

table :: Block -> Table -> Maybe Cell -> [Attr Model.Msg] -> View Model.Msg
table block found active attrs =
  stack
    ([keyed "table", margin 6 0 22 0, corner radius.block, stroke 1 line] <> attrs)
    [ slide
        [keyed "slide", wide]
        ( View.column
            [keyed "rows"]
            ( tableLine 600 [fill (faded raised 0.6)] 0 found.heading
                : concat (zipWith below [1 ..] found.rows)
            )
        )
    ]
  where
    points = textSize block.model.settings * 0.94
    room = block.model.window.across - 2 * gutter - step * fromIntegral block.line.level
    across = fromIntegral (Table.width found)
    breadth = max 110 ((room - 1 - across) / across)
    below :: Int -> [Text] -> [View Model.Msg]
    below index cells =
      [ View.column [keyed ("rule-" <> number index), wide, height 1, fill line] []
      , tableLine 400 [] index cells
      ]
    tableLine weight ground index cells =
      View.row
        (keyed (number index) : ground)
        (concat (zipWith (cell weight) [Cell {line = index, column} | column <- [0 ..]] cells))
    cell weight spot content =
      [ View.column [keyed ("edge-" <> number spot.column), width 1, tall, fill line] []
      | spot.column > 0
      ]
        <> [ case block.line.field of
               Just writing | active == Just spot -> editor writing weight spot
               _ -> shown weight spot content
           ]
    shown weight spot content =
      rich
        ( keyed (number spot.column)
            : dressed weight
              <> [onTapAt (\at -> write block [EnterCell block.line.key spot (min (T.length content) at.offset)])]
        )
        (runs "body" block.tone content)
    editor writing weight spot =
      field
        ( keyed ("editor-" <> number spot.column)
            : dressed weight
              <> [ stroke 2 block.tone
                 , tint accent
                 , caret writing.cursor writing.revision
                 , onType (Model.Typing block.page)
                 , onSelect Model.Picked
                 , onErase (write block [JoinAbove])
                 ]
        )
        writing.input
    dressed weight =
      [width breadth, tall, least (points * 1.5 + 16), padding 8 12 8 12, ink foreground]
        <> body weight points
        <> [leading (points * 1.5)]
