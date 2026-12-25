module Lainbit.Mobile.Menu
  ( Entry (..)
  , menu
  , trigger
  ) where

import Data.Maybe (maybeToList)
import Data.Text (Text)
import Data.Text qualified as T
import Lainbit.Mobile.Look
import Lainbit.Mobile.Model
import Lainbit.Mobile.Pieces (covering)
import Lainbit.Mobile.Tokens
import Lainbit.Search (simplify)
import Native.Runtime (Window (..))
import Native.View

data Entry = Entry
  { key :: Text
  , name :: Text
  , count :: Maybe Int
  , chosen :: Bool
  , msg :: Msg
  }

menu :: Model -> Spot -> Double -> Contact -> [Entry] -> [View Msg]
menu model side widest at entries =
  [ column [keyed "menu-veil", wide, tall, onTap Close] []
  , column
      [ keyed "menu"
      , width across
      , height down
      , place Start Start
      , margin
          (covering + top)
          0
          0
          (if side == Start then gutter else model.window.across - gutter - across)
      , corner radius.bar
      , fill raised
      ]
      ( [searching model.query | isSearchable]
          <> [ scroll
                 [keyed "options", wide, grow]
                 (column [keyed "inside", pad 8, gap rowGap] (map option (take manyShown found)))
             ]
      )
  ]
  where
    isSearchable = length entries > manyEntries
    wanted = simplify (T.strip model.query)
    found
      | T.null wanted = entries
      | otherwise = filter ((wanted `T.isInfixOf`) . simplify . (.name)) entries
    across = min widest (model.window.across - 2 * gutter)
    room = model.window.down - systemBars
    content = fromIntegral (length entries) * (rowHeight + rowGap) - rowGap + 16
    down = minimum [430, room - 16, content]
    top
      | isSearchable = 64
      | otherwise = max 8 (min (at.down + 24) (room - down - 8))

searching :: Text -> View Msg
searching query =
  row
    [keyed "searching", height 50, padding 0 14 0 16, gap 10]
    [ icon "search" 18 muted [keyed "glass"]
    , field
        ( [ keyed "query"
          , grow
          , ink foreground
          , tint accent
          , hint "Buscar"
          , onType (const . Search)
          ]
            <> body 500 16
        )
        query
    ]

option :: Entry -> View Msg
option entry =
  row
    ( [ keyed entry.key
      , height rowHeight
      , padding 0 14 0 14
      , gap 10
      , corner 11
      , onTap entry.msg
      ]
        <> [fill accent | entry.chosen]
    )
    ( [label ([keyed "name", grow, single, ink front] <> body weight 16) entry.name]
        <> [ label
               ([keyed "count", ink (if entry.chosen then darkInk else muted)] <> body weight 15)
               (thousands amount)
           | amount <- maybeToList entry.count
           ]
        <> [icon "check-bold" 17 darkInk [keyed "check"] | entry.chosen]
    )
  where
    front = if entry.chosen then darkInk else foreground
    weight = if entry.chosen then 600 else 500

manyEntries, manyShown :: Int
manyEntries = 12
manyShown = 80

rowHeight, rowGap, systemBars :: Double
rowHeight = 46
rowGap = 2
systemBars = 72

trigger :: Text -> Color -> [Attr Msg] -> Text -> (Contact -> Msg) -> View Msg
trigger name color attrs content msg =
  row
    ( [ keyed name
      , hug
      , padding 7 8 7 12
      , corner radius.control
      , gap 4
      , onTapAt msg
      ]
        <> attrs
    )
    [ label ([keyed "label", ink color, single, limit 210] <> body 500 15 <> [leading 21]) content
    , icon "chevron-down" 16 color [keyed "chevron", alpha 0.75]
    ]
