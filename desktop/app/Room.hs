module Room (Room (..), roomFor, gutter) where

data Room = Room
  { width :: Float
  , height :: Float
  , side :: Float
  , column :: Float
  , margin :: Float
  , wide :: Float
  , wideMargin :: Float
  , spot :: Float
  }
  deriving stock (Show, Eq)

gutter :: Float
gutter = 30

roomFor :: Float -> Float -> Bool -> Room
roomFor width height hidden =
  Room
    { width = width
    , height = height
    , side = side
    , column = column
    , margin = side + (free - column) / 2
    , wide = wide
    , wideMargin = side + (free - wide) / 2
    , spot = max 24 ((free - 760) / 2 - 130)
    }
  where
    side = if hidden || width < 860 then 0 else 284
    free = width - side
    column = min 760 (free - 80)
    wide = min 1120 (free - 80)
