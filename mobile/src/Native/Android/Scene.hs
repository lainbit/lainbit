module Native.Android.Scene
  ( sceneOf
  ) where

import Data.Bits (shiftR, (.&.))
import Data.Text (Text)
import Data.Text qualified as T
import Native.View (Color, Exhibit (..), Mesh (..), argb)

sceneOf :: Exhibit -> Text
sceneOf exhibit = T.intercalate "\n" (camera : map written exhibit.meshes)
  where
    camera =
      T.unwords (coordinates exhibit.facing <> [shown exhibit.away] <> take 3 (shares exhibit.backdrop))

written :: Mesh -> Text
written mesh =
  T.intercalate
    "\t"
    [ mesh.title
    , T.unwords (file : map shown [positions, vertices, indices, triangles])
    , T.unwords (coordinates mesh.lowest <> coordinates mesh.grain)
    , T.unwords
        (shares mesh.paint <> take 3 (shares mesh.glow) <> [if mesh.isTouchable then "1" else "0"])
    ]
  where
    (file, positions, vertices, indices, triangles) = mesh.source

coordinates :: (Double, Double, Double) -> [Text]
coordinates (x, y, z) = map shown [x, y, z]

shares :: Color -> [Text]
shares color =
  [ shown (fromIntegral ((argb color `shiftR` shift) .&. 0xff) / 255 :: Double)
  | shift <- [16, 8, 0, 24]
  ]

shown :: Show a => a -> Text
shown = T.pack . show
