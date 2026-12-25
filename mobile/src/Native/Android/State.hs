module Native.Android.State
  ( Stage (..)
  , Errand (..)
  , Arrival (..)
  , Edges (..)
  , Edge (..)
  , Live (..)
  , fresh
  , withLive
  , update
  , pixels
  , channels
  , isGroup
  , isText
  , group
  , linear
  , label
  , entryOf
  , figureOf
  , imageView
  , webView
  , seekBar
  ) where

import Control.Concurrent.Chan (Chan)
import Control.Monad.IO.Class (MonadIO (..))
import Data.Foldable (for_)
import Data.IORef (IORef, atomicModifyIORef', readIORef)
import Data.Int (Int32)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Set (Set)
import Data.Text (Text)
import Native.Diff (NodeId)
import Native.Java
import Native.Jni (Cache, Jni, Ref, assume, nil)
import Native.View (Color, Extent, Framing, Spot, Widget (..), argb)

data Stage = Stage
  { cache :: Cache
  , activity :: Ref MainActivity
  , scale :: Double
  , lives :: IORef (Map NodeId Live)
  , top :: IORef (Maybe NodeId)
  , bars :: IORef (Edges Int32)
  , faces :: IORef (Map (Text, Int) (Ref Typeface))
  , pictures :: IORef (Map Text (Ref Bitmap))
  , requested :: IORef (Set Text)
  , errands :: Chan Errand
  , arrived :: IORef [Arrival]
  , wished :: IORef (Maybe (Text -> Errand))
  , player :: IORef (Maybe (Ref MediaPlayer))
  , voice :: IORef (Maybe (Ref MediaPlayer))
  , recorder :: IORef (Maybe (Ref MediaRecorder))
  , expected :: IORef (Maybe Double)
  }

data Errand = Fetch Text | Keep Text FilePath | Carry Text Text FilePath

data Arrival = Fetched Text (Ref Bitmap) | Stored FilePath | Carried FilePath Bool

data Edge = Edge
  { thickness :: Double
  , color :: Color
  , isDashed :: Bool
  }

data Edges a = Edges
  { above :: a
  , right :: a
  , below :: a
  , left :: a
  }

data Live = Live
  { node :: NodeId
  , view :: Ref View
  , kind :: Widget
  , within :: Maybe Widget
  , attached :: Bool
  , lead :: Double
  , grow :: Double
  , shrinks :: Bool
  , fill :: Int32
  , corner :: Double
  , stroke :: Maybe Edge
  , wide :: Maybe Extent
  , high :: Maybe Extent
  , spot :: Maybe (Spot, Spot)
  , margin :: Edges Double
  , padding :: Edges Double
  , motions :: [Ref Animator]
  , caretRevision :: Maybe Int
  , bitmap :: Ref Bitmap
  , wanted :: Maybe Text
  , crop :: Maybe Framing
  , extent :: (Int32, Int32)
  , sweep :: Maybe (Color, Color, Double)
  , fade :: Maybe (Color, Color)
  , leading :: Double
  , trim :: Int32
  , revealing :: Bool
  }

fresh :: NodeId -> Widget -> Ref View -> Live
fresh node kind view =
  Live
    { node
    , view
    , kind
    , within = Nothing
    , attached = False
    , lead = 0
    , grow = 0
    , shrinks = False
    , fill = 0
    , corner = 0
    , stroke = Nothing
    , wide = Nothing
    , high = Nothing
    , spot = Nothing
    , margin = Edges 0 0 0 0
    , padding = Edges 0 0 0 0
    , motions = []
    , caretRevision = Nothing
    , bitmap = nil
    , wanted = Nothing
    , crop = Nothing
    , extent = (0, 0)
    , sweep = Nothing
    , fade = Nothing
    , leading = 0
    , trim = 0
    , revealing = False
    }

withLive :: Stage -> NodeId -> (Live -> Jni ()) -> Jni ()
withLive stage node action = do
  known <- liftIO (readIORef stage.lives)
  for_ (Map.lookup node known) action

update :: Stage -> Live -> (Live -> Live) -> Jni Live
update stage live change = liftIO . atomicModifyIORef' stage.lives $ \known ->
  let changed = change (Map.findWithDefault live live.node known)
   in (Map.insert live.node changed known, changed)

pixels :: Stage -> Double -> Int32
pixels stage points = round (points * stage.scale)

channels :: Color -> Int32
channels = fromIntegral . argb

isGroup :: Live -> Bool
isGroup live = live.kind `elem` [Column, Row, Scroll, Stack, Slide, Flow, Supple]

isText :: Live -> Bool
isText live = live.kind `elem` [Label, Button, Field]

group :: Live -> Ref ViewGroup
group live = assume live.view

linear :: Live -> Ref LinearLayout
linear live = assume live.view

label :: Live -> Ref TextView
label live = assume live.view

entryOf :: Live -> Ref Entry
entryOf live = assume live.view

seekBar :: Live -> Ref SeekBar
seekBar live = assume live.view

webView :: Live -> Ref WebView
webView live = assume live.view

figureOf :: Live -> Ref Figure
figureOf live = assume live.view

imageView :: Live -> Ref ImageView
imageView live = assume live.view
