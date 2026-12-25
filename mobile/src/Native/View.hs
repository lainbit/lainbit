module Native.View
  ( View (..)
  , Widget (..)
  , Prop (..)
  , PropKey (..)
  , Spot (..)
  , Extent (..)
  , Framing (..)
  , Keeping (..)
  , Run (..)
  , bare
  , backed
  , Tween (..)
  , Axis (..)
  , Curve (..)
  , Cycle (..)
  , Event (..)
  , Signal (..)
  , Contact (..)
  , Playback (..)
  , Handler (..)
  , Attr
  , Color (..)
  , rgb
  , rgba
  , argb
  , recolored
  , propKey
  , eventOf
  , raisedBy
  , column
  , row
  , scroll
  , slide
  , stack
  , flow
  , supple
  , label
  , rich
  , button
  , field
  , image
  , sketch
  , player
  , slider
  , sculpture
  , Mesh (..)
  , Exhibit (..)
  , hint
  , size
  , bold
  , face
  , ink
  , fill
  , pad
  , padding
  , gap
  , corner
  , grow
  , shrink
  , width
  , height
  , wide
  , tall
  , stroke
  , dashed
  , place
  , margin
  , leading
  , tracking
  , alpha
  , turned
  , contain
  , uncropped
  , centered
  , numeric
  , rightward
  , underline
  , struck
  , tint
  , filled
  , filledAt
  , land
  , sweep
  , fade
  , stretch
  , unclip
  , single
  , atMost
  , hug
  , limit
  , least
  , balance
  , reveal
  , caret
  , motion
  , daylight
  , awake
  , linear
  , easing
  , keyed
  , onTap
  , onTapAt
  , onType
  , onSelect
  , onErase
  , onFollow
  , onDrag
  , onPoint
  , settle
  ) where

import Data.Bits (shiftL, shiftR, (.&.), (.|.))
import Data.Maybe (listToMaybe)
import Data.Text (Text)
import Data.Word (Word32)
import Prelude hiding (cycle)

data Widget
  = Column
  | Row
  | Scroll
  | Label
  | Button
  | Field
  | Image
  | Stack
  | Slide
  | Flow
  | Supple
  | Player
  | Slider
  | Sculpture
  deriving stock (Show, Eq, Ord, Enum, Bounded)

data Color
  = Solid Word32
  | Named Text Word32
  | Faded Double Color
  | Over Color Color
  deriving stock (Show, Eq)

rgb :: Word32 -> Color
rgb hex = Solid (0xff000000 .|. hex)

rgba :: Word32 -> Double -> Color
rgba hex opacity = Faded opacity (rgb hex)

argb :: Color -> Word32
argb = \case
  Solid channels -> channels
  Named _ usual -> usual
  Faded share color ->
    let channels = argb color
     in joined (share * opacityOf channels) (`channelOf` channels)
  Over top under ->
    let (a, b) = (argb top, argb under)
        above = opacityOf a
        below = opacityOf b * (1 - above)
        whole = above + below
        blended shift
          | whole == 0 = 0
          | otherwise = (channelOf shift a * above + channelOf shift b * below) / whole
     in joined whole blended
  where
    opacityOf channels = channelOf 24 channels / 255
    channelOf shift channels = fromIntegral ((channels `shiftR` shift) .&. 0xff) :: Double
    joined opacity channel =
      shiftL (round (opacity * 255)) 24
        .|. foldr (\shift rest -> shiftL (round (channel shift)) shift .|. rest) 0 [16, 8, 0]

recolored :: (Text -> Maybe Word32) -> Color -> Color
recolored find = rgbaOf . go
  where
    rgbaOf = Solid . argb
    go = \case
      Named name usual -> maybe (Named name usual) Solid (find name)
      Faded share color -> Faded share (go color)
      Over top under -> Over (go top) (go under)
      color -> color

data Spot = Start | Middle | End
  deriving stock (Show, Eq, Ord, Enum, Bounded)

data Run = Run
  { content :: Text
  , color :: Maybe Color
  , ground :: Maybe Color
  , typeface :: Maybe (Text, Double)
  , scale :: Double
  , slanted :: Bool
  , crossed :: Bool
  }
  deriving stock (Show, Eq)

bare :: Text -> Run
bare content =
  Run
    { content
    , color = Nothing
    , ground = Nothing
    , typeface = Nothing
    , scale = 1
    , slanted = False
    , crossed = False
    }

backed :: Color -> Run -> Run
backed color run = run {ground = Just color}

data Axis = Across | Down | Opacity | Turn | Squeeze | Flatten
  deriving stock (Show, Eq, Ord, Enum, Bounded)

data Curve = Curve Double Double Double Double
  deriving stock (Show, Eq)

data Cycle = Once | Looping | Returning
  deriving stock (Show, Eq)

data Tween = Tween
  { axis :: Axis
  , values :: [Double]
  , seconds :: Double
  , elapsed :: Double
  , curve :: Curve
  , cycle :: Cycle
  }
  deriving stock (Show, Eq)

data Extent = Exactly Double | Filling | Hugging
  deriving stock (Show, Eq)

data Framing
  = Covering Double Double
  | Grounded Double Double
  deriving stock (Show, Eq)

data Keeping = Kept | Passing
  deriving stock (Show, Eq)

data Mesh = Mesh
  { title :: Text
  , source :: (Text, Int, Int, Int, Int)
  , lowest :: (Double, Double, Double)
  , grain :: (Double, Double, Double)
  , paint :: Color
  , glow :: Color
  , isTouchable :: Bool
  }
  deriving stock (Show, Eq)

data Exhibit = Exhibit
  { meshes :: [Mesh]
  , facing :: (Double, Double, Double)
  , away :: Double
  , backdrop :: Color
  }
  deriving stock (Show, Eq)

data Prop
  = Text Text
  | Hint Text
  | Size Double
  | Bold
  | Ink Color
  | Fill Color
  | Pad Double Double Double Double
  | Gap Double
  | Corner Double
  | Grow Double
  | Shrink
  | Within Widget
  | Lead Double
  | Source Keeping Text
  | Face Text Double
  | Width Extent
  | Height Extent
  | Stroke Double Color
  | Dashed Double Color
  | Place Spot Spot
  | Margin Double Double Double Double
  | Leading Double
  | Tracking Double
  | Alpha Double
  | Turned Double
  | Contain
  | Uncropped Double
  | Centered
  | Numeric
  | Trailing
  | Underline
  | Struck
  | Tint Color
  | Crop Framing
  | Sweep Color Color Double
  | Fade Color Color
  | Unclip
  | Lines Int
  | Least Double
  | Limit Double
  | Balance
  | Reveal
  | Runs [Run]
  | Caret Int Int
  | Motion [Tween]
  | Daylight
  | Film Text Int
  | Level Int Int
  | Awake
  | Display Exhibit
  deriving stock (Show, Eq)

data PropKey
  = KText
  | KHint
  | KSize
  | KBold
  | KInk
  | KFill
  | KPad
  | KGap
  | KCorner
  | KGrow
  | KShrink
  | KWithin
  | KLead
  | KSource
  | KFace
  | KWidth
  | KHeight
  | KStroke
  | KPlace
  | KMargin
  | KLeading
  | KTracking
  | KAlpha
  | KTurned
  | KContain
  | KUncropped
  | KCentered
  | KNumeric
  | KTrailing
  | KUnderline
  | KStruck
  | KTint
  | KCrop
  | KSweep
  | KFade
  | KUnclip
  | KLines
  | KLeast
  | KLimit
  | KBalance
  | KReveal
  | KRuns
  | KCaret
  | KMotion
  | KDaylight
  | KFilm
  | KLevel
  | KAwake
  | KDisplay
  deriving stock (Show, Eq, Ord, Enum, Bounded)

propKey :: Prop -> PropKey
propKey = \case
  Text _ -> KText
  Hint _ -> KHint
  Size _ -> KSize
  Bold -> KBold
  Ink _ -> KInk
  Fill _ -> KFill
  Pad {} -> KPad
  Gap _ -> KGap
  Corner _ -> KCorner
  Grow _ -> KGrow
  Shrink -> KShrink
  Within _ -> KWithin
  Lead _ -> KLead
  Source _ _ -> KSource
  Face _ _ -> KFace
  Width _ -> KWidth
  Height _ -> KHeight
  Stroke _ _ -> KStroke
  Dashed _ _ -> KStroke
  Place _ _ -> KPlace
  Margin {} -> KMargin
  Leading _ -> KLeading
  Tracking _ -> KTracking
  Alpha _ -> KAlpha
  Turned _ -> KTurned
  Contain -> KContain
  Uncropped _ -> KUncropped
  Centered -> KCentered
  Numeric -> KNumeric
  Trailing -> KTrailing
  Underline -> KUnderline
  Struck -> KStruck
  Tint _ -> KTint
  Crop _ -> KCrop
  Sweep {} -> KSweep
  Fade _ _ -> KFade
  Unclip -> KUnclip
  Lines _ -> KLines
  Least _ -> KLeast
  Limit _ -> KLimit
  Balance -> KBalance
  Reveal -> KReveal
  Runs _ -> KRuns
  Caret _ _ -> KCaret
  Motion _ -> KMotion
  Daylight -> KDaylight
  Film _ _ -> KFilm
  Level _ _ -> KLevel
  Awake -> KAwake
  Display _ -> KDisplay

data Event = Tap | Change | Select | Erase | Follow | Drag | Probe
  deriving stock (Show, Eq, Ord, Enum, Bounded)

data Contact = Contact
  { offset :: Int
  , across :: Double
  , down :: Double
  , fromLeft :: Double
  , fromTop :: Double
  }
  deriving stock (Show, Eq)

data Playback = Waiting | Playing | Paused | Buffering | Ended | Stuck | Blocked
  deriving stock (Show, Eq)

data Signal
  = Tapped Contact
  | Typed Text Int
  | Selected Int Int
  | Erased
  | Followed Int Playback
  | Dragged Int
  | Pointed Text
  deriving stock (Show, Eq)

raisedBy :: Signal -> Event
raisedBy = \case
  Tapped _ -> Tap
  Typed _ _ -> Change
  Selected _ _ -> Select
  Erased -> Erase
  Followed _ _ -> Follow
  Dragged _ -> Drag
  Pointed _ -> Probe

data Handler msg
  = OnTap msg
  | OnTapAt (Contact -> msg)
  | OnType (Text -> Int -> msg)
  | OnSelect (Int -> Int -> msg)
  | OnErase msg
  | OnFollow (Int -> Playback -> msg)
  | OnDrag (Int -> msg)
  | OnPoint (Text -> msg)
  deriving stock (Functor)

eventOf :: Handler msg -> Event
eventOf = \case
  OnTap _ -> Tap
  OnTapAt _ -> Tap
  OnType _ -> Change
  OnSelect _ -> Select
  OnErase _ -> Erase
  OnFollow _ -> Follow
  OnDrag _ -> Drag
  OnPoint _ -> Probe

data View msg = View
  { widget :: Widget
  , key :: Maybe Text
  , props :: [Prop]
  , handlers :: [Handler msg]
  , children :: [View msg]
  }
  deriving stock (Functor)

data Attr msg = AProp Prop | AOn (Handler msg) | AKey Text

build :: Widget -> [Attr msg] -> [View msg] -> View msg
build widget attrs children =
  View
    { widget
    , key = listToMaybe (reverse [k | AKey k <- attrs])
    , props = [p | AProp p <- attrs]
    , handlers = [h | AOn h <- attrs]
    , children
    }

column, row, stack, flow, supple :: [Attr msg] -> [View msg] -> View msg
column = build Column
row = build Row
stack = build Stack
flow = build Flow
supple = build Supple

scroll, slide :: [Attr msg] -> View msg -> View msg
scroll attrs inner = build Scroll attrs [inner]
slide attrs inner = build Slide attrs [inner]

label, button, field, image, sketch :: [Attr msg] -> Text -> View msg
label attrs content = build Label (AProp (Text content) : attrs) []
button attrs content = build Button (AProp (Text content) : attrs) []
field attrs content = build Field (AProp (Text content) : attrs) []
image attrs source = build Image (AProp (Source Kept source) : attrs) []
sketch attrs source = build Image (AProp (Source Passing source) : attrs) []

player :: [Attr msg] -> Text -> Int -> View msg
player attrs video start = build Player (AProp (Film video start) : attrs) []

slider :: [Attr msg] -> Int -> Int -> View msg
slider attrs position total = build Slider (AProp (Level position total) : attrs) []

rich :: [Attr msg] -> [Run] -> View msg
rich attrs runs = build Label (AProp (Runs runs) : attrs) []

sculpture :: [Attr msg] -> Exhibit -> View msg
sculpture attrs exhibit = build Sculpture (AProp (Display exhibit) : attrs) []

hint :: Text -> Attr msg
hint = AProp . Hint

size, gap, corner, leading, tracking, alpha, turned :: Double -> Attr msg
size = AProp . Size
gap = AProp . Gap
corner = AProp . Corner
leading = AProp . Leading
tracking = AProp . Tracking
alpha = AProp . Alpha
turned = AProp . Turned

width, height :: Double -> Attr msg
width = AProp . Width . Exactly
height = AProp . Height . Exactly

bold, grow, wide, tall, contain, centered, numeric, rightward, underline, struck :: Attr msg
bold = AProp Bold
grow = stretch 1

stretch :: Double -> Attr msg
stretch = AProp . Grow

shrink :: Attr msg
shrink = AProp Shrink

wide = AProp (Width Filling)
tall = AProp (Height Filling)
contain = AProp Contain
centered = AProp Centered
numeric = AProp Numeric
rightward = AProp Trailing
underline = AProp Underline
struck = AProp Struck

face :: Text -> Double -> Attr msg
face family weight = AProp (Face family weight)

ink, fill :: Color -> Attr msg
ink = AProp . Ink
fill = AProp . Fill

stroke, dashed :: Double -> Color -> Attr msg
stroke w c = AProp (Stroke w c)
dashed w c = AProp (Dashed w c)

place :: Spot -> Spot -> Attr msg
place across down = AProp (Place across down)

pad :: Double -> Attr msg
pad n = AProp (Pad n n n n)

padding, margin :: Double -> Double -> Double -> Double -> Attr msg
padding t r b l = AProp (Pad t r b l)
margin t r b l = AProp (Margin t r b l)

balance :: Attr msg
balance = AProp Balance

reveal :: Attr msg
reveal = AProp Reveal

caret :: Int -> Int -> Attr msg
caret offset revision = AProp (Caret offset revision)

daylight, awake :: Attr msg
daylight = AProp Daylight
awake = AProp Awake

motion :: [Tween] -> Attr msg
motion = AProp . Motion

linear, easing :: Curve
linear = Curve 0 0 1 1
easing = Curve 0.42 0 0.58 1

hug :: Attr msg
hug = AProp (Width Hugging)

limit, least :: Double -> Attr msg
limit = AProp . Limit
least = AProp . Least

uncropped :: Double -> Attr msg
uncropped = AProp . Uncropped

unclip, single :: Attr msg
unclip = AProp Unclip
single = atMost 1

atMost :: Int -> Attr msg
atMost = AProp . Lines

tint :: Color -> Attr msg
tint = AProp . Tint

filled :: Attr msg
filled = filledAt 0.5 1

filledAt :: Double -> Double -> Attr msg
filledAt across down = AProp (Crop (Covering across down))

land :: Double -> Double -> Attr msg
land lowest overhang = AProp (Crop (Grounded lowest overhang))

sweep :: Color -> Color -> Double -> Attr msg
sweep done rest fraction = AProp (Sweep done rest fraction)

fade :: Color -> Color -> Attr msg
fade from to = AProp (Fade from to)

keyed :: Text -> Attr msg
keyed = AKey

onTap :: msg -> Attr msg
onTap = AOn . OnTap

onTapAt :: (Contact -> msg) -> Attr msg
onTapAt = AOn . OnTapAt

onType :: (Text -> Int -> msg) -> Attr msg
onType = AOn . OnType

onSelect :: (Int -> Int -> msg) -> Attr msg
onSelect = AOn . OnSelect

onErase :: msg -> Attr msg
onErase = AOn . OnErase

onFollow :: (Int -> Playback -> msg) -> Attr msg
onFollow = AOn . OnFollow

onDrag :: (Int -> msg) -> Attr msg
onDrag = AOn . OnDrag

onPoint :: (Text -> msg) -> Attr msg
onPoint = AOn . OnPoint

settle :: View msg -> View msg
settle = go []
  where
    go context view =
      view
        { props = filter (not . placed) view.props <> context
        , children = zipWith (child view) [0 :: Int ..] view.children
        }
    child view index =
      go
        ( Within view.widget
            : [ Lead (gapOf view)
              | gapOf view > 0
              , index > 0 && view.widget `elem` [Column, Row, Supple] || view.widget == Flow
              ]
        )
    gapOf view = last (0 : [n | Gap n <- view.props])
    placed = \case
      Within _ -> True
      Lead _ -> True
      _ -> False
