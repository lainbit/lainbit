module Native.Android.Attributes
  ( assign
  , unassign
  ) where

import Control.Monad (void, when)
import Data.Bits (complement, (.&.), (.|.))
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding (decodeUtf8)
import Native.Android.Constants
import Native.Android.Layout
import Native.Android.Lettering
import Native.Android.Motion
import Native.Android.Nodes
import Native.Android.Paint
import Native.Android.Picture
import Native.Android.Scene (sceneOf)
import Native.Android.State
import Native.Java
import Native.Jni (Chars (..), Jni, call, constant, new, nil, static, upcast)
import Native.View (Color (..), Prop (..), PropKey (..), Widget (..), rgb)

assign :: Stage -> Prop -> Live -> Jni ()
assign stage prop live = case prop of
  Text content
    | live.kind == Field -> call (entryOf live) write content
    | isText live -> call (label live) setText (Chars content)
  Runs runs | isText live -> styled stage runs live
  Hint content | isText live -> call (label live) setHint (Chars content)
  Face family weight | isText live -> do
    typefaceOf stage family weight >>= call (label live) setTypeface
    inset stage live
  Size points | isText live -> do
    call (label live) setTextSize unitDip (realToFrac points)
    inset stage live
  Bold | isText live -> do
    current <- call (label live) getTypeface
    call (label live) setTypefaceStyle current boldStyle
  Ink color | live.kind == Slider -> tinted color >>= call (seekBar live) setProgressBackgroundTintList
  Ink color | isText live -> do
    call (label live) setTextColor (channels color)
    call (label live) setHintTextColor (channels (Faded 0.6 color))
  Tint color
    | live.kind == Image -> call (imageView live) setColorFilter (channels color)
    | live.kind == Slider -> do
        shade <- tinted color
        call (seekBar live) setProgressTintList shade
        call (seekBar live) setThumbTintList shade
    | live.kind == Field -> do
        bar <- new gradient
        call bar setColor (channels color)
        call bar setSize (pixels stage 2) (-1)
        call (label live) setTextCursorDrawable (upcast bar)
  Leading points | isText live -> change (\l -> l {leading = points}) >>= inset stage
  Tracking share | isText live -> call (label live) setLetterSpacing (realToFrac share)
  Underline | isText live -> changeFlags (.|. underlined) live
  Struck | isText live -> changeFlags (.|. struckThrough) live
  Lines most | isText live -> do
    call (label live) setMaxLines (fromIntegral most)
    constant ellipsisAtEnd >>= call (label live) setEllipsize
  Least points -> do
    call live.view setMinimumHeight (pixels stage points)
    when (live.kind == Field) $ call (label live) textGravity topLeading
  Limit points | isText live -> call (label live) textMaxWidth (pixels stage points)
  Balance | isText live -> call (label live) setBreakStrategy balancedBreaks
  Trailing | isText live -> call (label live) textGravity topTrailing
  Centered
    | isText live -> call (label live) textGravity center
    | live.kind `elem` [Column, Row] -> call (linear live) linearGravity center
  Numeric | live.kind == Field -> call (entryOf live) setInputType numberInput
  Caret offset revision | live.kind == Field && live.caretRevision /= Just revision -> do
    void (change (\l -> l {caretRevision = Just revision}))
    call (entryOf live) edit (fromIntegral offset)
  Source keeping source | live.kind == Image -> display stage keeping source live
  Contain | live.kind == Image -> fitting (imageView live) fitCenter
  Uncropped highest | live.kind == Image -> do
    call (imageView live) setAdjustViewBounds True
    call (imageView live) imageMaxHeight (pixels stage highest)
    fitting (imageView live) fitCenter
  Crop framing | live.kind == Image -> do
    shown <- change (\l -> l {crop = Just framing})
    call (imageView live) setAdjustViewBounds True
    fitting (imageView live) matrixScale
    bounded live.view
    call (imageView live) imageMaxWidth 1
    call (imageView live) imageMaxHeight 1
    call live.view addOnLayoutChangeListener (upcast stage.activity)
    frameImage stage shown
  Fill color -> change (\l -> l {fill = channels color}) >>= paint stage
  Corner points -> change (\l -> l {corner = points}) >>= paint stage
  Stroke thickness color ->
    change (\l -> l {stroke = if thickness > 0 then Just (Edge thickness color False) else Nothing})
      >>= paint stage
  Dashed thickness color -> change (\l -> l {stroke = Just (Edge thickness color True)}) >>= paint stage
  Sweep done rest fraction -> change (\l -> l {sweep = Just (done, rest, fraction)}) >>= paint stage
  Fade from to -> change (\l -> l {fade = Just (from, to)}) >>= paint stage
  Pad above right below left -> change (\l -> l {padding = Edges above right below left}) >>= inset stage
  Margin above right below left -> change (\l -> l {margin = Edges above right below left}) >>= place stage
  Width extent -> change (\l -> l {wide = Just extent}) >>= place stage
  Height extent -> change (\l -> l {high = Just extent}) >>= place stage
  Grow share -> change (\l -> l {grow = share}) >>= place stage
  Shrink -> change (\l -> l {shrinks = True}) >>= place stage
  Lead points -> change (\l -> l {lead = points}) >>= place stage
  Within parent -> change (\l -> l {within = Just parent}) >>= place stage
  Place across down -> change (\l -> l {spot = Just (across, down)}) >>= place stage
  Alpha share -> call live.view setAlpha (realToFrac share)
  Turned degrees -> call live.view setRotation (realToFrac degrees)
  Motion tweens -> animate stage tweens live
  Reveal -> change (\l -> l {revealing = True}) >>= reveal
  Unclip | isGroup live -> do
    call (group live) setClipChildren False
    call (group live) setClipToPadding False
  Level position total | live.kind == Slider -> do
    call (seekBar live) setMax (fromIntegral total)
    call (seekBar live) setProgress (fromIntegral position)
  Display exhibit | live.kind == Sculpture -> call (figureOf live) showScene (sceneOf exhibit)
  Awake -> call live.view setKeepScreenOn True
  Daylight -> call stage.activity setDaylight True
  Film video start | live.kind == Player -> do
    page <- decodeUtf8 <$> readAsset stage "player.html"
    call (webView live) loadPage (premiere video start) page "text/html" "utf-8" ""
  _ -> pure ()
  where
    change = update stage live
    tinted = static colorStateList . channels

premiere :: Text -> Int -> Text
premiere video start = "https://bit.lain.app/?video=" <> video <> "&start=" <> T.pack (show start)

unassign :: Stage -> PropKey -> Live -> Jni ()
unassign stage key live = case key of
  KText -> assign stage (Text "") live
  KRuns -> assign stage (Text "") live
  KHint -> assign stage (Hint "") live
  KFace | isText live -> plainFace
  KBold | isText live -> plainFace
  KSize | isText live -> call (label live) setTextSize unitSp platformTextSize
  KInk | isText live -> call (label live) setTextColor (channels (rgb 0x000000))
  KTint | live.kind == Image -> call (imageView live) clearColorFilter
  KLeading | isText live -> do
    call (label live) setLineSpacing 0 1
    change (\l -> l {leading = 0}) >>= inset stage
  KTracking | isText live -> call (label live) setLetterSpacing 0
  KUnderline | isText live -> changeFlags (.&. complement underlined) live
  KStruck | isText live -> changeFlags (.&. complement struckThrough) live
  KLines | isText live -> do
    call (label live) setMaxLines maxBound
    call (label live) setEllipsize nil
  KLeast -> call live.view setMinimumHeight 0
  KLimit | isText live -> call (label live) textMaxWidth maxBound
  KBalance | isText live -> call (label live) setBreakStrategy simpleBreaks
  KTrailing | isText live -> call (label live) textGravity topLeading
  KNumeric | live.kind == Field -> call (entryOf live) setInputType proseInput
  KCentered -> case live.kind of
    Button -> call (label live) textGravity center
    Row -> call (linear live) linearGravity centerVertical
    Column -> call (linear live) linearGravity topLeading
    _ -> when (isText live) $ call (label live) textGravity topLeading
  KSource | live.kind == Image -> hide stage live
  KContain | live.kind == Image -> fitting (imageView live) centerCrop
  KUncropped | live.kind == Image -> do
    call (imageView live) setAdjustViewBounds False
    call (imageView live) imageMaxHeight maxBound
    fitting (imageView live) centerCrop
  KCrop | live.kind == Image -> do
    void (change (\l -> l {crop = Nothing}))
    call live.view removeOnLayoutChangeListener (upcast stage.activity)
    fitting (imageView live) centerCrop
  KFill -> change (\l -> l {fill = 0}) >>= paint stage
  KCorner -> change (\l -> l {corner = 0}) >>= paint stage
  KStroke -> change (\l -> l {stroke = Nothing}) >>= paint stage
  KSweep -> change (\l -> l {sweep = Nothing}) >>= paint stage
  KFade -> change (\l -> l {fade = Nothing}) >>= paint stage
  KPad -> change (\l -> l {padding = Edges 0 0 0 0}) >>= inset stage
  KMargin -> change (\l -> l {margin = Edges 0 0 0 0}) >>= place stage
  KWidth -> change (\l -> l {wide = Nothing}) >>= place stage
  KHeight -> change (\l -> l {high = Nothing}) >>= place stage
  KGrow -> change (\l -> l {grow = 0}) >>= place stage
  KShrink -> change (\l -> l {shrinks = False}) >>= place stage
  KLead -> change (\l -> l {lead = 0}) >>= place stage
  KWithin -> change (\l -> l {within = Nothing}) >>= place stage
  KPlace -> change (\l -> l {spot = Nothing}) >>= place stage
  KAlpha -> call live.view setAlpha 1
  KTurned -> call live.view setRotation 0
  KMotion -> do
    cancelMotions live
    void (change (\l -> l {motions = []}))
  KReveal -> do
    void (change (\l -> l {revealing = False}))
    call live.view setFocusableInTouchMode False
    call live.view setFocusable False
  KAwake -> call live.view setKeepScreenOn False
  KDaylight -> call stage.activity setDaylight False
  _ -> pure ()
  where
    change = update stage live
    plainFace = constant defaultTypeface >>= call (label live) setTypeface
