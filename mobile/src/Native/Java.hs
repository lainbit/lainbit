{-# LANGUAGE DataKinds #-}
{-# LANGUAGE TypeFamilies #-}

module Native.Java where

import Data.Int (Int32, Int64)
import Data.Text (Text)
import Native.Jni

data Context
data Activity
data MainActivity
data Entry
data Player
data Figure
data WebView
data ValueCallback
data Resources
data DisplayMetrics
data AssetManager
data InputStream
data AssetFile
data MediaPlayer
data MediaRecorder
data PlaybackParams
data SeekBar
data ColorStateList
data OnSeekBarChangeListener
data Clipboard
data Clip
data Uri
data Intent
data Url
data View
data ViewGroup
data LinearLayout
data FrameLayout
data ScrollView
data HorizontalScrollView
data Flexbox
data TextView
data EditText
data ImageView
data LayoutParams
data MarginParams
data LinearParams
data FrameParams
data FlexParams
data Drawable
data GradientDrawable
data Bitmap
data BitmapFactory
data Matrix
data Typeface
data TypefaceBuilder
data Paint
data TextPaint
data FontMetrics
data ScaleType
data TruncateAt
data OutlineProvider
data OnClickListener
data OnLayoutChangeListener
data Runnable
data CharSequence
data SpannableBuilder
data ForegroundSpan
data BackgroundSpan
data TypefaceSpan
data SizeSpan
data StyleSpan
data StrikeSpan
data Animator
data ObjectAnimator
data Interpolator
data PathInterpolator

instance Java Context where className = "android/content/Context"
instance Java Activity where
  type Super Activity = Context
  className = "android/app/Activity"
instance Java MainActivity where
  type Super MainActivity = Activity
  type
    Interfaces MainActivity =
      '[OnClickListener, OnLayoutChangeListener, OnSeekBarChangeListener, Runnable]
  className = "lainbit/MainActivity"
instance Java Resources where className = "android/content/res/Resources"
instance Java DisplayMetrics where className = "android/util/DisplayMetrics"
instance Java AssetManager where className = "android/content/res/AssetManager"
instance Java InputStream where className = "java/io/InputStream"
instance Java AssetFile where className = "android/content/res/AssetFileDescriptor"
instance Java MediaPlayer where className = "android/media/MediaPlayer"
instance Java MediaRecorder where className = "android/media/MediaRecorder"
instance Java PlaybackParams where className = "android/media/PlaybackParams"
instance Java SeekBar where
  type Super SeekBar = View
  className = "android/widget/SeekBar"
instance Java ColorStateList where className = "android/content/res/ColorStateList"
instance Java OnSeekBarChangeListener where
  className = "android/widget/SeekBar$OnSeekBarChangeListener"
instance Java Clipboard where className = "android/content/ClipboardManager"
instance Java Clip where className = "android/content/ClipData"
instance Java Uri where className = "android/net/Uri"
instance Java Intent where className = "android/content/Intent"
instance Java Url where className = "java/net/URL"
instance Java View where className = "android/view/View"
instance Java ViewGroup where
  type Super ViewGroup = View
  className = "android/view/ViewGroup"
instance Java LinearLayout where
  type Super LinearLayout = ViewGroup
  className = "android/widget/LinearLayout"
instance Java FrameLayout where
  type Super FrameLayout = ViewGroup
  className = "android/widget/FrameLayout"
instance Java ScrollView where
  type Super ScrollView = FrameLayout
  className = "android/widget/ScrollView"
instance Java HorizontalScrollView where
  type Super HorizontalScrollView = FrameLayout
  className = "android/widget/HorizontalScrollView"
instance Java Flexbox where
  type Super Flexbox = ViewGroup
  className = "com/google/android/flexbox/FlexboxLayout"
instance Java TextView where
  type Super TextView = View
  className = "android/widget/TextView"
instance Java EditText where
  type Super EditText = TextView
  className = "android/widget/EditText"
instance Java Entry where
  type Super Entry = EditText
  className = "lainbit/MainActivity$Entry"
instance Java WebView where
  type Super WebView = ViewGroup
  className = "android/webkit/WebView"
instance Java Player where
  type Super Player = WebView
  className = "lainbit/Player"
instance Java Figure where
  type Super Figure = View
  className = "lainbit/Sculpture"
instance Java ValueCallback where className = "android/webkit/ValueCallback"
instance Java ImageView where
  type Super ImageView = View
  className = "android/widget/ImageView"
instance Java LayoutParams where className = "android/view/ViewGroup$LayoutParams"
instance Java MarginParams where
  type Super MarginParams = LayoutParams
  className = "android/view/ViewGroup$MarginLayoutParams"
instance Java LinearParams where
  type Super LinearParams = MarginParams
  className = "android/widget/LinearLayout$LayoutParams"
instance Java FrameParams where
  type Super FrameParams = MarginParams
  className = "android/widget/FrameLayout$LayoutParams"
instance Java FlexParams where
  type Super FlexParams = MarginParams
  className = "com/google/android/flexbox/FlexboxLayout$LayoutParams"
instance Java Drawable where className = "android/graphics/drawable/Drawable"
instance Java GradientDrawable where
  type Super GradientDrawable = Drawable
  className = "android/graphics/drawable/GradientDrawable"
instance Java Bitmap where className = "android/graphics/Bitmap"
instance Java BitmapFactory where className = "android/graphics/BitmapFactory"
instance Java Matrix where className = "android/graphics/Matrix"
instance Java Typeface where className = "android/graphics/Typeface"
instance Java TypefaceBuilder where className = "android/graphics/Typeface$Builder"
instance Java Paint where className = "android/graphics/Paint"
instance Java TextPaint where
  type Super TextPaint = Paint
  className = "android/text/TextPaint"
instance Java FontMetrics where className = "android/graphics/Paint$FontMetricsInt"
instance Java ScaleType where className = "android/widget/ImageView$ScaleType"
instance Java TruncateAt where className = "android/text/TextUtils$TruncateAt"
instance Java OutlineProvider where className = "android/view/ViewOutlineProvider"
instance Java OnClickListener where className = "android/view/View$OnClickListener"
instance Java OnLayoutChangeListener where className = "android/view/View$OnLayoutChangeListener"
instance Java Runnable where className = "java/lang/Runnable"
instance Java CharSequence where className = "java/lang/CharSequence"
instance Java SpannableBuilder where
  type Interfaces SpannableBuilder = '[CharSequence]
  className = "android/text/SpannableStringBuilder"
instance Java ForegroundSpan where className = "android/text/style/ForegroundColorSpan"
instance Java BackgroundSpan where className = "android/text/style/BackgroundColorSpan"
instance Java SizeSpan where className = "android/text/style/RelativeSizeSpan"
instance Java StyleSpan where className = "android/text/style/StyleSpan"
instance Java StrikeSpan where className = "android/text/style/StrikethroughSpan"
instance Java TypefaceSpan where className = "android/text/style/TypefaceSpan"
instance Java Animator where className = "android/animation/ValueAnimator"
instance Java ObjectAnimator where
  type Super ObjectAnimator = Animator
  className = "android/animation/ObjectAnimator"
instance Java Interpolator where className = "android/animation/TimeInterpolator"
instance Java PathInterpolator where
  type Interfaces PathInterpolator = '[Interpolator]
  className = "android/view/animation/PathInterpolator"

inContext :: New c (Ref Context -> Jni (Ref c))
inContext = New

getResources :: Method Context (Jni (Ref Resources))
getResources = Method "getResources"

getAssets :: Method Context (Jni (Ref AssetManager))
getAssets = Method "getAssets"

getDisplayMetrics :: Method Resources (Jni (Ref DisplayMetrics))
getDisplayMetrics = Method "getDisplayMetrics"

widthPixels, heightPixels :: Field DisplayMetrics Int32
widthPixels = Field "widthPixels"
heightPixels = Field "heightPixels"

density :: Field DisplayMetrics Float
density = Field "density"

startActivity :: Method Activity (Ref Intent -> Jni ())
startActivity = Method "startActivity"

setDaylight :: Method MainActivity (Bool -> Jni ())
setDaylight = Method "setDaylight"

pickPicture, takePicture :: Method MainActivity (Jni ())
pickPicture = Method "pickPicture"
takePicture = Method "takePicture"

saveFile :: Method MainActivity (Text -> Jni ())
saveFile = Method "saveFile"

chooseFile :: Method MainActivity (Jni ())
chooseFile = Method "chooseFile"

carry :: Method MainActivity (Text -> Text -> Jni Bool)
carry = Method "carry"

addReminder :: Method MainActivity (Text -> Text -> Int64 -> Jni Bool)
addReminder = Method "addReminder"

shrink :: Method MainActivity (Text -> Text -> Int32 -> Jni Bool)
shrink = Method "shrink"

askMicrophone :: Method MainActivity (Jni ())
askMicrophone = Method "askMicrophone"

checkSelfPermission :: Method Context (Text -> Jni Int32)
checkSelfPermission = Method "checkSelfPermission"

setContentView :: Method Activity (Ref View -> Jni ())
setContentView = Method "setContentView"

runOnUiThread :: Method Activity (Ref Runnable -> Jni ())
runOnUiThread = Method "runOnUiThread"

entry :: New Entry (Ref MainActivity -> Jni (Ref Entry))
entry = New

theater :: New Player (Ref MainActivity -> Jni (Ref Player))
theater = New

figure :: New Figure (Ref MainActivity -> Jni (Ref Figure))
figure = New

showScene :: Method Figure (Text -> Jni ())
showScene = Method "show"

loadPage :: Method WebView (Text -> Text -> Text -> Text -> Text -> Jni ())
loadPage = Method "loadDataWithBaseURL"

evaluate :: Method WebView (Text -> Ref ValueCallback -> Jni ())
evaluate = Method "evaluateJavascript"

destroyPage :: Method WebView (Jni ())
destroyPage = Method "destroy"

write :: Method Entry (Text -> Jni ())
write = Method "write"

edit :: Method Entry (Int32 -> Jni ())
edit = Method "edit"

openAsset :: Method AssetManager (Text -> Jni (Ref InputStream))
openAsset = Method "open"

openFile :: Method AssetManager (Text -> Jni (Ref AssetFile))
openFile = Method "openFd"

closeFile :: Method AssetFile (Jni ())
closeFile = Method "close"

mediaPlayer :: New MediaPlayer (Jni (Ref MediaPlayer))
mediaPlayer = New

setDataSource :: Method MediaPlayer (Ref AssetFile -> Jni ())
setDataSource = Method "setDataSource"

prepare :: Method MediaPlayer (Jni ())
prepare = Method "prepare"

startPlaying :: Method MediaPlayer (Jni ())
startPlaying = Method "start"

setDataPath :: Method MediaPlayer (Text -> Jni ())
setDataPath = Method "setDataSource"

pausePlaying :: Method MediaPlayer (Jni ())
pausePlaying = Method "pause"

isPlaying :: Method MediaPlayer (Jni Bool)
isPlaying = Method "isPlaying"

getCurrentPosition :: Method MediaPlayer (Jni Int32)
getCurrentPosition = Method "getCurrentPosition"

seekTo :: Method MediaPlayer (Int32 -> Jni ())
seekTo = Method "seekTo"

setPlaybackParams :: Method MediaPlayer (Ref PlaybackParams -> Jni ())
setPlaybackParams = Method "setPlaybackParams"

playbackParams :: New PlaybackParams (Jni (Ref PlaybackParams))
playbackParams = New

setSpeed :: Method PlaybackParams (Float -> Jni (Ref PlaybackParams))
setSpeed = Method "setSpeed"

mediaRecorder :: New MediaRecorder (Ref Context -> Jni (Ref MediaRecorder))
mediaRecorder = New

setAudioSource
  , setOutputFormat
  , setAudioEncoder
  , setAudioEncodingBitRate
  , setAudioSamplingRate
    :: Method MediaRecorder (Int32 -> Jni ())
setAudioSource = Method "setAudioSource"
setOutputFormat = Method "setOutputFormat"
setAudioEncoder = Method "setAudioEncoder"
setAudioEncodingBitRate = Method "setAudioEncodingBitRate"
setAudioSamplingRate = Method "setAudioSamplingRate"

setOutputFile :: Method MediaRecorder (Text -> Jni ())
setOutputFile = Method "setOutputFile"

prepareRecording, startRecording, stopRecording, releaseRecorder :: Method MediaRecorder (Jni ())
prepareRecording = Method "prepare"
startRecording = Method "start"
stopRecording = Method "stop"
releaseRecorder = Method "release"

setMax, setProgress :: Method SeekBar (Int32 -> Jni ())
setMax = Method "setMax"
setProgress = Method "setProgress"

setProgressTintList
  , setProgressBackgroundTintList
  , setThumbTintList
    :: Method SeekBar (Ref ColorStateList -> Jni ())
setProgressTintList = Method "setProgressTintList"
setProgressBackgroundTintList = Method "setProgressBackgroundTintList"
setThumbTintList = Method "setThumbTintList"

setOnSeekBarChangeListener :: Method SeekBar (Ref OnSeekBarChangeListener -> Jni ())
setOnSeekBarChangeListener = Method "setOnSeekBarChangeListener"

colorStateList :: Static ColorStateList (Int32 -> Jni (Ref ColorStateList))
colorStateList = Static "valueOf"

setKeepScreenOn :: Method View (Bool -> Jni ())
setKeepScreenOn = Method "setKeepScreenOn"

release :: Method MediaPlayer (Jni ())
release = Method "release"

getSystemService :: Method Context (Text -> Jni (Ref Object))
getSystemService = Method "getSystemService"

newPlainText :: Static Clip (Chars -> Chars -> Jni (Ref Clip))
newPlainText = Static "newPlainText"

setPrimaryClip :: Method Clipboard (Ref Clip -> Jni ())
setPrimaryClip = Method "setPrimaryClip"

postDelayed :: Method View (Ref Runnable -> Int64 -> Jni Bool)
postDelayed = Method "postDelayed"

setMinimumHeight :: Method View (Int32 -> Jni ())
setMinimumHeight = Method "setMinimumHeight"

readAllBytes :: Method InputStream (Jni (Ref ByteArray))
readAllBytes = Method "readAllBytes"

closeStream :: Method InputStream (Jni ())
closeStream = Method "close"

parse :: Static Uri (Text -> Jni (Ref Uri))
parse = Static "parse"

intent :: New Intent (Text -> Ref Uri -> Jni (Ref Intent))
intent = New

url :: New Url (Text -> Jni (Ref Url))
url = New

openStream :: Method Url (Jni (Ref InputStream))
openStream = Method "openStream"

decodeStream :: Static BitmapFactory (Ref InputStream -> Jni (Ref Bitmap))
decodeStream = Static "decodeStream"

setBitmapDensity :: Method Bitmap (Int32 -> Jni ())
setBitmapDensity = Method "setDensity"

setId :: Method View (Int32 -> Jni ())
setId = Method "setId"

setPadding :: Method View (Int32 -> Int32 -> Int32 -> Int32 -> Jni ())
setPadding = Method "setPadding"

setRotation :: Method View (Float -> Jni ())
setRotation = Method "setRotation"

setAlpha :: Method View (Float -> Jni ())
setAlpha = Method "setAlpha"

setBackground :: Method View (Ref Drawable -> Jni ())
setBackground = Method "setBackground"

setClipToOutline :: Method View (Bool -> Jni ())
setClipToOutline = Method "setClipToOutline"

setOutlineProvider :: Method View (Ref OutlineProvider -> Jni ())
setOutlineProvider = Method "setOutlineProvider"

setVerticalScrollBarEnabled :: Method View (Bool -> Jni ())
setVerticalScrollBarEnabled = Method "setVerticalScrollBarEnabled"

setHorizontalScrollBarEnabled :: Method View (Bool -> Jni ())
setHorizontalScrollBarEnabled = Method "setHorizontalScrollBarEnabled"

setOnClickListener :: Method View (Ref OnClickListener -> Jni ())
setOnClickListener = Method "setOnClickListener"

setClickable :: Method View (Bool -> Jni ())
setClickable = Method "setClickable"

setFocusable :: Method View (Bool -> Jni ())
setFocusable = Method "setFocusable"

setFocusableInTouchMode :: Method View (Bool -> Jni ())
setFocusableInTouchMode = Method "setFocusableInTouchMode"

setDefaultFocusHighlightEnabled :: Method View (Bool -> Jni ())
setDefaultFocusHighlightEnabled = Method "setDefaultFocusHighlightEnabled"

setDescendantFocusability :: Method ViewGroup (Int32 -> Jni ())
setDescendantFocusability = Method "setDescendantFocusability"

requestFocus :: Method View (Jni Bool)
requestFocus = Method "requestFocus"

addOnLayoutChangeListener :: Method View (Ref OnLayoutChangeListener -> Jni ())
addOnLayoutChangeListener = Method "addOnLayoutChangeListener"

removeOnLayoutChangeListener :: Method View (Ref OnLayoutChangeListener -> Jni ())
removeOnLayoutChangeListener = Method "removeOnLayoutChangeListener"

setLayoutParams :: Method View (Ref LayoutParams -> Jni ())
setLayoutParams = Method "setLayoutParams"

setClipChildren :: Method ViewGroup (Bool -> Jni ())
setClipChildren = Method "setClipChildren"

setClipToPadding :: Method ViewGroup (Bool -> Jni ())
setClipToPadding = Method "setClipToPadding"

addView :: Method ViewGroup (Ref View -> Int32 -> Ref LayoutParams -> Jni ())
addView = Method "addView"

removeView :: Method ViewGroup (Ref View -> Jni ())
removeView = Method "removeView"

setOrientation :: Method LinearLayout (Int32 -> Jni ())
setOrientation = Method "setOrientation"

linearGravity :: Method LinearLayout (Int32 -> Jni ())
linearGravity = Method "setGravity"

setFillViewport :: Method ScrollView (Bool -> Jni ())
setFillViewport = Method "setFillViewport"

setFlexWrap :: Method Flexbox (Int32 -> Jni ())
setFlexWrap = Method "setFlexWrap"

setAlignItems :: Method Flexbox (Int32 -> Jni ())
setAlignItems = Method "setAlignItems"

setIncludeFontPadding :: Method TextView (Bool -> Jni ())
setIncludeFontPadding = Method "setIncludeFontPadding"

textGravity :: Method TextView (Int32 -> Jni ())
textGravity = Method "setGravity"

setBreakStrategy :: Method TextView (Int32 -> Jni ())
setBreakStrategy = Method "setBreakStrategy"

setHyphenationFrequency :: Method TextView (Int32 -> Jni ())
setHyphenationFrequency = Method "setHyphenationFrequency"

setTypeface :: Method TextView (Ref Typeface -> Jni ())
setTypeface = Method "setTypeface"

setTypefaceStyle :: Method TextView (Ref Typeface -> Int32 -> Jni ())
setTypefaceStyle = Method "setTypeface"

getTypeface :: Method TextView (Jni (Ref Typeface))
getTypeface = Method "getTypeface"

setText :: Method TextView (Chars -> Jni ())
setText = Method "setText"

setStyledText :: Method TextView (Ref CharSequence -> Jni ())
setStyledText = Method "setText"

setTextCursorDrawable :: Method TextView (Ref Drawable -> Jni ())
setTextCursorDrawable = Method "setTextCursorDrawable"

setInputType :: Method TextView (Int32 -> Jni ())
setInputType = Method "setInputType"

setHint :: Method TextView (Chars -> Jni ())
setHint = Method "setHint"

setTextSize :: Method TextView (Int32 -> Float -> Jni ())
setTextSize = Method "setTextSize"

setLetterSpacing :: Method TextView (Float -> Jni ())
setLetterSpacing = Method "setLetterSpacing"

textMaxWidth :: Method TextView (Int32 -> Jni ())
textMaxWidth = Method "setMaxWidth"

setTextColor :: Method TextView (Int32 -> Jni ())
setTextColor = Method "setTextColor"

setHintTextColor :: Method TextView (Int32 -> Jni ())
setHintTextColor = Method "setHintTextColor"

setMaxLines :: Method TextView (Int32 -> Jni ())
setMaxLines = Method "setMaxLines"

setEllipsize :: Method TextView (Ref TruncateAt -> Jni ())
setEllipsize = Method "setEllipsize"

getPaintFlags :: Method TextView (Jni Int32)
getPaintFlags = Method "getPaintFlags"

setPaintFlags :: Method TextView (Int32 -> Jni ())
setPaintFlags = Method "setPaintFlags"

setLineSpacing :: Method TextView (Float -> Float -> Jni ())
setLineSpacing = Method "setLineSpacing"

setLineHeight :: Method TextView (Int32 -> Jni ())
setLineHeight = Method "setLineHeight"

getPaint :: Method TextView (Jni (Ref TextPaint))
getPaint = Method "getPaint"

spannable :: New SpannableBuilder (Jni (Ref SpannableBuilder))
spannable = New

append :: Method SpannableBuilder (Chars -> Jni (Ref SpannableBuilder))
append = Method "append"

spannedLength :: Method SpannableBuilder (Jni Int32)
spannedLength = Method "length"

setSpan :: Method SpannableBuilder (Ref Object -> Int32 -> Int32 -> Int32 -> Jni ())
setSpan = Method "setSpan"

foregroundSpan :: New ForegroundSpan (Int32 -> Jni (Ref ForegroundSpan))
foregroundSpan = New

backgroundSpan :: New BackgroundSpan (Int32 -> Jni (Ref BackgroundSpan))
backgroundSpan = New

typefaceSpan :: New TypefaceSpan (Ref Typeface -> Jni (Ref TypefaceSpan))
typefaceSpan = New

sizeSpan :: New SizeSpan (Float -> Jni (Ref SizeSpan))
sizeSpan = New

styleSpan :: New StyleSpan (Int32 -> Jni (Ref StyleSpan))
styleSpan = New

strikeSpan :: New StrikeSpan (Jni (Ref StrikeSpan))
strikeSpan = New

animating
  :: Static ObjectAnimator (Ref Object -> Text -> Ref FloatArray -> Jni (Ref ObjectAnimator))
animating = Static "ofFloat"

setDuration :: Method ObjectAnimator (Int64 -> Jni (Ref ObjectAnimator))
setDuration = Method "setDuration"

setRepeatCount :: Method Animator (Int32 -> Jni ())
setRepeatCount = Method "setRepeatCount"

setRepeatMode :: Method Animator (Int32 -> Jni ())
setRepeatMode = Method "setRepeatMode"

setCurrentPlayTime :: Method Animator (Int64 -> Jni ())
setCurrentPlayTime = Method "setCurrentPlayTime"

setInterpolator :: Method Animator (Ref Interpolator -> Jni ())
setInterpolator = Method "setInterpolator"

startAnimator :: Method Animator (Jni ())
startAnimator = Method "start"

cancelAnimator :: Method Animator (Jni ())
cancelAnimator = Method "cancel"

pathInterpolator
  :: New PathInterpolator (Float -> Float -> Float -> Float -> Jni (Ref PathInterpolator))
pathInterpolator = New

getFontMetricsInt :: Method Paint (Ref FontMetrics -> Jni Int32)
getFontMetricsInt = Method "getFontMetricsInt"

setScaleType :: Method ImageView (Ref ScaleType -> Jni ())
setScaleType = Method "setScaleType"

setImageBitmap :: Method ImageView (Ref Bitmap -> Jni ())
setImageBitmap = Method "setImageBitmap"

setImageDrawable :: Method ImageView (Ref Drawable -> Jni ())
setImageDrawable = Method "setImageDrawable"

setColorFilter :: Method ImageView (Int32 -> Jni ())
setColorFilter = Method "setColorFilter"

clearColorFilter :: Method ImageView (Jni ())
clearColorFilter = Method "clearColorFilter"

setAdjustViewBounds :: Method ImageView (Bool -> Jni ())
setAdjustViewBounds = Method "setAdjustViewBounds"

imageMaxWidth :: Method ImageView (Int32 -> Jni ())
imageMaxWidth = Method "setMaxWidth"

imageMaxHeight :: Method ImageView (Int32 -> Jni ())
imageMaxHeight = Method "setMaxHeight"

getDrawable :: Method ImageView (Jni (Ref Drawable))
getDrawable = Method "getDrawable"

setImageMatrix :: Method ImageView (Ref Matrix -> Jni ())
setImageMatrix = Method "setImageMatrix"

getIntrinsicWidth :: Method Drawable (Jni Int32)
getIntrinsicWidth = Method "getIntrinsicWidth"

getIntrinsicHeight :: Method Drawable (Jni Int32)
getIntrinsicHeight = Method "getIntrinsicHeight"

gradient :: New GradientDrawable (Jni (Ref GradientDrawable))
gradient = New

setShape :: Method GradientDrawable (Int32 -> Jni ())
setShape = Method "setShape"

setGradientType :: Method GradientDrawable (Int32 -> Jni ())
setGradientType = Method "setGradientType"

setColors :: Method GradientDrawable (Ref IntArray -> Ref FloatArray -> Jni ())
setColors = Method "setColors"

setEvenColors :: Method GradientDrawable (Ref IntArray -> Jni ())
setEvenColors = Method "setColors"

setColor :: Method GradientDrawable (Int32 -> Jni ())
setColor = Method "setColor"

setCornerRadius :: Method GradientDrawable (Float -> Jni ())
setCornerRadius = Method "setCornerRadius"

setSize :: Method GradientDrawable (Int32 -> Int32 -> Jni ())
setSize = Method "setSize"

setStroke :: Method GradientDrawable (Int32 -> Int32 -> Jni ())
setStroke = Method "setStroke"

setDashes :: Method GradientDrawable (Int32 -> Int32 -> Float -> Float -> Jni ())
setDashes = Method "setStroke"

matrix :: New Matrix (Jni (Ref Matrix))
matrix = New

setScale :: Method Matrix (Float -> Float -> Jni ())
setScale = Method "setScale"

postTranslate :: Method Matrix (Float -> Float -> Jni Bool)
postTranslate = Method "postTranslate"

typefaceBuilder :: New TypefaceBuilder (Ref AssetManager -> Text -> Jni (Ref TypefaceBuilder))
typefaceBuilder = New

setFontVariationSettings :: Method TypefaceBuilder (Text -> Jni (Ref TypefaceBuilder))
setFontVariationSettings = Method "setFontVariationSettings"

build :: Method TypefaceBuilder (Jni (Ref Typeface))
build = Method "build"

defaultTypeface :: Constant Typeface Typeface
defaultTypeface = Constant "DEFAULT"

linearParams :: New LinearParams (Int32 -> Int32 -> Float -> Jni (Ref LinearParams))
linearParams = New

linearParamsGravity :: Field LinearParams Int32
linearParamsGravity = Field "gravity"

frameParams :: New FrameParams (Int32 -> Int32 -> Int32 -> Jni (Ref FrameParams))
frameParams = New

flexParams :: New FlexParams (Int32 -> Int32 -> Jni (Ref FlexParams))
flexParams = New

setFlexGrow :: Method FlexParams (Float -> Jni ())
setFlexGrow = Method "setFlexGrow"

setFlexShrink :: Method FlexParams (Float -> Jni ())
setFlexShrink = Method "setFlexShrink"

marginParams :: New MarginParams (Int32 -> Int32 -> Jni (Ref MarginParams))
marginParams = New

setMargins :: Method MarginParams (Int32 -> Int32 -> Int32 -> Int32 -> Jni ())
setMargins = Method "setMargins"

centerCrop, fitCenter, matrixScale :: Constant ScaleType ScaleType
centerCrop = Constant "CENTER_CROP"
fitCenter = Constant "FIT_CENTER"
matrixScale = Constant "MATRIX"

ellipsisAtEnd :: Constant TruncateAt TruncateAt
ellipsisAtEnd = Constant "END"

boundsOutline :: Constant OutlineProvider OutlineProvider
boundsOutline = Constant "BOUNDS"
