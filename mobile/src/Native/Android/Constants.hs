module Native.Android.Constants
  ( vertical
  , horizontal
  , matchParent
  , wrapContent
  , noGravity
  , gravityLeading
  , gravityTrailing
  , gravityTop
  , gravityBottom
  , centerHorizontal
  , centerVertical
  , center
  , topLeading
  , topTrailing
  , simpleBreaks
  , balancedBreaks
  , wrapping
  , stretching
  , centering
  , unitDip
  , unitSp
  , platformTextSize
  , underlined
  , struckThrough
  , ownFocusFirst
  , boldStyle
  , italicStyle
  , proseInput
  , numberInput
  , exclusive
  , playOnce
  , playForever
  , restarting
  , reversing
  , oval
  , sweepGradient
  , granted
  , microphone
  , mpeg4
  , aac
  ) where

import Data.Int (Int32)

vertical, horizontal :: Int32
vertical = 1
horizontal = 0

matchParent, wrapContent :: Int32
matchParent = -1
wrapContent = -2

noGravity, gravityLeading, gravityTrailing, gravityTop, gravityBottom :: Int32
noGravity = -1
gravityLeading = 0x800003
gravityTrailing = 0x800005
gravityTop = 48
gravityBottom = 80

centerHorizontal, centerVertical, center, topLeading, topTrailing :: Int32
centerHorizontal = 1
centerVertical = 16
center = 17
topLeading = 0x800033
topTrailing = 0x800035

simpleBreaks, balancedBreaks :: Int32
simpleBreaks = 0
balancedBreaks = 2

wrapping, stretching, centering :: Int32
centering = 2
wrapping = 1
stretching = 4

unitDip, unitSp :: Int32
unitDip = 1
unitSp = 2

platformTextSize :: Float
platformTextSize = 14

underlined, struckThrough :: Int32
underlined = 8
struckThrough = 16

ownFocusFirst :: Int32
ownFocusFirst = 0x20000

boldStyle, italicStyle :: Int32
boldStyle = 1
italicStyle = 2

proseInput, numberInput :: Int32
proseInput = 0x0002c001
numberInput = 0x00000002

exclusive :: Int32
exclusive = 33

playOnce, playForever, restarting, reversing :: Int32
playOnce = 0
playForever = -1
restarting = 1
reversing = 2

oval, sweepGradient :: Int32
oval = 1
sweepGradient = 2

granted, microphone, mpeg4, aac :: Int32
granted = 0
microphone = 1
mpeg4 = 2
aac = 3
