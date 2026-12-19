module Lainbit.Mobile.Tokens
  ( bg
  , deep
  , panel
  , raised
  , line
  , foreground
  , muted
  , accent
  , lifted
  , liftedButton
  , liftedDetail
  , paper
  , darkInk
  , shade
  , rim
  , danger
  , bulletColor
  , mix
  , clear
  , faded
  , legible
  , Radii (..)
  , radius
  , circle
  , gutter
  , normalLeading
  , display
  , body
  , glyph
  , copyText
  , actionText
  , controlText
  , captionText
  , entryText
  , asideText
  , tinyText
  , headingText
  ) where

import Native.View

bg, deep, panel, raised, line, foreground, muted, accent :: Color
bg = Named "bg" 0xff14111a
deep = Named "deep" 0xff0e0c13
panel = Named "panel" 0xff1e1a27
raised = Named "raised" 0xff2a2535
line = Named "line" 0xff3a3448
foreground = Named "text" 0xfffbf7ef
muted = Named "muted" 0xffb7b0c4
accent = Named "accent" 0xffffd04f

lifted, liftedButton, liftedDetail :: Color
lifted = Named "lifted" 0xff221d33
liftedButton = Named "lifted-button" 0xff3a3159
liftedDetail = Named "lifted-detail" 0xffc4bcdc

paper, darkInk, shade, rim, danger, bulletColor :: Color
paper = rgb 0xfff8ea
darkInk = rgb 0x17141f
shade = rgb 0x08060c
rim = rgb 0x857d97
danger = rgb 0xff8468
bulletColor = rgb 0x6f6880

mix :: Color -> Color -> Double -> Color
mix a b share = Over (Faded share a) b

clear :: Color -> Color
clear = Faded 0

faded :: Color -> Double -> Color
faded = flip Faded

legible :: Color -> Color
legible = Over (Named "wash" 0x00000000)

data Radii = Radii
  { tag :: Double
  , menu :: Double
  , control :: Double
  , block :: Double
  , card :: Double
  , bar :: Double
  , sheet :: Double
  }

radius :: Radii
radius = Radii {tag = 6, menu = 10, control = 12, block = 14, card = 16, bar = 18, sheet = 26}

circle :: Double -> [Attr msg]
circle across = [width across, height across, corner (across / 2)]

gutter :: Double
gutter = 20

normalLeading :: Double
normalLeading = 1.55

display :: Double -> Double -> [Attr msg]
display weight points = [face "display" weight, size points]

body :: Double -> Double -> [Attr msg]
body weight points = [face "body" weight, size points, leading (points * normalLeading)]

glyph :: Double -> [Attr msg]
glyph points = [face "body" 400, size points]

copyText
  , actionText
  , controlText
  , captionText
  , entryText
  , asideText
  , tinyText
  , headingText
    :: [Attr msg]
copyText = body 400 16
actionText = body 600 16
controlText = body 600 15
captionText = body 600 14
entryText = body 500 15
asideText = body 400 15
tinyText = body 600 12
headingText = [leading 27.6, tracking (-0.025)] <> display 700 24
