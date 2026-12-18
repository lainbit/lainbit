module Lainbit.View.Icon
  ( check
  , whatsApp
  , mic
  , screen
  , record
  , image
  , camera
  , microphone
  , branches
  , search
  , flame
  , bold
  , italic
  , strike
  , text
  , title
  , subtitle
  , heading
  , highlight
  , table
  , callout
  , swap
  , paint
  , contents
  , bearLost
  , bearUnsure
  , bearCalm
  , bearHappy
  , rowAdd
  , rowDrop
  , columnAdd
  , columnDrop
  , list
  , numbers
  , quote
  , divider
  , blank
  , choices
  , page
  , day
  , block
  , code
  , task
  , card
  , flashcard
  , caret
  , formula
  , link
  , unlink
  , outdent
  , indent
  , undo
  , redo
  , close
  , chevron
  , triangle
  , panel
  , plus
  , pencil
  , more
  , grip
  , sliders
  , copy
  , trash
  , up
  , down
  , pin
  , play
  , stop
  , skip
  , thumbDown
  , pause
  , back
  , heart
  , arrow
  , folder
  ) where

import Data.Functor (map)
import Data.Semigroup ((<>))
import React.Basic (JSX)
import React.Basic.DOM.SVG as SVG

pencil :: JSX
pencil = icon [ "M4 20l1-5L16 4l4 4L9 19z", "M13.5 6.5l4 4" ]

more :: JSX
more = icon [ "M5 11.1a.9.9 0 110 1.800.9.9 0 010-1.800z", "M12 11.1a.9.9 0 110 1.800.9.9 0 010-1.800z", "M19 11.1a.9.9 0 110 1.800.9.9 0 010-1.800z" ]

check :: JSX
check = icon [ "M5 12.5l4.5 4.5L19 7.5" ]

search :: JSX
search = icon [ "M11 4a7 7 0 100 14 7 7 0 000-14z", "M16 16l5 5" ]

flame :: JSX
flame = icon [ "M12 3c1 4 6 6 6 11a6 6 0 01-12 0c0-2 1-4 2.5-5 0 2 1 3 2 3 1.5-2 .5-6 1.5-9z" ]

bold :: JSX
bold = icon [ "M7 5h6a3.5 3.5 0 010 7H7z", "M7 12h7a3.5 3.5 0 010 7H7z" ]

code :: JSX
code = icon [ "M8 7l-5 5 5 5", "M16 7l5 5-5 5" ]

task :: JSX
task = icon [ "M6.500 4h11a2.500 2.500 0 012.500 2.500v11a2.500 2.500 0 01-2.500 2.500h-11A2.500 2.500 0 014 17.500v-11A2.500 2.500 0 016.500 4z", "M8.500 12.200l2.500 2.500 4.700-5.200" ]

card :: JSX
card = icon [ "M6 8.500h7.500a2 2 0 012 2V18a2 2 0 01-2 2H6a2 2 0 01-2-2v-7.500a2 2 0 012-2z", "M8.500 5.200A2 2 0 0110.300 4H18a2 2 0 012 2v7.700a2 2 0 01-1.200 1.800" ]

flashcard :: JSX
flashcard = SVG.svg
  { className: "icon card-art"
  , viewBox: "0 0 24 24"
  , children:
      [ SVG.rect { className: "back", x: "9", y: "2.500", width: "11", height: "14.500", rx: "2.600", transform: "rotate(14 14.500 9.750)" }
      , SVG.g
          { transform: "rotate(-7 10 14)"
          , children:
              [ SVG.rect { className: "front", x: "4", y: "6.500", width: "12", height: "15", rx: "2.600" }
              , SVG.path { className: "line", d: "M7.200 11h5.600" }
              , SVG.path { className: "line is-short", d: "M7.200 14.300h3.400" }
              , SVG.path { className: "spark", d: "M12.600 17.200l.5 1.100 1.100.5-1.100.5-.5 1.100-.5-1.100-1.100-.5 1.100-.5z" }
              ]
          }
      ]
  }

formula :: JSX
formula = icon [ "M17 5H7l6 7-6 7h10" ]

unlink :: JSX
unlink = icon [ "M10 14a4 4 0 006 0l3-3a4 4 0 00-6-6l-1 1", "M14 10a4 4 0 00-6 0l-3 3a4 4 0 006 6l1-1", "M4 4l16 16" ]

link :: JSX
link = icon [ "M10 14a4 4 0 006 0l3-3a4 4 0 00-6-6l-1 1", "M14 10a4 4 0 00-6 0l-3 3a4 4 0 006 6l1-1" ]

outdent :: JSX
outdent = icon [ "M4 5h16", "M11 12h9", "M4 19h16", "M7 9l-3 3 3 3" ]

indent :: JSX
indent = icon [ "M4 5h16", "M11 12h9", "M4 19h16", "M4 9l3 3-3 3" ]

italic :: JSX
italic = icon [ "M10 5h7", "M7 19h7", "M14 5l-4 14" ]

strike :: JSX
strike = icon [ "M4 12h16", "M16 7a4 3 0 00-4-2c-3 0-4.500 1.500-4.500 3.500", "M8 17a4 3 0 004 2c3 0 4.500-1.500 4.500-3.500" ]

text :: JSX
text = icon [ "M5 7V5h14v2", "M12 5v14", "M9 19h6" ]

title :: JSX
title = icon [ "M5.300 6v12", "M12.300 6v12", "M5.300 12h7", "M16.800 12.500l2-1.500V18" ]

subtitle :: JSX
subtitle = icon [ "M5 6v12", "M12 6v12", "M5 12h7", "M16 13a1.700 1.700 0 013.200.6c0 1.600-3.200 2.300-3.200 4.400h3.400" ]

list :: JSX
list = icon [ "M5 5.1a.9.9 0 110 1.800.9.9 0 010-1.800z", "M5 11.1a.9.9 0 110 1.800.9.9 0 010-1.800z", "M5 17.1a.9.9 0 110 1.800.9.9 0 010-1.800z", "M10 6h10", "M10 12h10", "M10 18h10" ]

numbers :: JSX
numbers = icon [ "M4 5.500L5.800 4.500V10", "M4 15.200a1.600 1.600 0 113 .8L4 19.500h3.200", "M11.500 7H20", "M11.500 17H20" ]

quote :: JSX
quote = icon [ "M5 5v14", "M10 8h9", "M10 12h9", "M10 16h5" ]

divider :: JSX
divider = icon [ "M4 12h16" ]

blank :: JSX
blank = icon [ "M8 7H6a2.500 2.500 0 00-2.500 2.500v5A2.500 2.500 0 006 17h2", "M16 7h2a2.500 2.500 0 012.500 2.500v5A2.500 2.500 0 0118 17h-2", "M9.5 11.1a.9.9 0 110 1.800.9.9 0 010-1.800z", "M14.5 11.1a.9.9 0 110 1.800.9.9 0 010-1.800z" ]

choices :: JSX
choices = icon [ "M6.500 4.500a2.500 2.500 0 100 5 2.500 2.500 0 000-5z", "M4 17l2 2 3.500-4", "M13 7h7", "M13 17h7" ]

page :: JSX
page = icon [ "M13.500 3.500H8A2.500 2.500 0 005.500 6v12A2.500 2.500 0 008 20.500h8a2.500 2.500 0 002.500-2.500V8.500z", "M13.500 3.500v5h5" ]

day :: JSX
day = icon [ "M6.500 5.500h11A2.500 2.500 0 0120 8v9.500a2.500 2.500 0 01-2.500 2.500h-11A2.500 2.500 0 014 17.500V8a2.500 2.500 0 012.500-2.500z", "M4 11h16", "M8.500 3v4", "M15.500 3v4" ]

block :: JSX
block = icon [ "M6 5h12a2.500 2.500 0 012.500 2.500v9A2.500 2.500 0 0118 19H6a2.500 2.500 0 01-2.500-2.500v-9A2.500 2.500 0 016 5z", "M7.500 9.500L10 12l-2.500 2.500", "M13 14.500h3.500" ]

undo :: JSX
undo = icon [ "M8 5L4 9l4 4", "M4 9h10a5 5 0 010 10h-4" ]

redo :: JSX
redo = icon [ "M16 5l4 4-4 4", "M20 9H10a5 5 0 000 10h4" ]

grip :: JSX
grip = icon [ "M9 5.1a.9.9 0 110 1.800.9.9 0 010-1.800z", "M15 5.1a.9.9 0 110 1.800.9.9 0 010-1.800z", "M9 11.1a.9.9 0 110 1.800.9.9 0 010-1.800z", "M15 11.1a.9.9 0 110 1.800.9.9 0 010-1.800z", "M9 17.1a.9.9 0 110 1.800.9.9 0 010-1.800z", "M15 17.1a.9.9 0 110 1.800.9.9 0 010-1.800z" ]

sliders :: JSX
sliders = icon [ "M4 8h7", "M16 8h4", "M13.500 5.500a2.500 2.500 0 100 5 2.500 2.500 0 000-5z", "M4 16h2", "M11 16h9", "M8.500 13.500a2.500 2.500 0 100 5 2.500 2.500 0 000-5z" ]

copy :: JSX
copy = icon [ "M11 9h7a2 2 0 012 2v7a2 2 0 01-2 2h-7a2 2 0 01-2-2v-7a2 2 0 012-2z", "M5.500 15A2 2 0 014 13V6a2 2 0 012-2h7a2 2 0 012 1.500" ]

trash :: JSX
trash = icon [ "M4 7h16", "M9 7V5.500A1.500 1.500 0 0110.500 4h3A1.500 1.500 0 0115 5.500V7", "M6 7l.8 11a2 2 0 002 2h6.400a2 2 0 002-2L18 7" ]

up :: JSX
up = icon [ "M12 19V5", "M6 11l6-6 6 6" ]

down :: JSX
down = icon [ "M12 5v14", "M6 13l6 6 6-6" ]

skip :: JSX
skip = icon [ "M6 6l8 6-8 6z", "M18 6v12" ]

thumbDown :: JSX
thumbDown = icon [ "M7 4h9.500a2 2 0 012 1.600l1.200 6a2 2 0 01-2 2.400H13l.8 4a1.800 1.800 0 01-3.300 1.200L7 14z", "M7 4H4v10h3" ]

pause :: JSX
pause = icon [ "M9 6v12", "M15 6v12" ]

back :: JSX
back = icon [ "M4.500 5v5h5", "M4.900 10a8 8 0 111 6.500" ]

play :: JSX
play = icon [ "M6.500 5l11 7-11 7z" ]

stop :: JSX
stop = icon [ "M7 7h10v10H7z" ]

heart :: JSX
heart = icon [ "M12 20C5 15 3 12 3 8.500a4.500 4.500 0 019-1 4.500 4.500 0 019 1c0 3.500-2 6.500-9 11.500z" ]

pin :: JSX
pin = icon [ "M9 4h6l-1 7 4 3H6l4-3z", "M12 14v6" ]

plus :: JSX
plus = icon [ "M12 5v14", "M5 12h14" ]

chevron :: JSX
chevron = icon [ "M9 6l6 6-6 6" ]

panel :: JSX
panel = icon [ "M8 4.5h8a4.5 4.5 0 0 1 4.5 4.5v6a4.5 4.5 0 0 1-4.5 4.5H8A4.5 4.5 0 0 1 3.5 15V9A4.5 4.5 0 0 1 8 4.5z", "M8 9.2v5.6" ]

close :: JSX
close = icon [ "M6 6l12 12", "M18 6L6 18" ]

arrow :: JSX
arrow = icon [ "M5 12h14", "M13 6l6 6-6 6" ]

icon :: Array String -> JSX
icon shapes = SVG.svg
  { className: "icon"
  , viewBox: "0 0 24 24"
  , children: map (\d -> SVG.path { key: d, d }) shapes
  }

heading :: JSX
heading = icon [ "M5 6v12", "M12 6v12", "M5 12h7", "M16 11.500h3.200l-1.800 2.200a1.900 1.900 0 11-1.500 3.100" ]

highlight :: JSX
highlight = icon [ "M9 13.500l6.800-8.700a1.800 1.800 0 012.700-.1l.9.900a1.800 1.800 0 01-.1 2.700L10.500 15z", "M9 13.500L6 17.500h4.500V15", "M4 21h16" ]

table :: JSX
table = icon [ "M6 5h12a2.500 2.500 0 012.500 2.500v9A2.500 2.500 0 0118 19H6a2.500 2.500 0 01-2.500-2.500v-9A2.500 2.500 0 016 5z", "M3.500 10.500h17", "M11 10.500V19" ]

rowAdd :: JSX
rowAdd = icon [ "M4 4h16v6H4z", "M12 13v7", "M8.500 16.500h7" ]

rowDrop :: JSX
rowDrop = icon [ "M4 4h16v6H4z", "M9 14l6 6", "M15 14l-6 6" ]

columnAdd :: JSX
columnAdd = icon [ "M4 4h6v16H4z", "M13 12h7", "M16.500 8.500v7" ]

columnDrop :: JSX
columnDrop = icon [ "M4 4h6v16H4z", "M14 9l6 6", "M20 9l-6 6" ]

callout :: JSX
callout = icon [ "M9.500 17.500h5", "M10.500 21h3", "M9.500 14.500A6 6 0 1114.500 14.500z" ]

contents :: JSX
contents = icon [ "M4 6h16", "M8 11h12", "M8 16h12", "M4 10.1a.9.9 0 110 1.800.9.9 0 010-1.800z", "M4 15.1a.9.9 0 110 1.800.9.9 0 010-1.800z" ]

bearLost :: JSX
bearLost = bear [ "M7.800 11.200l2-1.100", "M16.200 11.200l-2-1.100", "M9.300 13h.01", "M14.700 13h.01", "M10 17c1.200-1.200 2.800-1.200 4 0" ]

bearUnsure :: JSX
bearUnsure = bear [ "M9 12h.01", "M15 12h.01", "M10 16.500h4" ]

bearCalm :: JSX
bearCalm = bear [ "M9 12h.01", "M15 12h.01", "M9.500 15.500c1.500 1.600 3.500 1.600 5 0" ]

bearHappy :: JSX
bearHappy = bear [ "M8 12.200c.6-1.200 1.800-1.200 2.400 0", "M13.600 12.200c.6-1.200 1.800-1.200 2.400 0", "M9 15.200h6c-.3 3.200-5.700 3.200-6 0z" ]

bear :: Array String -> JSX
bear face = icon ([ head ] <> face)
  where
  head = "M7.200 5.600a3 3 0 10-3.400 4.200 8.600 8.600 0 1016.400 0 3 3 0 10-3.400-4.200 9.500 9.500 0 00-9.600 0z"

swap :: JSX
swap = icon [ "M7 4L3.500 7.500 7 11", "M3.500 7.500H16a4 4 0 014 4v.5", "M17 20l3.500-3.500L17 13", "M20.500 16.500H8a4 4 0 01-4-4V12" ]

paint :: JSX
paint = icon [ "M6.500 4h9A1.500 1.500 0 0117 5.500v3a1.500 1.500 0 01-1.500 1.500h-9A1.500 1.500 0 015 8.500v-3A1.500 1.500 0 016.500 4z", "M17 7h1.500A1.500 1.500 0 0120 8.500v2a2 2 0 01-2 2h-5a1.500 1.500 0 00-1.500 1.500v1", "M11.500 15v5" ]

caret :: JSX
caret = SVG.svg
  { className: "icon caret"
  , viewBox: "0 0 24 24"
  , children:
      [ SVG.g
          { className: "head"
          , children:
              [ SVG.circle { cx: "6.300", cy: "6.800", r: "3.300" }
              , SVG.circle { cx: "17.700", cy: "6.800", r: "3.300" }
              , SVG.rect { x: "2", y: "5", width: "20", height: "17", rx: "8" }
              ]
          }
      , SVG.path { className: "arrow", d: "M10.600 10.300l3.200 3.200-3.200 3.200" }
      ]
  }

mic :: JSX
mic = icon [ "M12 4a3 3 0 013 3v4.500a3 3 0 01-6 0V7a3 3 0 013-3z", "M5.500 11.500a6.500 6.500 0 0013 0", "M12 18v3" ]

screen :: JSX
screen = icon [ "M5.500 5h13A2 2 0 0120.500 7v7.500a2 2 0 01-2 2h-13a2 2 0 01-2-2V7a2 2 0 012-2z", "M9 20h6", "M9.500 11L12 8.500 14.500 11", "M12 8.700v4.500" ]

record :: JSX
record = icon [ "M12 4a8 8 0 100 16 8 8 0 000-16z", "M12 10.500a1.500 1.500 0 100 3 1.500 1.500 0 000-3z" ]

whatsApp :: JSX
whatsApp = SVG.svg
  { className: "icon is-solid"
  , viewBox: "0 0 24 24"
  , children: [ SVG.path { d: "M17.472 14.382c-.297-.149-1.758-.867-2.030-.967-.273-.099-.471-.148-.670.150-.197.297-.767.966-.940 1.164-.173.199-.347.223-.644.075-.297-.150-1.255-.463-2.390-1.475-.883-.788-1.480-1.761-1.653-2.059-.173-.297-.018-.458.130-.606.134-.133.298-.347.446-.520.149-.174.198-.298.298-.497.099-.198.050-.371-.025-.520-.075-.149-.669-1.612-.916-2.207-.242-.579-.487-.500-.669-.510-.173-.008-.371-.010-.570-.010-.198 0-.520.074-.792.372-.272.297-1.040 1.016-1.040 2.479 0 1.462 1.065 2.875 1.213 3.074.149.198 2.096 3.200 5.077 4.487.709.306 1.262.489 1.694.625.712.227 1.360.195 1.871.118.571-.085 1.758-.719 2.006-1.413.248-.694.248-1.289.173-1.413-.074-.124-.272-.198-.570-.347m-5.421 7.403h-.004a9.870 9.870 0 0 1-5.031-1.378l-.361-.214-3.741.982.998-3.648-.235-.374a9.860 9.860 0 0 1-1.510-5.260c.001-5.450 4.436-9.884 9.888-9.884 2.640 0 5.122 1.030 6.988 2.898a9.825 9.825 0 0 1 2.893 6.994c-.003 5.450-4.437 9.884-9.885 9.884m8.413-18.297A11.815 11.815 0 0 0 12.050 0C5.495 0 .160 5.335.157 11.892c0 2.096.547 4.142 1.588 5.945L.057 24l6.305-1.654a11.882 11.882 0 0 0 5.683 1.448h.005c6.554 0 11.890-5.335 11.893-11.893a11.821 11.821 0 0 0-3.480-8.413Z" } ]
  }

triangle :: JSX
triangle = SVG.svg
  { className: "icon is-solid"
  , viewBox: "0 0 24 24"
  , children: [ SVG.path { d: "M8.400 6.800a.8.8 0 011.300-.6l5.600 5.200a.8.8 0 010 1.200l-5.600 5.200a.8.8 0 01-1.300-.6z" } ]
  }

image :: JSX
image = icon [ "M7 4.5h10A2.5 2.5 0 0 1 19.5 7v10a2.5 2.5 0 0 1-2.5 2.5H7A2.5 2.5 0 0 1 4.5 17V7A2.5 2.5 0 0 1 7 4.5z", "M5 16l4.5-4.5 3.5 3.5 2-2 4 4", "M15 9.5v.01" ]

camera :: JSX
camera = icon [ "M4.5 9A2 2 0 0 1 6.5 7h2l1.5-2h4l1.5 2h2a2 2 0 0 1 2 2v8a2 2 0 0 1-2 2h-11a2 2 0 0 1-2-2z", "M12 10a3 3 0 1 0 0 6 3 3 0 0 0 0-6z" ]

microphone :: JSX
microphone = icon [ "M12 3.5a3 3 0 0 1 3 3v5a3 3 0 0 1-6 0v-5a3 3 0 0 1 3-3z", "M5.500 11a6.500 6.500 0 0 0 13 0", "M12 17.500v3" ]

branches :: JSX
branches = icon [ "M12 10.5a1.5 1.5 0 1 0 0 3 1.5 1.5 0 0 0 0-3z", "M13.5 12H17", "M10.5 12H7", "M17 12l2-4", "M17 12l2 4", "M7 12L5 8", "M7 12l-2 4" ]

folder :: JSX
folder = icon [ "M3.5 7.5a2 2 0 012-2h4l2 2h7a2 2 0 012 2v8a2 2 0 01-2 2h-13a2 2 0 01-2-2z", "M12 11v5", "M9.5 13.5L12 16l2.5-2.5" ]
