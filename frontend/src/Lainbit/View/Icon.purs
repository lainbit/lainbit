module Lainbit.View.Icon
  ( check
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
  , contents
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
  , formula
  , link
  , outdent
  , indent
  , undo
  , redo
  , close
  , chevron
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
  , skip
  , thumbDown
  , pause
  , back
  , heart
  , arrow
  ) where

import Data.Functor (map)
import React.Basic (JSX)
import React.Basic.DOM.SVG as SVG

pencil :: JSX
pencil = icon [ "M4 20l1-5L16 4l4 4L9 19z", "M13.5 6.5l4 4" ]

more :: JSX
more = icon [ "M5 12h.01", "M12 12h.01", "M19 12h.01" ]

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
task = icon [ "M5 4h14a1 1 0 011 1v14a1 1 0 01-1 1H5a1 1 0 01-1-1V5a1 1 0 011-1z", "M8 12l3 3 5-6" ]

card :: JSX
card = icon [ "M4 8h12v12H4z", "M8 8V4h12v12h-4" ]

formula :: JSX
formula = icon [ "M17 5H7l6 7-6 7h10" ]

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
title = icon [ "M5 5v14", "M14 5v14", "M5 12h9", "M18 11l2-1v9" ]

subtitle :: JSX
subtitle = icon [ "M4 6v12", "M12 6v12", "M4 12h8", "M16 12a2 2 0 114 0c0 2-4 3-4 6h4" ]

list :: JSX
list = icon [ "M5 6h.01", "M5 12h.01", "M5 18h.01", "M10 6h10", "M10 12h10", "M10 18h10" ]

numbers :: JSX
numbers = icon [ "M4 5l2-1v6", "M4 14h2.500L4 20h3", "M11 6h9", "M11 12h9", "M11 18h9" ]

quote :: JSX
quote = icon [ "M5 5v14", "M10 8h9", "M10 12h9", "M10 16h5" ]

divider :: JSX
divider = icon [ "M4 12h16" ]

blank :: JSX
blank = icon [ "M4 12h3", "M17 12h3", "M9 8h6v8H9z" ]

choices :: JSX
choices = icon [ "M6 4a2 2 0 100 4 2 2 0 000-4z", "M6 16a2 2 0 100 4 2 2 0 000-4z", "M12 6h8", "M12 18h8", "M12 12h8", "M4 12l1.500 1.500L8 11" ]

page :: JSX
page = icon [ "M6 4h8l4 4v12H6z", "M14 4v4h4" ]

day :: JSX
day = icon [ "M4 6h16v14H4z", "M4 10h16", "M8 4v4", "M16 4v4" ]

block :: JSX
block = icon [ "M4 5h16v14H4z", "M8 10l2 2-2 2", "M13 14h3" ]

undo :: JSX
undo = icon [ "M8 5L4 9l4 4", "M4 9h10a5 5 0 010 10h-4" ]

redo :: JSX
redo = icon [ "M16 5l4 4-4 4", "M20 9H10a5 5 0 000 10h4" ]

grip :: JSX
grip = icon [ "M9 6h.01", "M15 6h.01", "M9 12h.01", "M15 12h.01", "M9 18h.01", "M15 18h.01" ]

sliders :: JSX
sliders = icon [ "M4 7h10", "M18 7h2", "M16 5v4", "M4 17h2", "M10 17h10", "M8 15v4" ]

copy :: JSX
copy = icon [ "M9 9h11v11H9z", "M5 15H4V4h11v1" ]

trash :: JSX
trash = icon [ "M4 7h16", "M9 7V4h6v3", "M6 7l1 13h10l1-13" ]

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
play = icon [ "M8 5l11 7-11 7z" ]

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
heading = icon [ "M4 6v12", "M12 6v12", "M4 12h8", "M16 10.500a2 2 0 112 2.500a2 2 0 11-2.200 2.500" ]

highlight :: JSX
highlight = icon [ "M8 14l-3 3 2 2 3-3", "M8 14l8-10 4 4-10 8z", "M13 20h7" ]

table :: JSX
table = icon [ "M4 5h16v14H4z", "M4 10h16", "M4 14.500h16", "M12 5v14" ]

rowAdd :: JSX
rowAdd = icon [ "M4 5h16v6H4z", "M12 14v7", "M8.500 17.500h7" ]

rowDrop :: JSX
rowDrop = icon [ "M4 5h16v6H4z", "M9 15l6 6", "M15 15l-6 6" ]

columnAdd :: JSX
columnAdd = icon [ "M5 4h6v16H5z", "M14 12h7", "M17.500 8.500v7" ]

columnDrop :: JSX
columnDrop = icon [ "M5 4h6v16H5z", "M15 9l6 6", "M21 9l-6 6" ]

callout :: JSX
callout = icon [ "M4 5h16v14H4z", "M8 10v4", "M12 10h4", "M12 14h4" ]

contents :: JSX
contents = icon [ "M4 6h16", "M8 11h12", "M8 16h12", "M4 11h.01", "M4 16h.01" ]
