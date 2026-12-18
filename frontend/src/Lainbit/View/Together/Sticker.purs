module Lainbit.View.Together.Sticker (Sticker, draw, every, label, read, write) where

import Prelude

import Data.Array as Array
import Data.Maybe (Maybe)
import Lainbit.Words.Together (words)
import React.Basic (JSX)
import React.Basic.DOM as R

data Sticker = Go | Lost | Done | Time | Sleepy | Thanks

derive instance Eq Sticker

every :: Array Sticker
every = [ Go, Lost, Done, Time, Sleepy, Thanks ]

name :: Sticker -> String
name = case _ of
  Go -> "go"
  Lost -> "lost"
  Done -> "done"
  Time -> "time"
  Sleepy -> "sleepy"
  Thanks -> "thanks"

label :: Sticker -> String
label = case _ of
  Go -> words.stickers.go
  Lost -> words.stickers.lost
  Done -> words.stickers.done
  Time -> words.stickers.time
  Sleepy -> words.stickers.sleepy
  Thanks -> words.stickers.thanks

write :: Sticker -> String
write sticker = ":" <> name sticker <> ":"

read :: String -> Maybe Sticker
read text = Array.find (\sticker -> write sticker == text) every

draw :: String -> Sticker -> JSX
draw tone sticker = R.span
  { className: "together-sticker"
  , children:
      [ R.img { src: "friends/stickers/" <> tone <> "-" <> name sticker <> ".webp", alt: "", width: "338", height: "234", draggable: false }
      , R.b_ [ R.text (label sticker) ]
      ]
  }
