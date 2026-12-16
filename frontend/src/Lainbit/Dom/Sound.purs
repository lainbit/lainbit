module Lainbit.Dom.Sound (chime) where

import Prelude

import Effect (Effect)
import Effect.Exception (try)
import Web.HTML.HTMLAudioElement as Audio
import Web.HTML.HTMLMediaElement as Media

chime :: Effect Unit
chime = void $ try do
  audio <- Audio.create' "chime.wav"
  Media.play (Audio.toHTMLMediaElement audio)
