module Lainbit.Global (random, now, encodeComponent, decodeComponent, copyText) where

import Prelude

import Data.Foldable (for_)
import Data.Maybe (fromMaybe)
import Effect (Effect)
import Effect.Random as Random
import JSURI (decodeURIComponent, encodeURIComponent)
import Lainbit.Browser (call, get, page)
import Web.Clipboard as Clipboard
import Web.HTML (window)
import Web.HTML.Window as Window

random :: Effect Number
random = Random.random

now :: Effect Number
now = get "performance" page >>= call "now" []

encodeComponent :: String -> String
encodeComponent text = fromMaybe text (encodeURIComponent text)

decodeComponent :: String -> String
decodeComponent text = fromMaybe text (decodeURIComponent text)

copyText :: String -> Effect Unit
copyText text = do
  found <- window >>= Window.navigator >>= Clipboard.clipboard
  for_ found (void <<< Clipboard.writeText text)
