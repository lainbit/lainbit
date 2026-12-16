module Lainbit.Dom.Image (sourceOf, decoded) where

import Prelude

import Control.Promise (toAffE)
import Data.Maybe (Maybe(..))
import Effect (Effect)
import Effect.Aff (Aff, attempt)
import Effect.Class (liftEffect)
import Lainbit.Browser (Thing, call, thing)
import Web.DOM (Element)
import Web.HTML.HTMLImageElement as Image

sourceOf :: Element -> Effect String
sourceOf element = case Image.fromElement element of
  Nothing -> pure ""
  Just image -> do
    current <- Image.currentSrc image
    if current == "" then Image.src image else pure current

decoded :: String -> Aff Unit
decoded source = void $ attempt do
  image <- liftEffect Image.create
  liftEffect (Image.setSrc source image)
  toAffE (call "decode" [] (thing image)) :: Aff Thing
