module Lainbit.Dom.Image (sourceOf, decoded, shrink) where

import Prelude

import Control.Promise (Promise, toAffE)
import Data.Maybe (Maybe(..))
import Effect (Effect)
import Effect.Aff (Aff, attempt)
import Effect.Class (liftEffect)
import Web.File.Blob (Blob)
import Web.File.File (File)
import Web.DOM (Element)
import Web.HTML.HTMLImageElement (HTMLImageElement)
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
  toAffE (decodeImpl image)

foreign import decodeImpl :: HTMLImageElement -> Effect (Promise Unit)

foreign import shrinkImpl :: Number -> File -> Effect (Promise Blob)

shrink :: Number -> File -> Aff Blob
shrink largest file = toAffE (shrinkImpl largest file)
