module Main where

import Prelude

import Data.Maybe (Maybe(..))
import Effect (Effect)
import Effect.Exception (throw)
import Lainbit.Stage as Stage
import Lainbit.View.App (mkApp)
import React.Basic.DOM.Client (createRoot, renderRoot)
import Web.DOM.NonElementParentNode (getElementById)
import Web.HTML (window)
import Web.HTML.HTMLDocument (toNonElementParentNode)
import Web.HTML.Window (document)

main :: Effect Unit
main = do
  page <- document =<< window
  container <- getElementById "root" (toNonElementParentNode page)
  case container of
    Nothing -> throw "index.html está sem o elemento #root"
    Just element -> do
      app <- mkApp
      Stage.open
      root <- createRoot element
      renderRoot root (app unit)
