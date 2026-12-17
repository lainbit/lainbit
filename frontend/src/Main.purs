module Main where

import Prelude

import Data.Maybe (Maybe(..))
import Effect (Effect)
import Effect.Exception (throw)
import Lainbit.Dom.Offline as Offline
import Lainbit.Language (pick)
import Lainbit.Language as Language
import Lainbit.Stage as Stage
import Lainbit.View.App (Loaders, mkApp)
import React.Basic.DOM.Client (createRoot, renderRoot)
import Web.DOM.NonElementParentNode (getElementById)
import Web.HTML (window)
import Web.HTML.HTMLDocument (toNonElementParentNode)
import Web.HTML.Window (document)

main :: Loaders -> Effect Unit
main loaders = do
  Language.dress { description }
  page <- document =<< window
  container <- getElementById "root" (toNonElementParentNode page)
  case container of
    Nothing -> throw "index.html has no #root element"
    Just element -> do
      app <- mkApp loaders
      Stage.open
      root <- createRoot element
      renderRoot root (app unit)
      Offline.register

description :: String
description = pick
  { pt: "Caderno de estudos grátis para o ENEM e para computação: notas em blocos, trilha de assuntos com aulas e revisão."
  , en: "A free study notebook for computer science: block notes, a path of whole courses, and spaced review."
  }
