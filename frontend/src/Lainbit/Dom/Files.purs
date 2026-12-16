module Lainbit.Dom.Files (pick, download) where

import Prelude

import Data.Foldable (for_)
import Data.Maybe (Maybe)
import Effect (Effect)
import Effect.Timer (setTimeout)
import Lainbit.Dom.Element (create)
import Lainbit.Dom.Event (onTarget)
import Web.DOM.Element as Element
import Web.File.Blob (Blob)
import Web.File.File (File)
import Web.File.FileList as FileList
import Web.File.Url (createObjectURL, revokeObjectURL)
import Web.HTML.HTMLAnchorElement as Anchor
import Web.HTML.HTMLElement as HTMLElement
import Web.HTML.HTMLHyperlinkElementUtils as Link
import Web.HTML.HTMLInputElement as Input

pick :: { accept :: String, capture :: Maybe String } -> (File -> Effect Unit) -> Effect Unit
pick { accept, capture } picked = do
  element <- create "input"
  for_ (Input.fromElement element) \input -> do
    Input.setType "file" input
    Input.setAccept accept input
    for_ capture \side -> Element.setAttribute "capture" side element
    void $ onTarget "change" (Element.toEventTarget element) \_ -> do
      chosen <- Input.files input
      for_ (chosen >>= FileList.item 0) picked
    HTMLElement.click (Input.toHTMLElement input)

download :: String -> Blob -> Effect Unit
download name content = do
  address <- createObjectURL content
  element <- create "a"
  for_ (Anchor.fromElement element) \link -> do
    Link.setHref address (Anchor.toHTMLHyperlinkElementUtils link)
    Anchor.setDownload name link
    HTMLElement.click (Anchor.toHTMLElement link)
  void (setTimeout 60000 (revokeObjectURL address))
