module Lainbit.View.Outliner.Paste
  ( pasteInto
  , pasteBeside
  , pickPicture
  ) where

import Prelude
import Prim hiding (Row)

import Data.Foldable (for_)
import Data.Maybe (Maybe(..), maybe)
import Data.String (trim)
import Effect (Effect)
import Effect.Aff (launchAff_)
import Effect.Uncurried (mkEffectFn1, runEffectFn1)
import Lainbit.Dom (onPasteLines)
import Lainbit.Dom.Event (fromSynthetic, prevent)
import Lainbit.Editor.Rows (followed, pastedAt, rowOf)
import Lainbit.Format as Format
import Lainbit.Outline (Doc, Edit, Row, RowId)
import Lainbit.Outline as Outline
import Lainbit.Picture as Picture
import Lainbit.View.Outliner.Session (Session)
import React.Basic.Events (EventHandler)

placing :: RowId -> String -> Doc -> Edit
placing id source current =
  followed if isBlank then { doc: Outline.setText id text current, caret: { id, offset: 0 } } else Outline.insertAfter id text current
  where
  text = Picture.toText { source, caption: "" }
  isBlank = maybe false (\found -> trim (Format.body found.text) == "") (rowOf id current)

pasteInto :: Session -> Row -> EventHandler
pasteInto session row = mkEffectFn1 \event -> do
  case Picture.imageIn (fromSynthetic event) of
    Just file -> do
      prevent (fromSynthetic event)
      source <- Picture.freshSource
      session.editing.apply (placing row.id source session.doc)
      launchAff_ (Picture.keep source file)
    Nothing -> runEffectFn1 (onPasteLines \lines range -> for_ (pastedAt row lines range session.doc) session.editing.apply) event

pasteBeside :: Session -> String -> Effect Unit
pasteBeside session lines = for_ session.selection.span \chosen -> for_ (Outline.pasteBeside chosen (Outline.fromPlain lines) session.doc) session.editing.apply

pickPicture :: Session -> Boolean -> RowId -> Effect Unit
pickPicture session isCamera id = Picture.choose isCamera \file -> do
  source <- Picture.freshSource
  session.editing.changeLatest \current -> (placing id source current).doc
  launchAff_ (Picture.keep source file)
