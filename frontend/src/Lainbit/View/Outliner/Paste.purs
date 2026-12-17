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
import Lainbit.View.Outliner.Document (Document)
import Lainbit.View.Outliner.Edits (Edits)
import React.Basic.Events (EventHandler)

placing :: RowId -> String -> Doc -> Edit
placing id source current =
  followed if isBlank then { doc: Outline.setText id text current, caret: { id, offset: 0 } } else Outline.insertAfter id text current
  where
  text = Picture.toText { source, caption: "" }
  isBlank = maybe false (\found -> trim (Format.body found.text) == "") (rowOf id current)

pasteInto :: Edits -> Row -> EventHandler
pasteInto edits row = mkEffectFn1 \event -> do
  case Picture.imageIn (fromSynthetic event) of
    Just file -> do
      prevent (fromSynthetic event)
      source <- Picture.freshSource
      edits.apply (placing row.id source edits.doc)
      launchAff_ (Picture.keep source file)
    Nothing -> runEffectFn1 (onPasteLines \lines range -> for_ (pastedAt row lines range edits.doc) edits.apply) event

pasteBeside :: Edits -> String -> Effect Unit
pasteBeside edits lines = for_ edits.span \chosen -> for_ (Outline.pasteBeside chosen (Outline.fromPlain lines) edits.doc) edits.apply

pickPicture :: Document -> Boolean -> RowId -> Effect Unit
pickPicture document isCamera id = Picture.choose isCamera \file -> do
  source <- Picture.freshSource
  document.changeLatest \current -> (placing id source current).doc
  launchAff_ (Picture.keep source file)
