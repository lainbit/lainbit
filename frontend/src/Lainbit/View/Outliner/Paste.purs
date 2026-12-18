module Lainbit.View.Outliner.Paste
  ( pasteInto
  , pasteBeside
  , pickPicture
  , recordSound
  , speak
  , snap
  ) where

import Prelude
import Prim hiding (Row)

import Data.Array as Array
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
import Lainbit.Outline (Doc, Edit, Row, RowId(..))
import Lainbit.Outline as Outline
import Lainbit.Picture as Picture
import Lainbit.Sound as Sound
import Lainbit.View.Outliner.Session (Session)
import React.Basic.Events (EventHandler)

placing :: RowId -> String -> Doc -> Edit
placing id text current =
  followed if isBlank then { doc: Outline.setText id text current, caret: { id, offset: 0 } } else Outline.insertAfter id text current
  where
  isBlank = maybe false (\found -> trim (Format.body found.text) == "") (rowOf id current)

pasteInto :: Session -> Row -> EventHandler
pasteInto session row = mkEffectFn1 \event -> do
  case Picture.imageIn (fromSynthetic event) of
    Just file -> do
      prevent (fromSynthetic event)
      source <- Picture.freshSource
      session.editing.apply (placing row.id (Picture.toText { source, caption: "" }) session.doc)
      launchAff_ (Picture.keep source file)
    Nothing -> runEffectFn1 (onPasteLines \lines range -> for_ (pastedAt row lines range session.doc) session.editing.apply) event

pasteBeside :: Session -> String -> Effect Unit
pasteBeside session lines = for_ session.selection.span \chosen -> for_ (Outline.pasteBeside chosen (Outline.fromPlain lines) session.doc) session.editing.apply

pickPicture :: Session -> Boolean -> RowId -> Effect Unit
pickPicture session isCamera id = Picture.choose isCamera \file -> do
  source <- Picture.freshSource
  session.editing.changeLatest \current -> (placing id (Picture.toText { source, caption: "" }) current).doc
  launchAff_ (Picture.keep source file)

recordSound :: Session -> RowId -> Doc -> Effect Unit
recordSound session id doc = recording "" \text -> session.editing.apply (placing id text doc)

speak :: String -> ((Maybe RowId -> Doc -> Edit) -> Effect Unit) -> Effect Unit
speak caption insert = recording (Picture.tidy caption) \text -> insert (const (atEnd text))

snap :: ((Maybe RowId -> Doc -> Edit) -> Effect Unit) -> Effect Unit
snap insert = Picture.choose true \file -> do
  source <- Picture.freshSource
  insert (const (atEnd (Picture.toText { source, caption: "" })))
  launchAff_ (Picture.keep source file)

atEnd :: String -> Doc -> Edit
atEnd text doc = placing (maybe (RowId 0) _.id (Array.last doc.rows)) text doc

recording :: String -> (String -> Effect Unit) -> Effect Unit
recording caption place = do
  source <- Sound.freshSource
  launchAff_ (void (Sound.record source))
  place (Sound.toText { source, caption })
