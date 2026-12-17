module Lainbit.View.Outliner.Display
  ( display
  ) where

import Prelude
import Lainbit.Dom.Event (fromSynthetic, isShifted)
import Prim hiding (Row)

import Data.Array as Array
import Data.Foldable (for_)
import Data.Int as Int
import Data.Maybe (Maybe)
import Effect (Effect)
import Effect.Timer (setTimeout)
import Effect.Uncurried (mkEffectFn1, runEffectFn1)
import Lainbit.Device.Cards (cardsIn)
import Lainbit.Dom (onPoint)
import Lainbit.Editor.Command as Command
import Lainbit.Editor.Focus (Landing(..))
import Lainbit.Editor.Rows (familyOf, headingLevel, linkSpan, prefixLength, unlinked)
import Lainbit.Format as Format
import Lainbit.Markup as Markup
import Lainbit.Outline (Row, RowId)
import Lainbit.Outline as Outline
import Lainbit.Rich as Rich
import Lainbit.View.Outliner.CardTag (cardTag)
import Lainbit.View.Outliner.Contents (contents)
import Lainbit.View.Outliner.Context (Context)
import Lainbit.View.Outliner.LinkCard (linkCard)
import Lainbit.Words.Outliner (words)
import React.Basic (JSX)
import React.Basic.DOM as R

display :: Context -> Row -> JSX
display ctx row = R.div
  { className: "block-text"
  , onClick: mkEffectFn1 \event -> do
      shifted <- isShifted (fromSynthetic event)
      unless shifted $ runEffectFn1
        ( onPoint (Rich.shown (Format.body row.text)) \{ start, end } ->
            ctx.session.cursor.land (Shown start end) { id: row.id, offset: prefixLength row.text + end }
        )
        event
  , children: rowContent ctx row
  }

rowContent :: Context -> Row -> Array JSX
rowContent ctx@{ session } row
  | row.text == "" = [ R.span { className: "placeholder", children: [ R.text words.writeHere ] } ]
  | row.text == "---" = [ R.hr {} ]
  | row.text == "[TOC]" = [ contents session.cursor.jumpTo (Array.mapMaybe entryOf session.doc.rows) ]
  | otherwise = Markup.renderWith
      { tag: if Outline.isCard row then cardFor ctx row else Markup.plainLook.tag
      , link: linkCard { onEdit: editLink ctx row, onUnlink: unlink ctx row }
      }
      (Format.body row.text)

entryOf :: Row -> Maybe { id :: RowId, level :: Int, text :: String }
entryOf row = headingLevel row <#> \level -> { id: row.id, level, text: Rich.shown (Format.body row.text) }

editLink :: Context -> Row -> String -> Effect Unit
editLink { session, commands } row url = for_ (linkSpan url row.text) \{ start, end } -> do
  let before = prefixLength row.text
  session.cursor.land (At (start - before) (end - before)) { id: row.id, offset: end }
  void (setTimeout 60 (commands.perform Command.AskLink))

unlink :: Context -> Row -> String -> Effect Unit
unlink { session } row url = for_ (unlinked url row.text) \text -> session.editing.change (Outline.setText row.id text session.doc)

cardFor :: Context -> Row -> JSX
cardFor { session } row = cardTag
  { text: row.text
  , cards
  , isDue: Array.any (\card -> Array.elem card.cardId session.page.dueIds) cards
  , onEmpty: session.editing.apply (Outline.addChild row.id session.doc)
  }
  where
  cards = cardsIn { name: session.name, lines: map (\line -> { indent: Int.toNumber line.indent, text: line.text }) (Array.cons row (familyOf row session.doc)) }
