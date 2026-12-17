module Lainbit.View.Outliner.Prose
  ( mkProse
  ) where

import Prelude
import Prim hiding (Row)

import Control.Alternative (guard)
import Data.Maybe (Maybe(..), fromMaybe)
import Effect (Effect)
import Lainbit.Dom (keyHandler, onCopyRange, onEdit, onLeave)
import Lainbit.Editor.Command as Command
import Lainbit.Editor.Focus as Focus
import Lainbit.Format as Format
import Lainbit.Markup as Markup
import Lainbit.Outline (Row)
import Lainbit.Rich as Rich
import Lainbit.View.Bubble (mkBubble)
import Lainbit.View.Outliner.Completions (completions)
import Lainbit.View.Outliner.Context (Context)
import Lainbit.View.Outliner.Display (display)
import Lainbit.View.Outliner.Equation (mathPanel)
import Lainbit.View.Outliner.Formatting (decorate, format, relink)
import Lainbit.View.Outliner.Ids (blockId)
import Lainbit.View.Outliner.Paste (pasteInto)
import Lainbit.Words.Outliner (words)
import React.Basic (JSX, empty)
import React.Basic.DOM as R
import React.Basic.Events (EventHandler, handler_)

mkProse :: Effect (Context -> Row -> JSX)
mkProse = do
  bubble <- mkBubble
  let
    prose ctx row
      | ctx.session.cursor.isFocused row = editor ctx row
      | otherwise = display ctx row

    editor ctx@{ session, commands } row = R.div
      { className: if isRule then "block-editor is-rule" else "block-editor"
      , children:
          [ R.div { className: "block-mirror", children: if isRule then [ R.hr {} ] else Markup.live (Format.body row.text) <> [ R.text " " ] }
          , inlineMath ctx row
          , R.textarea
              { id: area
              , value: Rich.shown (Format.body row.text)
              , onPaste: pasteInto session row
              , onCopy: copying row
              , onCut: copying row
              , rows: 1
              , spellCheck: false
              , placeholder: placeholderFor (Format.kindOf row.text)
              , onChange: onEdit \keyed -> do
                  session.editing.typeKeystroke row keyed
                  ctx.setMathSpot { id: row.id, value: keyed.value, caret: keyed.caret }
              , onSelect: onEdit \{ value, caret } -> ctx.setMathSpot { id: row.id, value, caret }
              , onKeyDown: keyHandler (commands.onKey row)
              , onFocus: handler_ (session.cursor.setFocus (Focus.entered row.id))
              , onBlur: onLeave (session.cursor.setFocus (Focus.left row.id <<< Focus.closedMenu))
              }
          , case session.cursor.focus.menu of
              Just open | commands.showsMenu open -> completions
                { choices: commands.choices
                , menu: open
                , onPoint: commands.perform <<< Command.PointMenu
                , onChoose: commands.choose row
                , onClose: commands.perform Command.CloseMenu
                }
              _ -> empty
          , bubble
              { area
              , source: Format.body row.text
              , kind: Format.label (Format.kindOf row.text)
              , linkRequests: ctx.linkRequests
              , onMark: decorate session
              , onFormula: format session Format.formula
              , onPage: format session Format.link
              , onLink: relink session row
              , onMore: ctx.blockMenu.open row.id
              }
          ]
      }
      where
      isRule = row.text == "---"
      area = blockId session.name row.id

  pure prose

inlineMath :: Context -> Row -> JSX
inlineMath ctx row = fromMaybe empty do
  spot <- ctx.mathSpot
  guard (spot.id == row.id && spot.value == Rich.shown (Format.body row.text))
  pure $ mathPanel
    { area: blockId ctx.session.name row.id
    , spot: { value: spot.value, caret: spot.caret }
    , onInsert: ctx.session.editing.typeKeystroke row
    , onSpot: \{ value, caret } -> ctx.setMathSpot { id: row.id, value, caret }
    }

copying :: Row -> EventHandler
copying row = onCopyRange \range -> Just (Rich.copied (Format.body row.text) range)

placeholderFor :: Format.Kind -> String
placeholderFor = case _ of
  Format.Title -> words.placeholders.title
  Format.Subtitle -> words.placeholders.subtitle
  Format.Heading -> words.placeholders.heading
  Format.Task -> words.placeholders.task
  Format.Bullet -> words.placeholders.list
  Format.Number _ -> words.placeholders.list
  Format.Quote -> words.placeholders.quote
  Format.Toggle -> words.placeholders.toggle
  Format.Callout -> words.placeholders.callout
  _ -> words.placeholders.text
