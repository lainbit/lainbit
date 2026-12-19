module Lainbit.Mobile.Writing.Figure
  ( figure
  , sheet
  , enlarged
  ) where

import Data.Maybe (isJust)
import Data.Text qualified as T
import Lainbit.Editor (Field (..), Line (..), Msg (..))
import Lainbit.Mobile.Album (addressOf)
import Lainbit.Mobile.Look
import Lainbit.Mobile.Model (Choice (Enlarged), Model (..))
import Lainbit.Mobile.Model qualified as Model
import Lainbit.Mobile.Pieces (covering, veil)
import Lainbit.Mobile.Tokens hiding (line)
import Lainbit.Mobile.Writing.Block
import Lainbit.Picture (Picture (..))
import Native.Runtime (Window (..))
import Native.View

figure :: Block -> Picture -> [Attr Model.Msg] -> View Model.Msg
figure block picture placing
  | block.isRead = sheet block.model picture placing
  | otherwise = framed placing $ case block.line.field of
      Nothing -> seen [] : [told picture [onTap (focusing (T.length picture.caption))] | hasCaption]
      Just writing -> [seen [removal], captioning writing]
  where
    key = block.line.key
    hasCaption = not (T.null picture.caption)
    focusing offset = write block [Focus key offset]
    seen over = stack [keyed "frame", hug] (shown block.model picture [onTap (focusing 0)] : over)
    removal =
      stack
        ( [keyed "drop", margin 8 0 0 8, fill (faded (rgb 0x000000) 0.55), onTap (write block [Clear key])]
            <> circle 34
        )
        [icon "trash" 17 (rgb 0xffffff) [keyed "trash", place Middle Middle]]
    captioning writing =
      field
        ( [ keyed "captioning"
          , wide
          , ink muted
          , hint "Legenda"
          , tint accent
          , padding 2 0 2 0
          , onType (\caption _ -> write block [Caption key caption])
          ]
            <> captionType
            <> [caret writing.cursor writing.revision | writing.cursor > 0]
        )
        picture.caption

sheet :: Model -> Picture -> [Attr Model.Msg] -> View Model.Msg
sheet model picture placing =
  framed placing $
    shown
      model
      picture
      [onTap (Model.Choose (Enlarged picture)) | isJust (addressOf model.album picture)]
      : [told picture [] | not (T.null picture.caption)]

told :: Picture -> [Attr msg] -> View msg
told picture attrs =
  label ([keyed "caption", wide, ink muted, padding 2 0 2 0] <> captionType <> attrs) picture.caption

framed :: [Attr msg] -> [View msg] -> View msg
framed placing = column ([keyed "figure", gap 6] <> placing)

shown :: Model -> Picture -> [Attr Model.Msg] -> View Model.Msg
shown model picture attrs = case addressOf model.album picture of
  Just address -> image ([keyed picture.source, hug, uncropped 520, corner radius.block] <> attrs) address
  Nothing ->
    label
      ( [ keyed "missing"
        , wide
        , height 180
        , padding 0 20 0 20
        , corner radius.block
        , centered
        , fill panel
        , ink muted
        ]
          <> captionType
          <> attrs
      )
      "Esta imagem ficou em outro aparelho"

enlarged :: Model -> Picture -> [View Model.Msg]
enlarged model picture =
  veil 0.86
    : [ image
          [ keyed "enlarged"
          , hug
          , uncropped (model.window.down - 2 * edge)
          , place Middle Middle
          , margin (covering + edge) edge (covering + edge) edge
          , corner radius.block
          , onTap Model.Close
          ]
          address
      | Just address <- [addressOf model.album picture]
      ]
  where
    edge = 16

captionType :: [Attr msg]
captionType = body 400 14 <> [leading 22.4]
