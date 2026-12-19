module Lainbit.Mobile.Writing.Caption
  ( captioning
  , told
  , reached
  , captionType
  ) where

import Data.Text (Text)
import Data.Text qualified as T
import Lainbit.Editor (Field (..), Line (..), Msg (..))
import Lainbit.Mobile.Model qualified as Model
import Lainbit.Mobile.Tokens hiding (line)
import Lainbit.Mobile.Writing.Block
import Native.View

captioning :: Block -> Field -> Text -> [Attr Model.Msg] -> View Model.Msg
captioning block writing caption attrs =
  field
    ( [ keyed "captioning"
      , ink muted
      , hint "Legenda"
      , tint accent
      , onType (\typed _ -> write block [Caption block.line.key typed])
      ]
        <> captionType
        <> [caret (min (T.length caption) writing.cursor) writing.revision | writing.cursor > 0]
        <> attrs
    )
    caption

told :: Text -> [Attr msg] -> View msg
told caption attrs = label ([keyed "caption", ink muted] <> captionType <> attrs) caption

reached :: Block -> Text -> Attr Model.Msg
reached block caption = onTap (write block [Focus block.line.key (max 1 (T.length caption))])

captionType :: [Attr msg]
captionType = body 400 14 <> [leading 22.4]
