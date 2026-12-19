module Lainbit.Mobile.Writing.Block
  ( Block (..)
  , write
  , step
  , wash
  , unmarked
  ) where

import Lainbit.Editor (Line (..))
import Lainbit.Editor qualified as Editor
import Lainbit.Mobile.Look (Paint)
import Lainbit.Mobile.Model (Model (..))
import Lainbit.Mobile.Model qualified as Model
import Lainbit.Mobile.Settings (Bullets (Hidden), Settings (..))
import Lainbit.Notes (PageName)
import Native.View (Color)

data Block = Block
  { model :: Model
  , page :: PageName
  , line :: Line
  , paint :: Paint
  , tone :: Color
  , first :: Bool
  , alone :: Bool
  , isRead :: Bool
  }

write :: Block -> [Editor.Msg] -> Model.Msg
write block = Model.Write block.page

step :: Double
step = 26

wash :: Double
wash = 0.24

unmarked :: Settings -> Bool
unmarked settings = settings.bullets == Hidden
