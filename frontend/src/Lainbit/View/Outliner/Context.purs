module Lainbit.View.Outliner.Context
  ( Context
  ) where

import Prelude

import Data.Maybe (Maybe)
import Effect (Effect)
import Lainbit.Editor.Notebook (Notebook)
import Lainbit.View.Outliner.Commands (Commands)
import Lainbit.View.Outliner.Drag (Drag)
import Lainbit.View.Outliner.MenuReturn (BlockMenu)
import Lainbit.View.Outliner.Session (MathSpot, Session)

type Context =
  { session :: Session
  , commands :: Commands
  , drag :: Drag
  , blockMenu :: BlockMenu
  , notebook :: Notebook
  , mathSpot :: Maybe MathSpot
  , setMathSpot :: MathSpot -> Effect Unit
  , linkRequests :: Int
  }
