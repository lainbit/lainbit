module Lainbit.View.Outliner.Context
  ( Context
  ) where

import Prelude

import Data.Maybe (Maybe)
import Effect (Effect)
import Lainbit.Editor.Notebook (Notebook)
import Lainbit.View.Outliner.BlockMenuState (BlockMenuState)
import Lainbit.View.Outliner.Commands (Commands)
import Lainbit.View.Outliner.Drag (Drag)
import Lainbit.View.Outliner.Edits (Edits, MathSpot)

type Context =
  { name :: String
  , edits :: Edits
  , commands :: Commands
  , drag :: Drag
  , blockMenu :: BlockMenuState
  , notebook :: Notebook
  , dueIds :: Array String
  , mathSpot :: Maybe MathSpot
  , setMathSpot :: MathSpot -> Effect Unit
  , linkRequests :: Int
  , askLink :: Effect Unit
  }
