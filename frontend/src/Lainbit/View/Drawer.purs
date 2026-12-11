module Lainbit.View.Drawer
  ( hold
  , onToggleKey
  , pullDown
  ) where

import Prelude

import Effect (Effect)

foreign import hold :: String -> String -> Effect Unit -> Effect (Effect Unit)
foreign import onToggleKey :: String -> Effect Unit -> Effect (Effect Unit)
foreign import pullDown :: String -> Effect Unit -> Effect (Effect Unit)
