module Lainbit.Fetch (json) where

import Prelude

import Data.Argonaut.Core (Json)
import Data.Maybe (Maybe(..))
import Effect.Aff (Aff)
import Fetch (fetch)
import Unsafe.Coerce (unsafeCoerce)

json :: String -> Aff (Maybe Json)
json address = do
  response <- fetch address {}
  if response.ok then Just <<< unsafeCoerce <$> response.json else pure Nothing
