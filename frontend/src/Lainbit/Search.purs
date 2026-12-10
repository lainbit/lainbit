module Lainbit.Search (simplify, finds) where

import Data.String (Pattern(..), contains)

foreign import simplify :: String -> String

finds :: String -> String -> Boolean
finds query text = contains (Pattern (simplify query)) (simplify text)
