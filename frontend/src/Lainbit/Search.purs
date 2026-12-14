module Lainbit.Search (simplify, finds) where

import Prelude

import Data.String (Pattern(..), contains, toLower, trim)
import Data.String.Regex (Regex)
import Data.String.Regex as Regex
import Data.String.Regex.Flags as Flags
import Data.String.Regex.Unsafe (unsafeRegex)
import Effect.Unsafe (unsafePerformEffect)
import Lainbit.Browser (call, thing)

simplify :: String -> String
simplify = trim <<< toLower <<< withoutAccents

withoutAccents :: String -> String
withoutAccents text = Regex.replace accents "" (unsafePerformEffect (call "normalize" [ thing "NFD" ] (thing text)))

accents :: Regex
accents = unsafeRegex "\\p{M}" (Flags.global <> Flags.unicode)

finds :: String -> String -> Boolean
finds query text = contains (Pattern (simplify query)) (simplify text)
