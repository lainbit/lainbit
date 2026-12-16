module Lainbit.Unicode (Form(..), normalized) where

import Effect.Unsafe (unsafePerformEffect)
import Lainbit.Browser (call, thing)

data Form = Composed | Decomposed

normalized :: Form -> String -> String
normalized form text = unsafePerformEffect (call "normalize" [ thing (code form) ] (thing text))
  where
  code Composed = "NFC"
  code Decomposed = "NFD"
