module Lainbit.Unicode (Form(..), normalized) where

data Form = Composed | Decomposed

foreign import normalizeWith :: String -> String -> String

normalized :: Form -> String -> String
normalized form = normalizeWith (code form)
  where
  code Composed = "NFC"
  code Decomposed = "NFD"
