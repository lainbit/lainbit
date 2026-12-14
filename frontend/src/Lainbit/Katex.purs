module Lainbit.Katex (mathHtml) where

import Data.Function.Uncurried (Fn2, runFn2)

foreign import renderToString :: Fn2 String { displayMode :: Boolean, throwOnError :: Boolean } String

mathHtml :: Boolean -> String -> String
mathHtml displayMode source = runFn2 renderToString source { displayMode, throwOnError: false }
