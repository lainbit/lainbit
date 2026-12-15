module Lainbit.Formula
  ( Spot
  , Snippet
  , formulaAt
  , blockOf
  , snippets
  ) where

import Prelude

import Control.Alt ((<|>))
import Control.Alternative (guard)
import Data.Maybe (Maybe(..))
import Data.String (Pattern(..), contains, stripPrefix, stripSuffix, trim)
import Data.String.CodeUnits (drop, indexOf', length, slice, take)

type Spot = { start :: Int, end :: Int, inner :: String, isBlock :: Boolean }

type Snippet = { name :: String, shown :: String, text :: String, back :: Int }

formulaAt :: String -> Int -> Maybe Spot
formulaAt value caret = go 0
  where
  go from = do
    open <- indexOf' (Pattern "$") from value
    let
      block = do
        guard (take 2 (drop open value) == "$$")
        close <- indexOf' (Pattern "$$") (open + 2) value
        pure { close, mark: 2, isBlock: true }
      inline = indexOf' (Pattern "$") (open + 1) value <#> \close -> { close, mark: 1, isBlock: false }
    found <- block <|> inline
    let end = found.close + found.mark
    if open < caret && caret < end then
      pure { start: open, end, inner: slice (open + found.mark) found.close value, isBlock: found.isBlock }
    else if open >= caret then Nothing
    else go end

blockOf :: String -> Maybe String
blockOf text = do
  let whole = trim text
  inner <- stripPrefix (Pattern "$$") whole >>= stripSuffix (Pattern "$$")
  guard (not (contains (Pattern "$$") inner))
  pure inner

snippets :: Array Snippet
snippets =
  [ { name: "Fração", shown: "\\frac{a}{b}", text: "\\frac{}{}", back: 6 }
  , { name: "Raiz", shown: "\\sqrt{x}", text: "\\sqrt{}", back: 6 }
  , { name: "Potência", shown: "x^{n}", text: "^{}", back: 2 }
  , { name: "Índice", shown: "x_{1}", text: "_{}", back: 2 }
  , { name: "Vezes", shown: "\\times", text: "\\times ", back: 7 }
  , { name: "Ponto", shown: "\\cdot", text: "\\cdot ", back: 6 }
  , { name: "Mais ou menos", shown: "\\pm", text: "\\pm ", back: 4 }
  , { name: "Menor ou igual", shown: "\\leq", text: "\\leq ", back: 5 }
  , { name: "Maior ou igual", shown: "\\geq", text: "\\geq ", back: 5 }
  , { name: "Diferente", shown: "\\neq", text: "\\neq ", back: 5 }
  , { name: "Aproximado", shown: "\\approx", text: "\\approx ", back: 8 }
  , { name: "Pi", shown: "\\pi", text: "\\pi ", back: 4 }
  , { name: "Delta", shown: "\\Delta", text: "\\Delta ", back: 7 }
  , { name: "Teta", shown: "\\theta", text: "\\theta ", back: 7 }
  , { name: "Graus", shown: "30^\\circ", text: "^\\circ ", back: 6 }
  , { name: "Seta", shown: "\\rightarrow", text: "\\rightarrow ", back: 12 }
  , { name: "Infinito", shown: "\\infty", text: "\\infty ", back: 7 }
  , { name: "Somatório", shown: "\\sum", text: "\\sum_{}^{}", back: 6 }
  ]
