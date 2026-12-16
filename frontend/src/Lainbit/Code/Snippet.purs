module Lainbit.Code.Snippet
  ( Snippet
  , fromText
  , toText
  ) where

import Prelude

import Data.Maybe (Maybe(..))
import Data.String (Pattern(..), stripPrefix, stripSuffix, trim)
import Data.String.CodeUnits (drop, indexOf, take)

type Snippet = { language :: String, code :: String }

fromText :: String -> Maybe Snippet
fromText text = do
  body <- stripPrefix (Pattern "```") text >>= stripSuffix (Pattern "```")
  newline <- indexOf (Pattern "\n") body
  let code = drop (newline + 1) body
  pure
    { language: trim (take newline body)
    , code: case stripSuffix (Pattern "\n") code of
        Just withoutBreak -> withoutBreak
        Nothing -> code
    }

toText :: Snippet -> String
toText snippet = "```" <> snippet.language <> "\n" <> snippet.code <> "\n```"
