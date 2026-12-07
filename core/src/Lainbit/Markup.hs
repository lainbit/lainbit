module Lainbit.Markup
  ( Token (..)
  , tokenize
  ) where

import Data.List (sortOn)
import Data.Maybe (listToMaybe, mapMaybe)
import Data.Text (Text)
import Data.Text qualified as T

data Token
  = Plain Text
  | Strong Text
  | InlineCode Text
  | CodeBlock Text
  | Math Text
  | MathBlock Text
  | PageLink Text
  deriving stock (Show, Eq)

tokenize :: Text -> [Token]
tokenize source
  | T.null source = []
  | otherwise = case firstMatch source of
      Nothing -> [Plain source]
      Just (before, token, rest) -> [Plain before | not (T.null before)] <> (token : tokenize rest)

firstMatch :: Text -> Maybe (Text, Token, Text)
firstMatch source = listToMaybe (sortOn position (mapMaybe match delimiters))
  where
    position (before, _, _) = T.length before

    match (opening, closing, make) = do
      let (before, found) = T.breakOn opening source
      inner <- T.stripPrefix opening found
      let (content, end) = T.breakOn closing inner
      rest <- T.stripPrefix closing end
      if T.null content then Nothing else Just (before, make content, rest)

delimiters :: [(Text, Text, Text -> Token)]
delimiters =
  [ ("```", "```", CodeBlock . withoutLanguage)
  , ("`", "`", InlineCode)
  , ("$$", "$$", MathBlock)
  , ("$", "$", Math)
  , ("**", "**", Strong)
  , ("[[", "]]", PageLink . T.strip)
  ]

withoutLanguage :: Text -> Text
withoutLanguage code = case T.breakOn "\n" code of
  (_, rest) | Just body <- T.stripPrefix "\n" rest -> body
  _ -> code
