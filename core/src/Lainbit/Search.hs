module Lainbit.Search
  ( simplify
  , finds
  ) where

import Data.Char (isMark)
import Data.Text (Text)
import Data.Text qualified as T

simplify :: Text -> Text
simplify = T.strip . T.map withoutAccent . T.filter (not . isMark) . T.toLower

withoutAccent :: Char -> Char
withoutAccent c
  | c `elem` ("áàâãäå" :: String) = 'a'
  | c `elem` ("éèêë" :: String) = 'e'
  | c `elem` ("íìîï" :: String) = 'i'
  | c `elem` ("óòôõö" :: String) = 'o'
  | c `elem` ("úùûü" :: String) = 'u'
  | c `elem` ("ýÿ" :: String) = 'y'
  | c == 'ç' = 'c'
  | c == 'ñ' = 'n'
  | otherwise = c

finds :: Text -> Text -> Bool
finds query source = simplify query `T.isInfixOf` simplify source
