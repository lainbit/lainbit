module Lainbit.Properties
  ( Properties
  , property
  , fromText
  , toText
  , takeTrailing
  , addTrailing
  ) where

import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Text qualified as T

type Properties = Map Text Text

property :: Text -> Maybe (Text, Text)
property source
  | key `elem` known && not (T.null value) = Just (key, value)
  | otherwise = Nothing
  where
    (key, rest) = T.breakOn ":: " source
    value = T.strip (T.drop 3 rest)
    known = ["icone", "cor", "capa", "fixada", "dentro", "ordem", "cover"]

fromText :: Text -> Maybe Properties
fromText source = Map.fromList <$> traverse property (T.splitOn "\n" source)

toText :: Properties -> Text
toText = T.intercalate "\n" . map (uncurry line) . Map.toList

line :: Text -> Text -> Text
line key value = key <> ":: " <> value

takeTrailing :: Text -> Text -> (Text, Maybe Text)
takeTrailing key source = case reverse (T.splitOn "\n" source) of
  final : others@(_ : _)
    | Just (found, value) <- property final
    , found == key ->
        (T.intercalate "\n" (reverse others), Just value)
  _ -> (source, Nothing)

addTrailing :: Text -> Maybe Text -> Text -> Text
addTrailing key value source = maybe source (\v -> source <> "\n" <> line key v) value
