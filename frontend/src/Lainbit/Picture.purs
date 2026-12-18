module Lainbit.Picture
  ( Picture
  , Found(..)
  , fromText
  , toText
  , tidy
  , freshSource
  , keep
  , look
  , hearKept
  , choose
  , imageIn
  ) where

import Prelude

import Data.Array as Array
import Data.Array.NonEmpty as NonEmpty
import Data.Either (Either(..))
import Data.Maybe (Maybe(..), fromMaybe, maybe)
import Data.String (Pattern(..), Replacement(..), length, replaceAll, stripPrefix, take, trim)
import Data.String.Regex (Regex, match)
import Data.String.Regex.Flags (noFlags)
import Data.String.Regex.Unsafe (unsafeRegex)
import Data.Foldable (for_)
import Data.Traversable (for)
import Effect (Effect)
import Effect.Aff (Aff, attempt)
import Effect.Class (liftEffect)
import Effect.Ref (Ref)
import Effect.Ref as Ref
import Effect.Unsafe (unsafePerformEffect)
import Foreign.Object (Object)
import Foreign.Object as Object
import Data.Map (Map)
import Data.Map as Map
import Data.MediaType (MediaType(..))
import Lainbit.Dom.Cache as Cache
import Lainbit.Dom.Event (Event, pastedFiles)
import Lainbit.Dom.Files (pick)
import Lainbit.Dom.Image (shrink)
import Lainbit.Global (stamp)
import Web.File.Blob (Blob)
import Web.File.File (File)
import Web.File.File as File
import Web.File.Url (createObjectURL)

type Picture = { source :: String, caption :: String }

data Found = Found String | Busy | Gone

shape :: Regex
shape = unsafeRegex "^!\\[([^\\]\\n]*)\\]\\(([^()\\s]+)\\)$" noFlags

fromText :: String -> Maybe Picture
fromText text = do
  found <- match shape (trim text)
  caption <- join (NonEmpty.index found 1)
  source <- join (NonEmpty.index found 2)
  pure { source, caption }

toText :: Picture -> String
toText { source, caption } = "![" <> caption <> "](" <> source <> ")"

tidy :: String -> String
tidy = replaceAll (Pattern "]") (Replacement ")") <<< replaceAll (Pattern "\n") (Replacement " ")

prefix :: String
prefix = "picture:"

freshSource :: Effect String
freshSource = (prefix <> _) <$> stamp 4

shown :: Ref (Object String)
shown = unsafePerformEffect (Ref.new Object.empty)

busy :: Ref (Object Boolean)
busy = unsafePerformEffect (Ref.new Object.empty)

type Waiting = { next :: Int, effects :: Map Int { source :: String, effect :: Effect Unit } }

listeners :: Ref Waiting
listeners = unsafePerformEffect (Ref.new { next: 0, effects: Map.empty })

shelf :: String
shelf = "lainbit-pictures"

addressOf :: String -> String
addressOf source = "/pictures/" <> fromMaybe source (stripPrefix (Pattern prefix) source)

keep :: String -> File -> Aff Unit
keep source file = do
  liftEffect (Ref.modify_ (Object.insert source true) busy)
  blob <- shrink 1600.0 file
  liftEffect (Ref.modify_ (Object.delete source) busy)
  liftEffect (remember source blob)
  Cache.put shelf (addressOf source) blob

remember :: String -> Blob -> Effect Unit
remember source blob = do
  url <- createObjectURL blob
  Ref.modify_ (Object.insert source url) shown
  { effects } <- Ref.read listeners
  for_ effects \listener -> when (listener.source == source) listener.effect

look :: String -> Aff Found
look source
  | take (length prefix) source /= prefix = pure (Found source)
  | otherwise = do
      known <- liftEffect (Object.lookup source <$> Ref.read shown)
      waiting <- liftEffect (Object.member source <$> Ref.read busy)
      case known of
        Just url -> pure (Found url)
        Nothing | waiting -> pure Busy
        Nothing -> do
          tried <- attempt do
            found <- Cache.match shelf (addressOf source)
            for found \blob -> liftEffect do
              remember source blob
              Object.lookup source <$> Ref.read shown
          pure case tried of
            Right (Just (Just url)) -> Found url
            _ -> Gone

hearKept :: String -> Effect Unit -> Effect (Effect Unit)
hearKept source effect = do
  { next } <- Ref.modify (\current -> current { next = current.next + 1, effects = Map.insert current.next { source, effect } current.effects }) listeners
  pure (Ref.modify_ (\current -> current { effects = Map.delete (next - 1) current.effects }) listeners)

choose :: Boolean -> (File -> Effect Unit) -> Effect Unit
choose isCamera = pick { accept: "image/*", capture: if isCamera then Just "environment" else Nothing }

imageIn :: Event -> Maybe File
imageIn event = Array.find isImage (pastedFiles event)
  where
  isImage file = maybe false (\(MediaType kind) -> take 6 kind == "image/") (File.type_ file)
