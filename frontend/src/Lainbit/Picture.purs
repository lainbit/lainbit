module Lainbit.Picture
  ( Picture
  , Found(..)
  , fromText
  , toText
  , freshSource
  , keep
  , look
  , hearKept
  , choose
  , imageIn
  ) where

import Prelude

import Control.Promise (toAffE)
import Data.Array as Array
import Data.Array.NonEmpty as NonEmpty
import Data.Either (Either(..))
import Data.Int (round, toNumber)
import Data.Maybe (Maybe(..), fromMaybe)
import Data.Nullable (Nullable, toMaybe)
import Data.String (Pattern(..), drop, length, stripPrefix, take, trim)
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
import Lainbit.Browser (Thing, call, find, get, hear, make, page, run, set, thing)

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

prefix :: String
prefix = "picture:"

freshSource :: Effect String
freshSource = do
  moment <- get "Date" page >>= call "now" []
  luck <- get "Math" page >>= call "random" []
  stamp <- call "toString" [ thing 36 ] (thing (moment :: Number))
  noise <- call "toString" [ thing 36 ] (thing (luck :: Number))
  pure (prefix <> stamp <> take 4 (drop 2 noise))

shown :: Ref (Object String)
shown = unsafePerformEffect (Ref.new Object.empty)

busy :: Ref (Object Boolean)
busy = unsafePerformEffect (Ref.new Object.empty)

addressOf :: String -> String
addressOf source = "/pictures/" <> fromMaybe source (stripPrefix (Pattern prefix) source)

shelf :: Aff Thing
shelf = do
  caches <- liftEffect (get "caches" page)
  toAffE (call "open" [ thing "lainbit-pictures" ] caches)

keep :: String -> Thing -> Aff Unit
keep source file = do
  liftEffect (Ref.modify_ (Object.insert source true) busy)
  bitmap :: Thing <- toAffE (call "createImageBitmap" [ file ] page)
  width :: Number <- liftEffect (get "width" bitmap)
  height :: Number <- liftEffect (get "height" bitmap)
  let
    scale = min 1.0 (1600.0 / max 1.0 (max width height))
    wide = round (width * scale)
    tall = round (height * scale)
  canvas <- liftEffect (make "OffscreenCanvas" [ thing wide, thing tall ])
  liftEffect do
    context :: Thing <- call "getContext" [ thing "2d" ] canvas
    run "drawImage" [ bitmap, thing 0, thing 0, thing (toNumber wide), thing (toNumber tall) ] context
    run "close" [] bitmap
  blob :: Thing <- toAffE (call "convertToBlob" [ thing { type: "image/webp", quality: 0.84 } ] canvas)
  liftEffect (Ref.modify_ (Object.delete source) busy)
  liftEffect (remember source blob)
  box <- shelf
  response <- liftEffect (make "Response" [ blob ])
  void (attempt (toAffE (call "put" [ thing (addressOf source), response ] box) :: Aff Thing))

remember :: String -> Thing -> Effect Unit
remember source blob = do
  url <- get "URL" page >>= call "createObjectURL" [ blob ]
  Ref.modify_ (Object.insert source url) shown
  event <- make "CustomEvent" [ thing "lainbit-picture", thing { detail: source } ]
  run "dispatchEvent" [ event ] page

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
            box <- shelf
            found :: Nullable Thing <- toAffE (call "match" [ thing (addressOf source) ] box)
            for (toMaybe found) \response -> do
              blob <- toAffE (call "blob" [] response)
              liftEffect (remember source blob)
              liftEffect (Object.lookup source <$> Ref.read shown)
          pure case tried of
            Right (Just (Just url)) -> Found url
            _ -> Gone

hearKept :: String -> Effect Unit -> Effect (Effect Unit)
hearKept source effect = hear "lainbit-picture" false page \event -> do
  detail <- get "detail" event
  when (detail == source) effect

choose :: Boolean -> (Thing -> Effect Unit) -> Effect Unit
choose isCamera picked = do
  document <- get "document" page
  input <- call "createElement" [ thing "input" ] document
  set "type" "file" input
  set "accept" "image/*" input
  when isCamera (set "capture" "environment" input)
  void $ hear "change" false input \_ -> do
    files <- get "files" input
    first :: Nullable Thing <- call "item" [ thing 0 ] files
    for_ (toMaybe first) picked
  run "click" [] input

imageIn :: Thing -> Effect (Maybe Thing)
imageIn event = do
  transfer <- find "clipboardData" event
  case transfer of
    Nothing -> pure Nothing
    Just carried -> do
      files <- get "files" carried
      count :: Int <- get "length" files
      found <- for (Array.range 0 (count - 1)) \index -> do
        file <- call "item" [ thing index ] files
        kind :: String <- get "type" file
        pure (if take 6 kind == "image/" then Just file else Nothing)
      pure (if count == 0 then Nothing else Array.head (Array.catMaybes found))
