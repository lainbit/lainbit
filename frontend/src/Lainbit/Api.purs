module Lainbit.Api
  ( run
  , roadmap
  , updateTopic
  , pages
  , page
  , savePage
  , renamePage
  , removePage
  , dueCards
  , review
  , takeBack
  , ahead
  , more
  , stats
  , touch
  ) where

import Prelude

import Control.Promise (toAffE)
import Data.Argonaut.Core (Json, stringify)
import Data.Argonaut.Decode (class DecodeJson, decodeJson, parseJson, printJsonDecodeError)
import Data.Argonaut.Encode (encodeJson)
import Data.Either (Either(..))
import Data.Foldable (for_)
import Data.Maybe (Maybe(..))
import Data.MediaType.Common (applicationJSON)
import Data.Nullable (toNullable)
import Effect (Effect)
import Effect.Aff (Aff, error, message, runAff_, throwError)
import Effect.Class (liftEffect)
import Effect.Uncurried (runEffectFn3)
import Lainbit.Browser (call, get, page, set, thing) as Browser
import Lainbit.Device as Device
import Lainbit.Route (encodeSegment)
import Foreign.Object as Object
import Web.File.Blob as Blob
import Lainbit.Types (Ahead, Block, Card, Grade, Page, PageInfo, Roadmap, Stats, TopicUpdate, gradeName)

run :: forall a. (String -> Effect Unit) -> Aff a -> (a -> Effect Unit) -> Effect Unit
run onError request onSuccess = runAff_ finish request
  where
  finish = case _ of
    Left e -> onError (message e)
    Right a -> onSuccess a

roadmap :: Aff Roadmap
roadmap = send "GET" "/api/roadmap" Nothing

updateTopic :: String -> TopicUpdate -> Aff Roadmap
updateTopic slug update = send "PUT" ("/api/topics/" <> encodeSegment slug) (Just (encodeJson update))

pages :: Aff (Array PageInfo)
pages = send "GET" "/api/pages" Nothing

page :: String -> Aff Page
page name = send "GET" ("/api/pages/" <> encodeSegment name) Nothing

savePage :: String -> Array Block -> Aff PageInfo
savePage name blocks = send "PUT" ("/api/pages/" <> encodeSegment name) (Just (encodeJson blocks))

renamePage :: String -> String -> Aff (Array PageInfo)
renamePage name to = send "POST" ("/api/pages/" <> encodeSegment name <> "/rename") (Just (encodeJson { to }))

removePage :: String -> Aff (Array PageInfo)
removePage name = send "DELETE" ("/api/pages/" <> encodeSegment name) Nothing

dueCards :: Aff (Array Card)
dueCards = send "GET" "/api/review" Nothing

review :: String -> Grade -> Aff Int
review cardId grade = send "POST" "/api/review" (Just (encodeJson { cardId, grade: gradeName grade }))

takeBack :: String -> Aff Int
takeBack cardId = send "POST" "/api/review/undo" (Just (encodeJson { cardId }))

ahead :: Aff Ahead
ahead = send "GET" "/api/review/ahead" Nothing

more :: Aff (Array Card)
more = send "POST" "/api/review/more" (Just (encodeJson {}))

stats :: Aff Stats
stats = send "GET" "/api/stats" Nothing

touch :: Aff Int
touch = send "POST" "/api/activity" (Just (encodeJson {}))

send :: forall a. DecodeJson a => String -> String -> Maybe Json -> Aff a
send method path body = do
  let content = map stringify body
  raw <- if Device.active then toAffE (runEffectFn3 Device.request method path (toNullable content)) else fetched method path content
  case parseJson raw >>= decodeJson of
    Left e -> throwError (error (printJsonDecodeError e))
    Right a -> pure a

fetched :: String -> String -> Maybe String -> Aff String
fetched method path body = do
  options <- liftEffect do
    let options = Browser.thing (Object.singleton "method" method)
    for_ body \content -> do
      Browser.set "body" content options
      Browser.set "headers" (Object.singleton "Content-Type" "application/json") options
      Browser.set "keepalive" (Blob.size (Blob.fromString content applicationJSON) < keepaliveLimit) options
    pure options
  response <- toAffE (Browser.call "fetch" [ Browser.thing path, options ] Browser.page)
  text <- toAffE (Browser.call "text" [] response)
  isOk <- liftEffect (Browser.get "ok" response)
  status <- liftEffect (Browser.get "status" response)
  if isOk then pure text
  else throwError (error (if text == "" then "Erro HTTP " <> show (status :: Int) else text))

keepaliveLimit :: Number
keepaliveLimit = 60000.0
