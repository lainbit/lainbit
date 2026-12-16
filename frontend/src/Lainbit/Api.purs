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

import Control.Promise (Promise, toAffE)
import Data.Argonaut.Core (Json, stringify)
import Data.Argonaut.Decode (class DecodeJson, decodeJson, parseJson, printJsonDecodeError)
import Data.Argonaut.Encode (encodeJson)
import Data.Either (Either(..))
import Data.Maybe (Maybe(..))
import Data.Nullable (Nullable, toNullable)
import Effect (Effect)
import Effect.Aff (Aff, error, message, runAff_, throwError)
import Lainbit.Device as Device
import Lainbit.Route (encodeSegment)
import Lainbit.Types (Ahead, Block, Card, Grade, Page, PageInfo, Roadmap, Stats, TopicUpdate, gradeName)
import Lainbit.Words.App (words)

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
  answer <- if Device.active then Right <$> Device.request method path body else parseJson <$> fetched method path (map stringify body)
  case answer >>= decodeJson of
    Left e -> throwError (error (printJsonDecodeError e))
    Right a -> pure a

foreign import sendImpl :: String -> String -> Nullable String -> Effect (Promise { ok :: Boolean, status :: Int, text :: String })

fetched :: String -> String -> Maybe String -> Aff String
fetched method path body = do
  { ok, status, text } <- toAffE (sendImpl method path (toNullable body))
  if ok then pure text
  else throwError (error (if text == "" then words.httpError status else text))
