module Lainbit.Together.Tracker (Heard(..), Offer, Place, announce, answer, hear) where

import Prelude

import Data.Argonaut.Core (Json, stringify)
import Data.Argonaut.Decode (class DecodeJson, JsonDecodeError, decodeJson, parseJson)
import Data.Argonaut.Encode (encodeJson)
import Data.Array as Array
import Control.Alt ((<|>))
import Data.Either (Either, hush)
import Data.Maybe (Maybe(..))

type Place = { swarm :: String, self :: String }

type Offer = { id :: String, sealed :: String }

data Heard
  = Offered { peer :: String, id :: String, sealed :: String }
  | Answered { peer :: String, id :: String, sealed :: String }

type Description = { type :: String, sdp :: String }

announce :: Place -> Boolean -> Array Offer -> String
announce { swarm, self } isFirst offers = stringify
  if isFirst then encodeJson { action, info_hash: swarm, peer_id: self, numwant, uploaded: 0, downloaded: 0, left: 1, offers: described, event: "started" }
  else encodeJson { action, info_hash: swarm, peer_id: self, numwant, uploaded: 0, downloaded: 0, left: 1, offers: described }
  where
  numwant = Array.length offers
  described = map (\offer -> { offer_id: offer.id, offer: { type: "offer", sdp: offer.sealed } }) offers

answer :: Place -> { peer :: String, id :: String, sealed :: String } -> String
answer { swarm, self } { peer, id, sealed } = stringify
  (encodeJson { action, info_hash: swarm, peer_id: self, to_peer_id: peer, offer_id: id, answer: { type: "answer", sdp: sealed } })

hear :: Place -> String -> Maybe Heard
hear { swarm, self } text = do
  json <- hush (parseJson text)
  { info_hash, peer_id, offer_id } <- hush (decoded json :: Either JsonDecodeError { info_hash :: String, peer_id :: String, offer_id :: String })
  if info_hash /= swarm || peer_id == self then Nothing
  else offered peer_id offer_id json <|> answered peer_id offer_id json
  where
  offered peer id json = do
    { offer } <- hush (decoded json :: Either JsonDecodeError { offer :: Description })
    pure (Offered { peer, id, sealed: offer.sdp })
  answered peer id json = do
    found <- hush (decoded json :: Either JsonDecodeError { answer :: Description })
    pure (Answered { peer, id, sealed: found.answer.sdp })

decoded :: forall a. DecodeJson a => Json -> Either JsonDecodeError a
decoded = decodeJson

action :: String
action = "announce"
