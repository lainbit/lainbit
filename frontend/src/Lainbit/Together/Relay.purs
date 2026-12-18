module Lainbit.Together.Relay (Relay, relays, warm) where

import Prelude

import Control.Alt ((<|>))
import Control.Parallel (parallel, sequential)
import Data.Argonaut.Decode (decodeJson, parseJson)
import Data.Either (Either(..), hush)
import Data.Maybe (Maybe(..), fromMaybe)
import Effect (Effect)
import Effect.Aff (Aff, Fiber, Milliseconds(..), attempt, delay, joinFiber, launchAff)
import Effect.Class (liftEffect)
import Effect.Ref (Ref)
import Effect.Ref as Ref
import Effect.Unsafe (unsafePerformEffect)
import Fetch (Method(..), fetch)
import Lainbit.Global as Global

type Relay = { urls :: Array String, username :: String, credential :: String }

type Asked = { at :: Number, answer :: Fiber (Array Relay) }

asked :: Ref (Maybe Asked)
asked = unsafePerformEffect (Ref.new Nothing)

warm :: Effect Unit
warm = void start

relays :: Aff (Array Relay)
relays = liftEffect start >>= joinFiber

start :: Effect (Fiber (Array Relay))
start = do
  moment <- Global.now
  Ref.read asked >>= case _ of
    Just { at, answer } | moment - at < 600000.0 -> pure answer
    _ -> do
      answer <- launchAff (sequential (parallel request <|> parallel ([] <$ delay (Milliseconds 2500.0))))
      Ref.write (Just { at: moment, answer }) asked
      pure answer

request :: Aff (Array Relay)
request = attempt load <#> case _ of
  Right found -> found
  Left _ -> []
  where
  load = do
    response <- fetch "/api/relay" { method: POST }
    if not response.ok then pure []
    else response.text <#> \text -> fromMaybe [] (hush (parseJson text >>= decodeJson))
