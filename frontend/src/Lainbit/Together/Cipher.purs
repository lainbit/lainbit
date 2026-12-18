module Lainbit.Together.Cipher (Key, randomCode, fingerprint, key, seal, open) where

import Prelude

import Control.Promise (Promise, toAffE)
import Effect (Effect)
import Effect.Aff (Aff)
import Effect.Class (liftEffect)
import Lainbit.Dom.Bytes (Bytes)
import Lainbit.Dom.Bytes as Bytes

foreign import data Key :: Type

foreign import randomCode :: Int -> Effect String

foreign import fingerprintImpl :: String -> Effect (Promise String)

foreign import keyImpl :: String -> Effect (Promise Key)

foreign import sealImpl :: Key -> Bytes -> Effect (Promise Bytes)

foreign import openImpl :: Key -> Bytes -> Effect (Promise Bytes)

fingerprint :: String -> Aff String
fingerprint = toAffE <<< fingerprintImpl

key :: String -> Aff Key
key = toAffE <<< keyImpl

seal :: Key -> String -> Aff String
seal secret text = do
  plain <- liftEffect (Bytes.encode text)
  sealed <- toAffE (sealImpl secret plain)
  liftEffect (Bytes.toBase64Url sealed)

open :: Key -> String -> Aff String
open secret code = do
  sealed <- liftEffect (Bytes.fromBase64Url code)
  plain <- toAffE (openImpl secret sealed)
  liftEffect (Bytes.decode plain)
