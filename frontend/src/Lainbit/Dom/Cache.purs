module Lainbit.Dom.Cache (put, keep, match) where

import Prelude

import Control.Promise (Promise, toAffE)
import Data.Either (isRight)
import Data.Maybe (Maybe)
import Data.Nullable (Nullable, toMaybe)
import Effect (Effect)
import Effect.Aff (Aff, attempt)
import Web.File.Blob (Blob)

foreign import putImpl :: String -> String -> Blob -> Effect (Promise Unit)

foreign import matchImpl :: String -> String -> Effect (Promise (Nullable Blob))

put :: String -> String -> Blob -> Aff Unit
put name address blob = void (keep name address blob)

keep :: String -> String -> Blob -> Aff Boolean
keep name address blob = isRight <$> attempt (toAffE (putImpl name address blob))

match :: String -> String -> Aff (Maybe Blob)
match name address = toMaybe <$> toAffE (matchImpl name address)
