module Lainbit.Door (main) where

import Prelude

import Data.Array as Array
import Data.Maybe (Maybe(..))
import Data.String (Pattern(..), stripPrefix)
import Data.Traversable (traverse)
import Effect (Effect)
import Web.HTML (window)
import Web.HTML.Location as Location
import Web.HTML.Window as Window
import Web.Storage.Storage as Storage

main :: Effect Unit
main = do
  place <- window
  location <- Window.location place
  hash <- Location.hash location
  returning <- studied place
  when (hash /= "" || returning) (Location.replace ("/app" <> hash) location)

studied :: Window.Window -> Effect Boolean
studied place = do
  storage <- Window.localStorage place
  amount <- Storage.length storage
  if amount == 0 then pure false
  else do
    names <- traverse (\index -> Storage.key index storage) (Array.range 0 (amount - 1))
    pure (Array.any ours names)
  where
  ours = case _ of
    Just name -> stripPrefix (Pattern "lainbit.") name /= Nothing
    Nothing -> false
