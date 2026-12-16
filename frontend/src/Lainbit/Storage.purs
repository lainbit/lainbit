module Lainbit.Storage
  ( Key
  , key
  , read
  , write
  , remove
  , readText
  , writeText
  , removeText
  , names
  ) where

import Prelude

import Data.Argonaut.Core (stringify)
import Data.Argonaut.Decode (class DecodeJson, decodeJson, parseJson)
import Data.Argonaut.Encode (class EncodeJson, encodeJson)
import Data.Array as Array
import Data.Either (hush)
import Data.Maybe (Maybe)
import Data.Traversable (traverse)
import Effect (Effect)
import Effect.Exception (try)
import Web.HTML (window)
import Web.HTML.Window (localStorage)
import Web.Storage.Storage (Storage)
import Web.Storage.Storage as Storage

newtype Key :: Type -> Type
newtype Key value = Key String

key :: forall value. String -> Key value
key = Key

read :: forall value. DecodeJson value => Key value -> Effect (Maybe value)
read (Key name) = do
  saved <- try (readText name)
  pure (join (hush saved) >>= \text -> hush (parseJson text >>= decodeJson))

write :: forall value. EncodeJson value => Key value -> value -> Effect Unit
write (Key name) value = writeText name (stringify (encodeJson value))

remove :: forall value. Key value -> Effect Unit
remove (Key name) = removeText name

storage :: Effect Storage
storage = window >>= localStorage

readText :: String -> Effect (Maybe String)
readText name = storage >>= Storage.getItem name

writeText :: String -> String -> Effect Unit
writeText name text = storage >>= Storage.setItem name text

removeText :: String -> Effect Unit
removeText name = storage >>= Storage.removeItem name

names :: Effect (Array String)
names = do
  all <- storage
  count <- Storage.length all
  Array.catMaybes <$> traverse (\index -> Storage.key index all) (if count == 0 then [] else Array.range 0 (count - 1))
