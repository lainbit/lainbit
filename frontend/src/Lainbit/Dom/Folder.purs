module Lainbit.Dom.Folder (Folder, Access(..), isSupported, name, pick, saved, forget, access, ask, write, remove) where

import Prelude

import Control.Promise (Promise, toAffE)
import Data.Maybe (Maybe)
import Data.Nullable (Nullable, toMaybe)
import Effect (Effect)
import Effect.Aff (Aff)

foreign import data Folder :: Type

data Access = Granted | Prompted | Denied

derive instance Eq Access

foreign import isSupported :: Effect Boolean

foreign import name :: Folder -> String

foreign import pickImpl :: Effect (Promise (Nullable Folder))

foreign import savedImpl :: Effect (Promise (Nullable Folder))

foreign import forgetImpl :: Effect (Promise Unit)

foreign import accessImpl :: Folder -> Effect (Promise String)

foreign import askImpl :: Folder -> Effect (Promise Boolean)

foreign import writeImpl :: Folder -> String -> String -> Effect (Promise Unit)

foreign import removeImpl :: Folder -> String -> Effect (Promise Unit)

pick :: Aff (Maybe Folder)
pick = toMaybe <$> toAffE pickImpl

saved :: Aff (Maybe Folder)
saved = toMaybe <$> toAffE savedImpl

forget :: Aff Unit
forget = toAffE forgetImpl

access :: Folder -> Aff Access
access folder = toAffE (accessImpl folder) <#> case _ of
  "granted" -> Granted
  "prompt" -> Prompted
  _ -> Denied

ask :: Folder -> Aff Boolean
ask folder = toAffE (askImpl folder)

write :: Folder -> String -> String -> Aff Unit
write folder path text = toAffE (writeImpl folder path text)

remove :: Folder -> String -> Aff Unit
remove folder path = toAffE (removeImpl folder path)
