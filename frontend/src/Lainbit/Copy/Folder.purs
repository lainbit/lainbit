module Lainbit.Copy.Folder (Written, sync, reset) where

import Prelude

import Data.Array as Array
import Data.Foldable (for_)
import Data.Maybe (Maybe(..), fromMaybe)
import Data.Tuple (Tuple(..))
import Effect (Effect)
import Effect.Aff (Aff)
import Effect.Class (liftEffect)
import Foreign.Object (Object)
import Foreign.Object as Object
import Lainbit.Copy.Save (snapshot)
import Lainbit.Dom.Folder (Folder, remove, write)
import Lainbit.Route (todayIso)
import Lainbit.Storage (Key)
import Lainbit.Storage as Store

type Written = Object String

sync :: Folder -> Written -> Aff Written
sync folder before = do
  day <- liftEffect todayIso
  all <- liftEffect (snapshot day)
  owned <- liftEffect (fromMaybe [] <$> Store.read ownedKey)
  let now = Object.fromFoldable (map (\file -> Tuple file.path file.text) all)
  for_ all \file -> unless (Object.lookup file.path before == Just file.text) (write folder file.path file.text)
  for_ (Array.filter (\path -> not (Object.member path now)) owned) (remove folder)
  liftEffect (Store.write ownedKey (Object.keys now))
  pure now

reset :: Effect Unit
reset = Store.remove ownedKey

ownedKey :: Key (Array String)
ownedKey = Store.key "lainbit.folderFiles"
