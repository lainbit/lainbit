module Lainbit.Preferences
  ( loadCourse
  , keepCourse
  , loadSidebarHidden
  , keepSidebarHidden
  , loadTipHidden
  , hideTip
  , loadOpen
  , keepOpen
  , loadRecent
  , keepRecent
  ) where

import Prelude

import Data.Array as Array
import Data.Maybe (Maybe(..), maybe)
import Data.String (Pattern(..), joinWith, split)
import Effect (Effect)
import Lainbit.Storage as Storage
import Lainbit.Types (Course(..))

loadCourse :: Effect (Maybe Course)
loadCourse = Storage.readText courseKey <#> case _ of
  Just "computacao" -> Just Computing
  Just "civil-service" -> Just CivilService
  Just _ -> Just Enem
  Nothing -> Nothing

keepCourse :: Course -> Effect Unit
keepCourse course = Storage.writeText courseKey case course of
  Computing -> "computacao"
  Enem -> "enem"
  CivilService -> "civil-service"

loadSidebarHidden :: Effect Boolean
loadSidebarHidden = eq (Just "escondida") <$> Storage.readText sidebarKey

keepSidebarHidden :: Boolean -> Effect Unit
keepSidebarHidden hidden = Storage.writeText sidebarKey (if hidden then "escondida" else "aberta")

loadTipHidden :: Effect Boolean
loadTipHidden = eq (Just "hidden") <$> Storage.readText tipKey

hideTip :: Effect Unit
hideTip = Storage.writeText tipKey "hidden"

loadOpen :: Effect (Array String)
loadOpen = loadNames openKey

keepOpen :: Array String -> Effect Unit
keepOpen = keepNames openKey

loadRecent :: Effect (Array String)
loadRecent = loadNames recentKey

keepRecent :: Array String -> Effect Unit
keepRecent = keepNames recentKey

loadNames :: String -> Effect (Array String)
loadNames key = maybe [] (Array.filter (_ /= "") <<< split (Pattern "\n")) <$> Storage.readText key

keepNames :: String -> Array String -> Effect Unit
keepNames key = Storage.writeText key <<< joinWith "\n"

openKey :: String
openKey = "lainbit.open"

recentKey :: String
recentKey = "lainbit.recent"

tipKey :: String
tipKey = "lainbit.jotTip"

sidebarKey :: String
sidebarKey = "lainbit.sidebar"

courseKey :: String
courseKey = "lainbit.course"
