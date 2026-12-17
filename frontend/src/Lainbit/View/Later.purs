module Lainbit.View.Later (later) where

import Prelude

import Control.Promise (Promise, toAffE)
import Data.Maybe (Maybe(..), isJust, maybe)
import Effect (Effect)
import Effect.Aff (launchAff_)
import Effect.Class (liftEffect)
import Effect.Ref as Ref
import Effect.Unsafe (unsafePerformEffect)
import React.Basic (JSX)
import React.Basic.Hooks (component, useEffect, useState', (/\))
import React.Basic.Hooks as React

later :: forall made props. String -> JSX -> (made -> props -> JSX) -> Effect (Promise (Effect made)) -> Effect (props -> JSX)
later name waiting use load = do
  made <- Ref.new Nothing
  let
    build maker = do
      found <- Ref.read made
      case found of
        Just view -> pure view
        Nothing -> do
          view <- use <$> maker
          Ref.write (Just view) made
          pure view
  component name \props -> React.do
    shown /\ setShown <- useState' (unsafePerformEffect (Ref.read made))

    useEffect (isJust shown) do
      unless (isJust shown) $ launchAff_ do
        maker <- toAffE load
        view <- liftEffect (build maker)
        liftEffect (setShown (Just view))
      pure (pure unit)

    pure (maybe waiting (_ $ props) shown)
