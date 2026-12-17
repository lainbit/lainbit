module Lainbit.Katex (math) where

import Prelude

import Control.Promise (Promise, toAffE)
import Effect (Effect)
import Effect.Aff (launchAff_)
import Effect.Class (liftEffect)
import Effect.Unsafe (unsafePerformEffect)
import React.Basic (JSX)
import React.Basic.DOM as R
import React.Basic.Hooks (Component, component, useEffect, useState', (/\))
import React.Basic.Hooks as React

foreign import isReady :: Effect Boolean

foreign import load :: Effect (Promise Unit)

foreign import renderImpl :: Boolean -> String -> String

type Props = { display :: Boolean, source :: String, className :: String }

math :: Props -> JSX
math = unsafePerformEffect mkMath

mkMath :: Component Props
mkMath = component "Math" \{ display, source, className } -> React.do
  ready /\ setReady <- useState' (unsafePerformEffect isReady)

  useEffect ready do
    unless ready (launchAff_ (toAffE load *> liftEffect (setReady true)))
    pure (pure unit)

  let
    shown = if ready then { className, dangerouslySetInnerHTML: { __html: renderImpl display source } } else { className: className <> " is-pending", dangerouslySetInnerHTML: { __html: "" } }

  pure if display then R.div shown else R.span shown
