module Lainbit.Browser
  ( Thing
  , thing
  , the
  , page
  , get
  , find
  , set
  , call
  , run
  , make
  , construct
  , hear
  ) where

import Prelude

import Data.Maybe (Maybe)
import Data.Nullable (toMaybe)
import Effect (Effect)
import Effect.Uncurried (EffectFn1, EffectFn2, EffectFn3, runEffectFn1, runEffectFn2, runEffectFn3)
import Effect.Unsafe (unsafePerformEffect)
import Foreign.Object as Object
import Foreign.Object.Unsafe (unsafeIndex)
import Unsafe.Coerce (unsafeCoerce)
import Web.Event.Event (EventType(..))
import Web.Event.EventTarget (addEventListener, eventListener, removeEventListener)

foreign import data Thing :: Type

page :: Thing
page = unsafePerformEffect do
  made <- runEffectFn1 (member "constructor" (member "constructor" (thing Object.empty)) :: EffectFn1 String Thing) "return globalThis"
  the made :: Effect Thing

member :: forall a. String -> Thing -> a
member name on = unsafeIndex (the on) name

reflect :: Thing
reflect = member "Reflect" page

boxed :: EffectFn1 Thing Thing
boxed = member "Object" page

thing :: forall a. a -> Thing
thing = unsafeCoerce

the :: forall a. Thing -> a
the = unsafeCoerce

get :: forall a. String -> Thing -> Effect a
get name from = do
  target <- runEffectFn1 boxed from
  the <$> runEffectFn2 (member "get" reflect :: EffectFn2 Thing String Thing) target name

find :: forall a. String -> Thing -> Effect (Maybe a)
find name from = toMaybe <$> get name from

set :: forall a. String -> a -> Thing -> Effect Unit
set name value on = void (runEffectFn3 (member "set" reflect :: EffectFn3 Thing String Thing Boolean) on name (thing value))

call :: forall a. String -> Array Thing -> Thing -> Effect a
call name values on = do
  method :: Thing <- get name on
  the <$> runEffectFn3 (member "apply" reflect :: EffectFn3 Thing Thing (Array Thing) Thing) method on values

run :: String -> Array Thing -> Thing -> Effect Unit
run name values on = void (call name values on :: Effect Thing)

make :: String -> Array Thing -> Effect Thing
make name values = get name page >>= \kind -> construct kind values

construct :: Thing -> Array Thing -> Effect Thing
construct kind values = runEffectFn2 (member "construct" reflect :: EffectFn2 Thing (Array Thing) Thing) kind values

hear :: String -> Boolean -> Thing -> (Thing -> Effect Unit) -> Effect (Effect Unit)
hear name early on effect = do
  listener <- eventListener (effect <<< thing)
  addEventListener (EventType name) listener early (the on)
  pure (removeEventListener (EventType name) listener early (the on))
