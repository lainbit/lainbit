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
import Effect.Uncurried (EffectFn2, EffectFn3, runEffectFn2, runEffectFn3)
import Unsafe.Coerce (unsafeCoerce)
import Web.Event.Event (EventType(..))
import Web.Event.EventTarget (addEventListener, eventListener, removeEventListener)

foreign import data Thing :: Type
foreign import page :: Thing
foreign import getImpl :: EffectFn2 String Thing Thing
foreign import setImpl :: EffectFn3 String Thing Thing Unit
foreign import callImpl :: EffectFn3 String (Array Thing) Thing Thing

thing :: forall a. a -> Thing
thing = unsafeCoerce

the :: forall a. Thing -> a
the = unsafeCoerce

get :: forall a. String -> Thing -> Effect a
get name from = the <$> runEffectFn2 getImpl name from

find :: forall a. String -> Thing -> Effect (Maybe a)
find name from = toMaybe <$> get name from

set :: forall a. String -> a -> Thing -> Effect Unit
set name value = runEffectFn3 setImpl name (thing value)

call :: forall a. String -> Array Thing -> Thing -> Effect a
call name values on = the <$> runEffectFn3 callImpl name values on

run :: String -> Array Thing -> Thing -> Effect Unit
run name values on = void (runEffectFn3 callImpl name values on)

make :: String -> Array Thing -> Effect Thing
make name values = get name page >>= \kind -> construct kind values

construct :: Thing -> Array Thing -> Effect Thing
construct kind values = get "Reflect" page >>= call "construct" [ kind, thing values ]

hear :: String -> Boolean -> Thing -> (Thing -> Effect Unit) -> Effect (Effect Unit)
hear name early on effect = do
  listener <- eventListener (effect <<< thing)
  addEventListener (EventType name) listener early (the on)
  pure (removeEventListener (EventType name) listener early (the on))
