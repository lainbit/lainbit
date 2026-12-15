module Lainbit.Code.Worker.Lua (main) where

import Prelude

import Data.Array as Array
import Data.Either (Either(..))
import Data.Int as Int
import Data.Maybe (Maybe(..))
import Data.Nullable (null)
import Data.String (Pattern(..), joinWith, split)
import Data.String as String
import Data.String.Regex (match, replace)
import Data.String.Regex.Flags (noFlags)
import Data.String.Regex.Unsafe (unsafeRegex)
import Data.Array.NonEmpty as NonEmpty
import Effect (Effect, forE)
import Effect.Aff (launchAff_)
import Effect.Class (liftEffect)
import Effect.Exception (try)
import Effect.Ref (Ref)
import Effect.Ref as Ref
import Effect.Uncurried (EffectFn1, EffectFn2, EffectFn4, mkEffectFn1, runEffectFn1, runEffectFn2, runEffectFn4)
import Effect.Unsafe (unsafePerformEffect)
import Lainbit.Browser (Thing, get, page, set, thing)
import Lainbit.Code.Worker (blank, cells, emit, listen, loadScript, post)

source :: String
source = "https://cdn.jsdelivr.net/npm/fengari-web@0.1.4/dist/fengari-web.js"

type Lua =
  { lua :: Thing
  , lauxlib :: Thing
  , lualib :: Thing
  , toLua :: EffectFn1 String Thing
  , toText :: EffectFn1 Thing String
  , ok :: Int
  , multiple :: Int
  }

engine :: Ref (Maybe Lua)
engine = unsafePerformEffect (Ref.new Nothing)

prepare :: Effect Lua
prepare = do
  set "window" page page
  loadScript source
  fengari <- get "fengari" page
  lua <- get "lua" fengari
  lauxlib <- get "lauxlib" fengari
  lualib <- get "lualib" fengari
  toLua <- get "to_luastring" fengari
  toText <- get "to_jsstring" fengari
  ok <- get "LUA_OK" lua
  multiple <- get "LUA_MULTRET" lua
  pure { lua, lauxlib, lualib, toLua, toText, ok, multiple }

with :: forall a. String -> Thing -> a
with name from = unsafePerformEffect (get name from)

text :: Lua -> Thing -> Int -> Effect String
text it state at = do
  shown <- runEffectFn2 (with "luaL_tolstring" it.lauxlib) state at
  pop it state 1
  runEffectFn1 it.toText shown

pop :: Lua -> Thing -> Int -> Effect Unit
pop it state amount = runEffectFn2 (with "lua_pop" it.lua :: EffectFn2 Thing Int Unit) state amount

height :: Lua -> Thing -> Effect Int
height it state = runEffectFn1 (with "lua_gettop" it.lua) state

fresh :: Lua -> Effect Thing
fresh it = do
  state <- runEffectFn1 (with "luaL_newstate" it.lauxlib :: EffectFn1 Unit Thing) unit
  runEffectFn1 (with "luaL_openlibs" it.lualib :: EffectFn1 Thing Unit) state
  let
    printer = mkEffectFn1 \inner -> do
      count <- height it inner
      parts <- Ref.new []
      forE 1 (count + 1) \at -> text it inner at >>= \part -> Ref.modify_ (flip Array.snoc part) parts
      joined <- joinWith "\t" <$> Ref.read parts
      emit blank { text = joined <> "\n" }
      pure 0
  runEffectFn2 (with "lua_pushjsfunction" it.lua :: EffectFn2 Thing (EffectFn1 Thing Int) Unit) state printer
  name <- runEffectFn1 it.toLua "print"
  runEffectFn2 (with "lua_setglobal" it.lua :: EffectFn2 Thing Thing Unit) state name
  pure state

load :: Lua -> Thing -> String -> Effect Int
load it state code = do
  buffer <- runEffectFn1 it.toLua code
  name <- runEffectFn1 it.toLua "=cell"
  runEffectFn4 (with "luaL_loadbuffer" it.lauxlib :: EffectFn4 Thing Thing Thing Thing Int) state buffer (thing null) name

runCell :: Lua -> Thing -> String -> Effect Unit
runCell it state code = do
  base <- height it state
  let
    lines = split (Pattern "\n") (replace (unsafeRegex "\\s+$" noFlags) "" code)
    tail = joinWith "\n" (Array.dropEnd 1 lines <> map ("return " <> _) (Array.takeEnd 1 lines))
    attempts = [ "return " <> code, tail, code ]
  status <- Array.foldM (\found attempt -> if found == it.ok then pure found else do
      when (found /= -1) (pop it state 1)
      load it state attempt) (-1) attempts
  outcome <-
    if status == it.ok then runEffectFn4 (with "lua_pcall" it.lua :: EffectFn4 Thing Int Int Int Int) state 0 it.multiple 0
    else pure status
  if outcome /= it.ok then do
    message <- text it state (-1)
    settle base
    emit case match place message of
      Just groups | Just (Just found) <- NonEmpty.index groups 0, Just (Just number) <- NonEmpty.index groups 1 ->
        blank { kind = "error", text = String.drop (String.length found) message, line = fromNumber number }
      _ -> blank { kind = "error", text = message }
  else do
    after <- height it state
    values <- Ref.new []
    forE (base + 1) (after + 1) \at -> do
      shown <- runEffectFn2 (with "luaL_tolstring" it.lauxlib) state at
      pop it state 1
      runEffectFn1 it.toText shown >>= \part -> Ref.modify_ (flip Array.snoc part) values
    settle base
    found <- Ref.read values
    unless (Array.null found) (emit blank { kind = "value", text = joinWith "\t" found })
  where
  place = unsafeRegex "^cell:(\\d+): " noFlags
  settle base = runEffectFn2 (with "lua_settop" it.lua :: EffectFn2 Thing Int Unit) state base
  fromNumber number = case Int.fromString number of
    Just line -> line
    Nothing -> 0

main :: Effect Unit
main = listen \message -> launchAff_ do
  ready <- liftEffect (Ref.read engine)
  loaded <- liftEffect case ready of
    Just found -> pure (Just found)
    Nothing -> do
      post { "type": "loading" }
      result <- try prepare
      case result of
        Right found -> Just found <$ Ref.write (Just found) engine
        Left _ -> Nothing <$ post { "type": "broken" }
  case loaded of
    Nothing -> pure unit
    Just it -> do
      liftEffect (post { "type": "running" })
      state <- liftEffect (fresh it)
      cells message.cells \code -> liftEffect (runCell it state code)
      liftEffect do
        runEffectFn1 (with "lua_close" it.lua :: EffectFn1 Thing Unit) state
        post { "type": "done" }
