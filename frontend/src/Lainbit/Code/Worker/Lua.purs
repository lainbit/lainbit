module Lainbit.Code.Worker.Lua (main) where

import Prelude

import Data.Array as Array
import Data.Either (Either(..))
import Data.Int as Int
import Data.Maybe (Maybe(..))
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
import Effect.Unsafe (unsafePerformEffect)
import Lainbit.Code.Worker (blank, cells, emit, listen, post)

source :: String
source = "https://cdn.jsdelivr.net/npm/fengari-web@0.1.4/dist/fengari-web.js"

foreign import data Lua :: Type

foreign import data State :: Type

foreign import prepareImpl :: String -> Effect Lua

foreign import okOf :: Lua -> Int

foreign import height :: Lua -> State -> Effect Int

foreign import pop :: Lua -> State -> Int -> Effect Unit

foreign import settle :: Lua -> State -> Int -> Effect Unit

foreign import textAt :: Lua -> State -> Int -> Effect String

foreign import fresh :: Lua -> (Array String -> Effect Unit) -> Effect State

foreign import load :: Lua -> State -> String -> Effect Int

foreign import call :: Lua -> State -> Effect Int

foreign import close :: Lua -> State -> Effect Unit

engine :: Ref (Maybe Lua)
engine = unsafePerformEffect (Ref.new Nothing)

printed :: Array String -> Effect Unit
printed parts = emit blank { text = joinWith "\t" parts <> "\n" }

runCell :: Lua -> State -> String -> Effect Unit
runCell it state code = do
  base <- height it state
  let
    lines = split (Pattern "\n") (replace (unsafeRegex "\\s+$" noFlags) "" code)
    tail = joinWith "\n" (Array.dropEnd 1 lines <> map ("return " <> _) (Array.takeEnd 1 lines))
    attempts = [ "return " <> code, tail, code ]
  status <- Array.foldM
    ( \found attempt ->
        if found == ok then pure found
        else do
          when (found /= -1) (pop it state 1)
          load it state attempt
    )
    (-1)
    attempts
  outcome <-
    if status == ok then call it state
    else pure status
  if outcome /= ok then do
    message <- textAt it state (-1)
    settle it state base
    emit case match place message of
      Just groups | Just (Just found) <- NonEmpty.index groups 0, Just (Just number) <- NonEmpty.index groups 1 ->
        blank { kind = "error", text = String.drop (String.length found) message, line = fromNumber number }
      _ -> blank { kind = "error", text = message }
  else do
    after <- height it state
    values <- Ref.new []
    forE (base + 1) (after + 1) \at -> textAt it state at >>= \part -> Ref.modify_ (flip Array.snoc part) values
    settle it state base
    found <- Ref.read values
    unless (Array.null found) (emit blank { kind = "value", text = joinWith "\t" found })
  where
  ok = okOf it
  place = unsafeRegex "^cell:(\\d+): " noFlags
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
      result <- try (prepareImpl source)
      case result of
        Right found -> Just found <$ Ref.write (Just found) engine
        Left _ -> Nothing <$ post { "type": "broken" }
  case loaded of
    Nothing -> pure unit
    Just it -> do
      liftEffect (post { "type": "running" })
      state <- liftEffect (fresh it printed)
      cells message.cells \code -> liftEffect (runCell it state code)
      liftEffect do
        close it state
        post { "type": "done" }
