module Lainbit.Together.Pass
  ( Pair
  , Pass
  , Prints
  , Proof
  , Step
  , Vow(..)
  , accepted
  , admit
  , decode
  , encode
  , found
  , isGuarded
  , isInside
  , prove
  , proves
  , recall
  , vouches
  ) where

import Prelude

import Control.Promise (Promise, toAffE)
import Data.Argonaut.Core (stringify)
import Data.Argonaut.Decode (decodeJson, parseJson)
import Data.Argonaut.Encode (encodeJson)
import Data.Array as Array
import Data.Either (either, hush)
import Data.Maybe (Maybe(..), fromMaybe)
import Data.Nullable (Nullable, toMaybe)
import Data.String as String
import Effect (Effect)
import Effect.Aff (Aff, attempt)
import Effect.Class (liftEffect)
import Lainbit.Dom.Bytes (Bytes)
import Lainbit.Dom.Bytes as Bytes

foreign import data Pair :: Type

type Step = { key :: String, seal :: String }

type Pass = { code :: String, pair :: Pair, key :: String, chain :: Array Step }

type Prints = { mine :: String, theirs :: String }

type Proof = { key :: String, seal :: String, chain :: Array Step, name :: String, tone :: String }

data Vow = Shown Proof | Granted (Array Step)

type Saved = { pair :: Pair, chain :: String }

foreign import forgeImpl :: Effect (Promise Pair)

foreign import publicImpl :: Pair -> Effect (Promise Bytes)

foreign import signImpl :: Pair -> Bytes -> Effect (Promise Bytes)

foreign import checkImpl :: Bytes -> Bytes -> Bytes -> Effect (Promise Boolean)

foreign import spellImpl :: Int -> Bytes -> Effect (Promise String)

foreign import recallImpl :: String -> Effect (Promise (Nullable Saved))

foreign import keepImpl :: String -> Saved -> Effect (Promise Unit)

codeSize :: Int
codeSize = 20

longest :: Int
longest = 20

isGuarded :: String -> Boolean
isGuarded code = String.length code >= codeSize

isInside :: Pass -> Boolean
isInside { code, chain } = not (isGuarded code) || not (Array.null chain)

found :: Aff Pass
found = do
  { pair, key } <- forge
  code <- codeOf key
  let pass = { code, pair, key, chain: [ { key, seal: "" } ] }
  keep pass
  pure pass

recall :: String -> Aff Pass
recall code
  | not (isGuarded code) = forge <#> \{ pair, key } -> { code, pair, key, chain: [] }
  | otherwise = do
      saved <- either (const Nothing) toMaybe <$> attempt (toAffE (recallImpl code))
      case saved of
        Just { pair, chain } -> do
          key <- nameOf pair
          pure { code, pair, key, chain: fromMaybe [] (hush (parseJson chain >>= decodeJson)) }
        Nothing -> do
          { pair, key } <- forge
          let pass = { code, pair, key, chain: [] }
          keep pass
          pure pass

accepted :: Array Step -> Pass -> Aff (Maybe Pass)
accepted chain pass = do
  isValid <- vouches pass.code pass.key chain
  if not isValid then pure Nothing
  else do
    let next = pass { chain = chain }
    keep next
    pure (Just next)

admit :: String -> Pass -> Aff (Array Step)
admit key pass = do
  seal <- sign pass.pair (entry pass.code key)
  pure (Array.snoc pass.chain { key, seal })

prove :: Prints -> { name :: String, tone :: String } -> Pass -> Aff Proof
prove prints { name, tone } { code, pair, key, chain } = do
  seal <- sign pair (greeting code prints)
  pure { key, seal, chain, name, tone }

proves :: String -> Prints -> Proof -> Aff Boolean
proves code { mine, theirs } { key, seal } = check key seal (greeting code { mine: theirs, theirs: mine })

vouches :: String -> String -> Array Step -> Aff Boolean
vouches code key chain = case Array.head chain, Array.last chain of
  Just founder, Just end | end.key == key && Array.length chain <= longest -> do
    spelled <- codeOf founder.key
    if spelled /= code then pure false
    else Array.foldM (\isGood { before, step } -> if isGood then check before.key step.seal (entry code step.key) else pure false) true
      (Array.zipWith { before: _, step: _ } chain (Array.drop 1 chain))
  _, _ -> pure false

entry :: String -> String -> String
entry code key = "lainbit:entry:" <> code <> ":" <> key

greeting :: String -> Prints -> String
greeting code { mine, theirs } = "lainbit:greeting:" <> code <> ":" <> mine <> ":" <> theirs

encode :: Vow -> String
encode = stringify <<< case _ of
  Shown proof -> encodeJson { kind: "proof", proof }
  Granted chain -> encodeJson { kind: "grant", chain }

decode :: String -> Maybe Vow
decode text
  | String.length text > 8000 = Nothing
  | otherwise = do
      json <- hush (parseJson text)
      { kind } :: { kind :: String } <- hush (decodeJson json)
      case kind of
        "proof" -> do
          { proof } :: { proof :: Proof } <- hush (decodeJson json)
          pure (Shown proof)
        "grant" -> do
          { chain } :: { chain :: Array Step } <- hush (decodeJson json)
          pure (Granted chain)
        _ -> Nothing

forge :: Aff { pair :: Pair, key :: String }
forge = do
  pair <- toAffE forgeImpl
  key <- nameOf pair
  pure { pair, key }

nameOf :: Pair -> Aff String
nameOf pair = toAffE (publicImpl pair) >>= liftEffect <<< Bytes.toBase64Url

codeOf :: String -> Aff String
codeOf key = liftEffect (Bytes.encode ("lainbit:founder:" <> key)) >>= toAffE <<< spellImpl codeSize

keep :: Pass -> Aff Unit
keep { code, pair, chain } = void (attempt (toAffE (keepImpl code { pair, chain: stringify (encodeJson chain) })))

sign :: Pair -> String -> Aff String
sign pair text = do
  plain <- liftEffect (Bytes.encode text)
  toAffE (signImpl pair plain) >>= liftEffect <<< Bytes.toBase64Url

check :: String -> String -> String -> Aff Boolean
check key seal text = either (const false) identity <$> attempt do
  whose <- liftEffect (Bytes.fromBase64Url key)
  given <- liftEffect (Bytes.fromBase64Url seal)
  plain <- liftEffect (Bytes.encode text)
  toAffE (checkImpl whose given plain)
