module Lainbit.Device.Backup
  ( backup
  , bringBack
  ) where

import Prelude

import Control.Alt ((<|>))
import Control.Alternative (guard)
import Control.Apply (lift2)
import Data.Argonaut.Core (Json, jsonNull, stringify, toArray, toBoolean, toObject)
import Data.Argonaut.Core as Json
import Data.Argonaut.Encode (encodeJson)
import Data.Argonaut.Parser (jsonParser)
import Data.Array as Array
import Data.Either (hush)
import Data.Foldable (for_)
import Data.Int (toNumber)
import Data.Maybe (Maybe(..), fromMaybe, isJust, maybe)
import Data.Number (floor, isFinite)
import Data.String (trim)
import Data.Traversable (traverse)
import Data.Tuple (Tuple(..))
import Effect (Effect)
import Effect.Exception (throw)
import Foreign.Object (Object)
import Foreign.Object as Object
import Lainbit.Device.Fields (list, number, record, text, value, whole)
import Lainbit.Device.Page (checkName, keyOf, linesFrom)
import Lainbit.Device.Progress as Progress
import Lainbit.Device.Store (nameLike, pageNames, readBlocks, readJson, readPage, readProgress, reviseProgress, writeBlocks, writeJson)

type Copy = { pages :: Array { name :: String, blocks :: Json }, rest :: Object Json }

backup :: Effect String
backup = do
  names <- pageNames
  pages <- traverse (\name -> (\blocks -> record [ Tuple "name" (encodeJson name), Tuple "blocks" blocks ]) <$> readBlocks name) names
  progress <- readProgress
  exam <- readJson examKey
  lessons <- readJson lessonsKey
  pure $ stringify $ record
    [ Tuple "format" (encodeJson format)
    , Tuple "pages" (encodeJson pages)
    , Tuple "progress" (Progress.toJson progress)
    , Tuple "exam" (fromMaybe jsonNull exam)
    , Tuple "lessons" (fromMaybe (Json.fromObject Object.empty) lessons)
    ]

bringBack :: String -> Effect Unit
bringBack file = case copyFrom file of
  Nothing -> throw "Esse arquivo não é uma cópia do lainbit."
  Just { pages, rest } -> do
    for_ pages bringPage
    for_ (value "progress" rest >>= Progress.fromCopy) (reviseProgress [ "topics", "activity" ] <<< Progress.merge)
    for_ (value "exam" rest >>= examFrom) joinExam
    for_ (value "lessons" rest >>= toObject) joinLessons

copyFrom :: String -> Maybe Copy
copyFrom file = do
  rest <- hush (jsonParser file) >>= toObject
  guard (text "format" rest == Just format)
  pages <- value "pages" rest >>= toArray >>= traverse pageFrom
  pure { pages, rest }

pageFrom :: Json -> Maybe { name :: String, blocks :: Json }
pageFrom json = do
  page <- toObject json
  name <- text "name" page
  blocks <- value "blocks" page
  lines <- linesFrom blocks
  guard (Array.all (isWhole <<< _.indent) lines)
  pure { name, blocks }
  where
  isWhole indent = isFinite indent && floor indent == indent

bringPage :: { name :: String, blocks :: Json } -> Effect Unit
bringPage { name, blocks } = do
  checkName name
  ownName <- nameLike name
  own <- readPage ownName
  before <- readBlocks ownName
  unless (stringify before == stringify blocks) do
    target <- if Array.all (\line -> trim line.text == "") own.lines then pure ownName else freeName name
    writeBlocks target blocks

freeName :: String -> Effect String
freeName name = do
  taken <- map keyOf <$> pageNames
  let
    base = name <> " (da cópia)"
    numbered number = if Array.elem (keyOf (candidate number)) taken then numbered (number + 1) else candidate number
    candidate number = if number == 1 then base else base <> " " <> show number
  pure (numbered 1)

examFrom :: Json -> Maybe (Object Json)
examFrom json = do
  exam <- toObject json
  guard (Array.all (\key -> isJust (Object.lookup key exam >>= toArray)) [ "exams", "minutes", "essays", "mocks" ])
  guard (Array.all (\key -> isJust (Object.lookup key exam >>= toObject)) [ "focus", "kept", "goals" ])
  guard (isJust (Object.lookup "ready" exam >>= toBoolean))
  pure exam

joinExam :: Object Json -> Effect Unit
joinExam copy = do
  saved <- readJson examKey
  writeJson examKey (Json.fromObject (Object.insert "today" jsonNull (maybe copy joined (saved >>= examFrom))))
  where
  joined own = Object.union (Object.fromFoldable changes) (if isReady own then own else copy)
    where
    changes =
      [ Tuple "kept" (Json.fromObject (Object.unionWith latest (section "kept" copy) (section "kept" own)))
      , Tuple "goals" (Json.fromObject (Object.union (section "goals" own) (section "goals" copy)))
      , Tuple "essays" (encodeJson (joinById (list "essays" own) (list "essays" copy)))
      , Tuple "mocks" (encodeJson (joinById (list "mocks" own) (list "mocks" copy)))
      ]

  isReady own = (Object.lookup "ready" own >>= toBoolean) == Just true
  section key exam = fromMaybe Object.empty (Object.lookup key exam >>= toObject)
  latest theirs mine = if fromMaybe false (lift2 (<) (lastOf mine) (lastOf theirs)) then theirs else mine
  lastOf = toObject >=> text "last"

joinById :: Array Json -> Array Json -> Array Json
joinById own copy = own <> Array.filter (\item -> not (Array.elem (idOf item) (map idOf own))) copy
  where
  idOf = toObject >=> Object.lookup "id"

joinLessons :: Object Json -> Effect Unit
joinLessons copy = do
  saved <- readJson lessonsKey
  let own = fromMaybe Object.empty (saved >>= toObject)
  writeJson lessonsKey (Json.fromObject (Object.union (Object.fromFoldable (Array.mapMaybe (joined own) (Object.toUnfoldable copy))) own))
  where
  joined own (Tuple video json) = do
    visit <- toObject json
    seconds <- whole "seconds" visit
    let
      mine = fromMaybe Object.empty (Object.lookup video own >>= toObject)
      reached = fromMaybe 0.0 (number "seconds" mine)
    pure $ Tuple video $ record
      [ Tuple "mark" (fromMaybe jsonNull (value "mark" mine <|> value "mark" visit))
      , Tuple "seconds" (encodeJson (if reached == 0.0 then toNumber seconds else reached))
      ]

format :: String
format = "lainbit-1"

examKey :: String
examKey = "lainbit.exam"

lessonsKey :: String
lessonsKey = "lainbit.lessons"
