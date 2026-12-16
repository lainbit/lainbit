module Lainbit.Device.Backup
  ( backup
  , bringBack
  ) where

import Prelude

import Control.Alt ((<|>))
import Control.Alternative (guard)
import Control.Apply (lift2)
import Data.Argonaut.Core (Json, jsonNull, stringify, toArray, toBoolean, toObject, toString)
import Data.Argonaut.Core as Json
import Data.Argonaut.Encode (encodeJson)
import Data.Argonaut.Parser (jsonParser)
import Data.Array as Array
import Data.Either (hush)
import Data.Foldable (foldM, foldl, for_)
import Data.Int (toNumber)
import Data.Map (Map)
import Data.Map as Map
import Data.Maybe (Maybe(..), fromMaybe, isJust, maybe)
import Data.Number (floor, isFinite)
import Data.String (Pattern(..), stripPrefix, trim)
import Data.Traversable (traverse)
import Data.Tuple (Tuple(..))
import Effect (Effect)
import Effect.Exception (throw)
import Foreign.Object (Object)
import Foreign.Object as Object
import Lainbit.Device.Fields (list, number, record, text, value, whole)
import Lainbit.Device.Page (checkName, keyOf, linesFrom)
import Lainbit.Device.Progress as Progress
import Lainbit.Words.Copy (words)
import Lainbit.Device.Store (pageNames, readBlocks, readJson, readPage, readProgress, reviseProgress, writeBlocks, writeJson)

type Copy = { pages :: Array { name :: String, blocks :: Json }, rest :: Object Json }

backup :: Effect String
backup = do
  names <- pageNames
  pages <- traverse (\name -> (\blocks -> record [ Tuple "name" (encodeJson name), Tuple "blocks" blocks ]) <$> readBlocks name) names
  progress <- readProgress
  exam <- readJson examKey
  lessons <- readJson lessonsKey
  answers <- readJson answersKey
  pure $ stringify $ record
    [ Tuple "format" (encodeJson format)
    , Tuple "pages" (encodeJson pages)
    , Tuple "progress" (Progress.toJson progress)
    , Tuple "exam" (fromMaybe jsonNull exam)
    , Tuple "lessons" (fromMaybe (Json.fromObject Object.empty) lessons)
    , Tuple "answers" (fromMaybe (Json.fromObject Object.empty) answers)
    ]

bringBack :: String -> Effect Unit
bringBack file = case copyFrom file of
  Nothing -> throw words.notACopy
  Just { pages, rest } -> do
    names <- pageNames
    void (foldM bringPage (Map.fromFoldable (map (\name -> Tuple (keyOf name) name) (Array.reverse names))) pages)
    for_ (value "progress" rest >>= Progress.fromCopy) (reviseProgress [ "topics", "activity" ] <<< Progress.merge)
    for_ (value "exam" rest >>= examFrom) joinExam
    for_ (value "lessons" rest >>= toObject) joinLessons
    for_ (value "answers" rest >>= toObject) joinAnswers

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

bringPage :: Map String String -> { name :: String, blocks :: Json } -> Effect (Map String String)
bringPage names { name, blocks } = do
  checkName name
  let ownName = fromMaybe name (Map.lookup (keyOf name) names)
  own <- readPage ownName
  before <- readBlocks ownName
  if isSame before then pure names
  else if Array.all (\line -> trim line.text == "") own.lines then write ownName
  else beside 1
  where
  isSame other = stringify other == stringify blocks
  base = words.fromCopy name

  beside number = case Map.lookup (keyOf candidate) names of
    Nothing -> write candidate
    Just taken -> do
      there <- readBlocks taken
      if isSame there then pure names else beside (number + 1)
    where
    candidate = if number == 1 then base else base <> " " <> show number

  write target = Map.insert (keyOf target) target names <$ writeBlocks target blocks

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
      , Tuple "essays" (encodeJson (joinEssays (list "essays" own) (list "essays" copy)))
      , Tuple "mocks" (encodeJson (joinById (list "mocks" own) (list "mocks" copy)))
      , Tuple "drills" (encodeJson (list "drills" own <> Array.filter (\drill -> not (Array.elem drill (list "drills" own))) (list "drills" copy)))
      ]

  isReady own = (Object.lookup "ready" own >>= toBoolean) == Just true
  section key exam = fromMaybe Object.empty (Object.lookup key exam >>= toObject)
  latest theirs mine = if fromMaybe false (lift2 (<) (lastOf mine) (lastOf theirs)) then theirs else mine
  lastOf = toObject >=> text "last"

joinEssays :: Array Json -> Array Json -> Array Json
joinEssays own copy = foldl join own (Array.mapMaybe toObject copy)
  where
  join essays theirs = case Array.findIndex (\essay -> (toObject essay >>= Object.lookup "id") == Object.lookup "id" theirs) essays of
    Nothing -> Array.snoc essays (Json.fromObject theirs)
    Just index -> case Array.index essays index >>= toObject of
      Just mine
        | mine `covers` theirs -> essays
        | theirs `covers` mine -> fromMaybe essays (Array.updateAt index (Json.fromObject theirs) essays)
      _ | Array.any (\essay -> maybe false (_ `covers` theirs) (toObject essay)) essays -> essays
      _ -> Array.snoc essays (Json.fromObject (beside 2 essays theirs))

  beside number essays theirs =
    let
      id = encodeJson (fromMaybe "" (text "id" theirs) <> "-" <> show number)
      isTaken = Array.any (\essay -> (toObject essay >>= Object.lookup "id") == Just id) essays
    in
      if isTaken then beside (number + 1) essays theirs
      else Object.insert "id" id (Object.insert "theme" (encodeJson (trim (fromMaybe "" (text "theme" theirs) <> " (da cópia)"))) theirs)

covers :: Object Json -> Object Json -> Boolean
covers fuller other = startsWith (text "text" other) (text "text" fuller) && Array.all holds [ "answers", "marks" ] && maybe true (\day -> value "finished" fuller == Just day) (value "finished" other)
  where
  startsWith opening whole = isJust (stripPrefix (Pattern (fromMaybe "" opening)) (fromMaybe "" whole))
  holds key = isEmpty (list key other) || list key other == list key fuller
  isEmpty = Array.all \item -> (trim <$> toString item) == Just ""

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

joinAnswers :: Object Json -> Effect Unit
joinAnswers copy = do
  saved <- readJson answersKey
  let own = fromMaybe Object.empty (saved >>= toObject)
  writeJson answersKey (Json.fromObject (Object.unionWith joined own (Object.filter isAnswer copy)))
  where
  isAnswer json = isJust (toObject json >>= text "chosen")
  joined mine theirs = fromMaybe mine do
    own <- toObject mine
    other <- toObject theirs
    let
      newer = if fromMaybe "" (text "day" other) > fromMaybe "" (text "day" own) then other else own
      carded = isCarded own || isCarded other
    pure (Json.fromObject (Object.insert "carded" (encodeJson carded) newer))
  isCarded answer = (Object.lookup "carded" answer >>= toBoolean) == Just true

format :: String
format = "lainbit-1"

examKey :: String
examKey = "lainbit.exam"

lessonsKey :: String
lessonsKey = "lainbit.lessons"

answersKey :: String
answersKey = "lainbit.answers"
