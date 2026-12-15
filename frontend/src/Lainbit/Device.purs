module Lainbit.Device
  ( active
  , request
  , module Lainbit.Device.Backup
  ) where

import Prelude

import Control.Promise (fromAff, toAffE)
import Data.Argonaut.Core (Json)
import Data.Argonaut.Decode (class DecodeJson, decodeJson, printJsonDecodeError)
import Data.Argonaut.Encode (encodeJson)
import Data.Array as Array
import Data.Either (either)
import Data.Foldable (for_)
import Data.Maybe (Maybe(..), isJust, maybe)
import Data.String (Pattern(..), split)
import Data.Traversable (traverse)
import Data.Tuple (Tuple(..))
import Effect (Effect)
import Effect.Aff (Aff)
import Effect.Class (liftEffect)
import Effect.Exception (throw)
import Effect.Unsafe (unsafePerformEffect)
import Lainbit.Browser (Thing, find, get, page, run)
import Lainbit.Device.Backup (backup, bringBack)
import Lainbit.Device.Cards (allCards, cardsIn, followEdits, moveCards)
import Lainbit.Device.Curriculum as Curriculum
import Lainbit.Device.Fields (record)
import Lainbit.Device.Page (Line, backlinksIn, checkName, infoOf, isJournal, keyOf, linesFrom, linksTo, normalize, renamed, welcome)
import Lainbit.Device.Store (dropPage, isMissing, nameLike, pageNames, readBlocks, readPage, readPages, readProgress, readProgressWith, reviseProgress, writeJson, writePage, writeProgress)
import Lainbit.Device.Study as Study
import Lainbit.Route (decodeSegment)
import Lainbit.Types (gradeNamed)
import Lainbit.Words.Pages (words)
import Web.DOM.ParentNode (QuerySelector(..), querySelector)
import Web.HTML (window)
import Web.HTML.HTMLDocument as HTMLDocument
import Web.HTML.HTMLMetaElement as Meta
import Web.HTML.Window (document)

active :: Boolean
active = unsafePerformEffect do
  current <- window >>= document
  found <- querySelector (QuerySelector "meta[name=\"storage\"]") (HTMLDocument.toParentNode current)
  kind <- maybe (pure "") Meta.content (found >>= Meta.fromElement)
  pure (kind == "device")

request :: String -> String -> Maybe Json -> Aff Json
request method path body = toAffE (fromAff (liftEffect greet *> answer method (map decodeSegment (Array.drop 2 (split (Pattern "/") path))) body))

answer :: String -> Array String -> Maybe Json -> Aff Json
answer method path body = case method, path of
  "GET", [ "roadmap" ] -> roadmap
  "PUT", [ "topics", slug ] -> do
    update <- liftEffect (wanted body)
    curriculum <- Curriculum.load
    liftEffect (Study.updateTopic slug update curriculum)
    roadmap
  "GET", [ "stats" ] -> Curriculum.load >>= liftEffect <<< Study.stats
  "GET", [ "pages" ] -> liftEffect pageInfos
  "GET", [ "pages", name ] -> liftEffect (getPage name)
  "PUT", [ "pages", name ] -> liftEffect (maybe (throw unknown) (savePage name) (body >>= linesFrom))
  "POST", [ "pages", name, "rename" ] -> liftEffect do
    { to } :: { to :: String } <- wanted body
    renamePage name to
  "DELETE", [ "pages", name ] -> liftEffect do
    nameLike name >>= dropPage
    pageInfos
  "GET", [ "review" ] -> liftEffect Study.dueCards
  "GET", [ "review", "ahead" ] -> liftEffect (encodeJson <$> Study.ahead)
  "POST", [ "review" ] -> liftEffect do
    { cardId, grade } :: { cardId :: String, grade :: String } <- wanted body
    encodeJson <$> Study.review { cardId, grade: gradeNamed grade }
  "POST", [ "review", "undo" ] -> liftEffect do
    { cardId } :: { cardId :: String } <- wanted body
    encodeJson <$> Study.takeBack cardId
  "POST", [ "review", "more" ] -> liftEffect Study.more
  "POST", [ "activity" ] -> liftEffect (encodeJson <$> Study.touch)
  _, _ -> liftEffect (throw unknown)
  where
  roadmap = Curriculum.load >>= \curriculum -> liftEffect (Curriculum.roadmap curriculum <$> readProgressWith [ "topics" ])

wanted :: forall a. DecodeJson a => Maybe Json -> Effect a
wanted = maybe (throw unknown) (either (throw <<< printJsonDecodeError) pure <<< decodeJson)

unknown :: String
unknown = "Unknown request."

greet :: Effect Unit
greet = do
  isNew <- isMissing welcomedKey
  when isNew do
    names <- pageNames
    when (Array.null names) (writePage welcome)
    writeJson welcomedKey (encodeJson true)
    storage <- get "navigator" page >>= find "storage"
    for_ storage \kept -> do
      persist :: Maybe Thing <- find "persist" kept
      when (isJust persist) (run "persist" [] kept)

pageInfos :: Effect Json
pageInfos = encodeJson <<< map infoOf <$> readPages

getPage :: String -> Effect Json
getPage requested = do
  checkName requested
  name <- nameLike requested
  blocks <- readBlocks name
  others <- Array.filter (\other -> keyOf other /= keyOf name) <$> pageNames
  backlinks <- Array.concatMap (backlinksIn name) <$> traverse readPage others
  pure (record [ Tuple "name" (encodeJson name), Tuple "blocks" blocks, Tuple "backlinks" (encodeJson backlinks) ])

savePage :: String -> Array Line -> Effect Json
savePage requested lines = do
  checkName requested
  name <- nameLike requested
  before <- cardsIn <$> readPage name
  let saved = { name, lines: normalize lines }
  writePage saved
  alive <- allCards <$> readPages
  progress <- readProgress
  for_ (followEdits before alive progress.cards) \cards -> writeProgress progress { cards = cards }
  Study.markActive
  pure (encodeJson (infoOf saved))

renamePage :: String -> String -> Effect Json
renamePage requested to = do
  checkName to
  pages <- readPages
  case Array.find (\{ name } -> keyOf name == keyOf requested) pages of
    Just current | not (isTaken current pages) && not (isJournal to) && not (isJournal current.name) -> do
      writePage { name: to, lines: renamed current.name to current.lines }
      when (to /= current.name) (dropPage current.name)
      for_ (Array.filter (links current) pages) \{ name, lines } -> writePage { name, lines: renamed current.name to lines }
      reviseProgress [] \progress -> progress { cards = moveCards current.name to progress.cards }
      pageInfos
    _ -> throw words.nameTaken
  where
  isTaken current = Array.any (\{ name } -> name /= current.name && keyOf name == keyOf to)
  links current { name, lines } = name /= current.name && Array.any (linksTo current.name <<< _.text) lines

welcomedKey :: String
welcomedKey = "lainbit.welcomed"
