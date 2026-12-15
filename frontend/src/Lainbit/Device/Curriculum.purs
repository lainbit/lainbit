module Lainbit.Device.Curriculum
  ( Curriculum
  , Subject
  , load
  , statusOf
  , roadmap
  , tracks
  , unlocks
  , statusName
  ) where

import Prelude

import Control.Promise (Promise, fromAff, toAff, toAffE)
import Data.Argonaut.Core (Json)
import Data.Argonaut.Core as Json
import Data.Argonaut.Decode (decodeJson, printJsonDecodeError, (.:))
import Data.Argonaut.Encode (encodeJson)
import Data.Array as Array
import Data.Either (either)
import Data.Maybe (Maybe(..), maybe)
import Data.Set (Set)
import Data.Set as Set
import Data.Traversable (for)
import Effect.Aff (Aff, catchError, error, throwError)
import Effect.Class (liftEffect)
import Effect.Exception (throw)
import Effect.Ref (Ref)
import Effect.Ref as Ref
import Effect.Unsafe (unsafePerformEffect)
import Foreign.Object (Object)
import Foreign.Object as Object
import Lainbit.Browser (call, get, page, thing)
import Lainbit.Device.Progress (Progress, markOf)
import Lainbit.Language (pick)
import Lainbit.Types (Status(..))
import Lainbit.Words.Study (words)

type Subject = { slug :: String, title :: String, summary :: String, track :: String, prereqs :: Array String, goals :: Array String }

type Curriculum = { topics :: Array { saved :: Object Json, subject :: Subject }, tracks :: Array { saved :: Object Json, track :: String }, stages :: Array Json }

type File = { topics :: Array (Object Json), tracks :: Array (Object Json), stages :: Array Json }

loading :: Ref (Maybe (Promise Curriculum))
loading = unsafePerformEffect (Ref.new Nothing)

load :: Aff Curriculum
load = liftEffect started >>= toAff
  where
  started = Ref.read loading >>= maybe start pure
  start = do
    promise <- fromAff (catchError fetched (const failed))
    Ref.write (Just promise) loading
    pure promise
  failed = do
    liftEffect (Ref.write Nothing loading)
    throwError (error words.errors.roadmap)

fetched :: Aff Curriculum
fetched = do
  response <- toAffE (call "fetch" [ thing source ] page)
  isOk <- liftEffect (get "ok" response)
  unless isOk (throwError (error "The roadmap is missing"))
  json <- toAffE (call "json" [] response)
  either (liftEffect <<< throw <<< printJsonDecodeError) pure do
    file :: File <- decodeJson json
    topics <- for file.topics \saved -> { saved, subject: _ } <$> decodeJson (Json.fromObject saved)
    courses <- for file.tracks \saved -> { saved, track: _ } <$> saved .: "track"
    pure { topics, tracks: courses, stages: file.stages }
  where
  source = pick { pt: "roadmap.json", en: "roadmap.en.json" }

statusOf :: Progress -> Subject -> Status
statusOf progress { slug, prereqs } =
  if isLearned slug then Learned
  else if own.mark == Just "Studying" || not (Array.null own.doneGoals) then Learning
  else if Array.all isLearned prereqs then Available
  else Locked
  where
  own = markOf progress slug
  isLearned other = (markOf progress other).mark == Just "Done"

roadmap :: Curriculum -> Progress -> Json
roadmap curriculum progress = encodeJson { topics: map topic curriculum.topics, tracks: tracks curriculum progress, stages: curriculum.stages }
  where
  topic { saved, subject } = Object.insert "status" (encodeJson (statusName (statusOf progress subject))) (Object.insert "goals" (encodeJson (goals subject)) saved)
  goals subject = map (\text -> { text, done: Array.elem text (markOf progress subject.slug).doneGoals }) subject.goals

tracks :: Curriculum -> Progress -> Array (Object Json)
tracks curriculum progress = map counted curriculum.tracks
  where
  counted { saved, track } =
    let
      own = Array.filter (\subject -> subject.track == track) (map _.subject curriculum.topics)
      learned = Array.filter (\subject -> statusOf progress subject == Learned) own
    in
      Object.insert "total" (encodeJson (Array.length own)) (Object.insert "learned" (encodeJson (Array.length learned)) saved)

unlocks :: Array Subject -> String -> Int
unlocks subjects slug = Set.size (reach (Set.singleton slug) [ slug ])
  where
  reach :: Set String -> Array String -> Set String
  reach seen edge
    | Array.null edge = seen
    | otherwise = reach (Set.union seen (Set.fromFoldable next)) next
        where
        next = map _.slug (Array.filter isNew subjects)
        isNew subject = not (Set.member subject.slug seen) && Array.any (\prereq -> Array.elem prereq edge) subject.prereqs

statusName :: Status -> String
statusName = case _ of
  Locked -> "Locked"
  Available -> "Available"
  Learning -> "Learning"
  Learned -> "Learned"
