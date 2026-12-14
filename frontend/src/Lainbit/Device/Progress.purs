module Lainbit.Device.Progress
  ( Progress
  , Remembered
  , Mark
  , none
  , fromJson
  , fromCopy
  , has
  , toJson
  , rememberedFrom
  , fromRemembered
  , markOf
  , marks
  , mark
  , act
  , hasActed
  , streak
  , heatmap
  , merge
  ) where

import Prelude

import Control.Alt ((<|>))
import Control.Alternative (guard)
import Control.Apply (lift2)
import Data.Argonaut.Core (Json, isNull, toArray, toNumber, toObject, toString)
import Data.Argonaut.Core as Json
import Data.Argonaut.Encode (encodeJson)
import Data.Array as Array
import Data.Int as Int
import Data.Maybe (Maybe(..), fromMaybe, isJust, isNothing, maybe)
import Data.Tuple (Tuple(..))
import Foreign.Object (Object)
import Foreign.Object as Object
import Lainbit.Device.Fields (list, number, record, text, value, whole)
import Lainbit.Exam.Days (Day, fromIso, toIso, weekdayOf)
import Lainbit.Types (DayCount, Memory, TopicUpdate)

type Progress =
  { saved :: Object Json
  , topics :: Object Json
  , cards :: Object Json
  , activity :: Object Json
  , reviews :: Int
  , extra :: Maybe { day :: String, count :: Int }
  }

type Remembered = { memory :: Memory, last :: Maybe Day, due :: String, born :: Maybe String }

type Mark = TopicUpdate

none :: Progress
none = { saved: blank, topics: Object.empty, cards: Object.empty, activity: Object.empty, reviews: 0, extra: Nothing }

blank :: Object Json
blank = Object.fromFoldable (Array.snoc (map (\key -> Tuple key (Json.fromObject Object.empty)) [ "topics", "cards", "activity" ]) (Tuple "reviews" (Json.fromNumber 0.0)))

fromJson :: Json -> Maybe Progress
fromJson json = do
  saved <- toObject json
  topics <- section "topics" saved
  cards <- value "cards" saved >>= entries
  guard (not (Array.any isNull (Object.values cards)))
  activity <- section "activity" saved
  pure { saved, topics: moved topics, cards: map upgraded cards, activity, reviews: reviewsIn saved, extra: value "extra" saved >>= toObject >>= extraFrom }
  where
  section key saved = maybe (Just Object.empty) entries (value key saved)
  entries found = toObject found <|> (toArray found >>= \items -> Object.empty <$ guard (Array.null items))
  extraFrom extra = { day: _, count: _ } <$> text "day" extra <*> whole "count" extra

has :: Progress -> String -> Boolean
has { saved } key = isJust (value key saved)

fromCopy :: Json -> Maybe Progress
fromCopy json = do
  saved <- toObject json
  topics <- value "topics" saved >>= toObject
  cards <- value "cards" saved >>= toObject
  activity <- value "activity" saved >>= toObject
  reviews <- whole "reviews" saved
  pure none { topics = moved topics, cards = map upgraded cards, activity = activity, reviews = reviews }

toJson :: Progress -> Json
toJson { saved, topics, cards, activity, reviews, extra } = Json.fromObject (Object.union (Object.fromFoldable (Array.catMaybes known)) saved)
  where
  known =
    [ Tuple "topics" <$> section topics "topics"
    , Just (Tuple "cards" (Json.fromObject cards))
    , Tuple "activity" <$> section activity "activity"
    , if reviews == reviewsIn saved then Nothing else Just (Tuple "reviews" (encodeJson reviews))
    , Tuple "extra" <<< encodeJson <$> extra
    ]
  section entries key = if Object.isEmpty entries && isNothing (value key saved) then Nothing else Just (Json.fromObject entries)

reviewsIn :: Object Json -> Int
reviewsIn = fromMaybe 0 <<< whole "reviews"

upgraded :: Json -> Json
upgraded json = fromMaybe json do
  card <- toObject json
  ease <- number "ease" card
  interval <- number "interval" card
  due <- text "due" card
  day <- fromIso due
  let last = day - Int.ceil interval
  pure $ fromRemembered
    { memory: { stability: max 0.5 interval, difficulty: clamp 1.0 10.0 (5.0 + (2.5 - ease) / 1.2 * 4.0), lapses: 0 }
    , last: Just last
    , due
    , born: Just (toIso last)
    }

moved :: Object Json -> Object Json
moved topics = fromMaybe topics do
  old <- Object.lookup "bancos-de-dados" topics >>= toObject
  let
    { yes, no } = Array.partition (\goal -> Array.elem goal (map encodeJson modelling)) (list "doneGoals" old)
    target = fromMaybe Object.empty (Object.lookup "modelagem-e-sql" topics >>= toObject)
    goals = encodeJson (Array.nub (list "doneGoals" target <> yes))
  guard (not (Array.null yes))
  pure
    $ Object.insert "bancos-de-dados" (Json.fromObject (Object.insert "doneGoals" (encodeJson no) old))
    $ Object.insert "modelagem-e-sql" (Json.fromObject (Object.insert "doneGoals" goals (Object.union target (Object.singleton "mark" Json.jsonNull)))) topics
  where
  modelling = [ "Modelo relacional", "Normalização", "Chaves e restrições", "Consultas e filtros", "Joins", "Agregações e janelas" ]

rememberedFrom :: Json -> Maybe Remembered
rememberedFrom json = do
  card <- toObject json
  stability <- number "stability" card
  difficulty <- number "difficulty" card
  due <- text "due" card
  pure { memory: { stability, difficulty, lapses: fromMaybe 0 (whole "lapses" card) }, last: text "last" card >>= fromIso, due, born: text "born" card }

fromRemembered :: Remembered -> Json
fromRemembered { memory, last, due, born } = record
  [ Tuple "stability" (encodeJson memory.stability)
  , Tuple "difficulty" (encodeJson memory.difficulty)
  , Tuple "lapses" (encodeJson memory.lapses)
  , Tuple "last" (encodeJson (map toIso last))
  , Tuple "due" (encodeJson due)
  , Tuple "born" (encodeJson born)
  ]

markOf :: Progress -> String -> Mark
markOf { topics } slug = maybe { mark: Nothing, doneGoals: [] } markFrom (Object.lookup slug topics >>= toObject)

marks :: Progress -> Array Mark
marks { topics } = map markFrom (Array.mapMaybe toObject (Object.values topics))

markFrom :: Object Json -> Mark
markFrom topic = { mark: text "mark" topic, doneGoals: Array.mapMaybe toString (list "doneGoals" topic) }

mark :: String -> Mark -> Progress -> Progress
mark slug chosen progress = progress { topics = Object.insert slug (fromMark chosen) progress.topics }

fromMark :: Mark -> Json
fromMark chosen = record [ Tuple "mark" (encodeJson chosen.mark), Tuple "doneGoals" (encodeJson chosen.doneGoals) ]

actsOn :: Progress -> Day -> Int
actsOn { activity } day = fromMaybe 0 (whole (toIso day) activity)

hasActed :: Day -> Progress -> Boolean
hasActed day progress = actsOn progress day > 0

act :: Day -> Int -> Progress -> Progress
act day count progress = progress { activity = Object.insert (toIso day) (encodeJson (max 0 (actsOn progress day + count))) progress.activity }

streak :: Day -> Progress -> Int
streak today progress = count 0 (if hasActed today progress then today else today - 1)
  where
  count days day = if hasActed day progress then count (days + 1) (day - 1) else days

heatmap :: Day -> Progress -> Array DayCount
heatmap today progress = map (\day -> { day: toIso day, count: actsOn progress day }) (Array.range (today - 7 * 25 - weekdayOf today) today)

merge :: Progress -> Progress -> Progress
merge copy own = own
  { topics = Object.union (Object.mapWithKey strongest (Object.filter (isJust <<< toObject) copy.topics)) own.topics
  , cards = Object.unionWith latest copy.cards own.cards
  , activity = Object.unionWith busiest copy.activity own.activity
  , reviews = max own.reviews copy.reviews
  }
  where
  strongest slug json =
    let
      mine = markOf own slug
      theirs = markOf copy { topics = Object.singleton slug json } slug
    in
      fromMark
        { mark: Array.find (\name -> Array.elem (Just name) [ mine.mark, theirs.mark ]) [ "Done", "Studying" ]
        , doneGoals: Array.nub (mine.doneGoals <> theirs.doneGoals)
        }
  latest theirs mine = if fromMaybe false (lift2 (<) (dueOf mine) (dueOf theirs)) then theirs else mine
  dueOf = toObject >=> text "due"
  busiest theirs mine = maybe mine Json.fromNumber (lift2 max (toNumber mine) (toNumber theirs))
