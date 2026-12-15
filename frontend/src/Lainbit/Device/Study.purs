module Lainbit.Device.Study
  ( dueCards
  , dueCount
  , ahead
  , more
  , touch
  , markActive
  , review
  , takeBack
  , updateTopic
  , stats
  ) where

import Prelude

import Data.Argonaut.Core (Json)
import Data.Argonaut.Encode (encodeJson)
import Data.Array as Array
import Data.Foldable (sum)
import Data.Int (floor, toNumber)
import Data.Int as Int
import Data.Maybe (Maybe(..), fromMaybe, maybe)
import Data.Number (sqrt)
import Effect (Effect)
import Effect.Exception (throw)
import Effect.Ref (Ref)
import Effect.Ref as Ref
import Effect.Unsafe (unsafePerformEffect)
import Foreign.Object as Object
import Lainbit.Device.Cards (Card, allCards)
import Lainbit.Device.Curriculum (Curriculum, statusName, statusOf, tracks, unlocks)
import Lainbit.Device.Page (fromLines)
import Lainbit.Device.Progress (Remembered, act, fromRemembered, hasActed, heatmap, mark, markOf, marks, rememberedFrom, streak)
import Lainbit.Device.Store (readPages, readProgress, readProgressWith, reviseProgress, writeProgress)
import Lainbit.Exam.Days (Day, fromIso, toIso)
import Lainbit.Memory as Memory
import Lainbit.Route (todayIso)
import Lainbit.Types (Ahead, Deck, Grade, Status(..), TopicUpdate)
import Lainbit.Words.Study (words)

type Plan =
  { known :: Array { card :: Card, remembered :: Remembered }
  , due :: Array { card :: Card, remembered :: Remembered }
  , fresh :: Array Card
  , waiting :: Int
  , total :: Int
  }

getToday :: Effect Day
getToday = fromMaybe 0 <<< fromIso <$> todayIso

planFor :: Day -> Effect Plan
planFor today = do
  { cards, extra } <- readProgress
  alive <- allCards <$> readPages
  let
    started = Array.length (Array.filter (\json -> (rememberedFrom json >>= _.born) == Just (toIso today)) (Object.values cards))
    allowed = max 0 (newPerDay + maybe 0 (\{ day, count } -> if day == toIso today then count else 0) extra - started)
    fresh = Array.filter (\card -> not (Object.member card.cardId cards)) alive
    known = Array.mapMaybe (\card -> { card, remembered: _ } <$> (Object.lookup card.cardId cards >>= rememberedFrom)) alive
    overdue { remembered } = toNumber (fromMaybe 0 (elapsedAt today remembered)) / remembered.memory.stability
  pure
    { known
    , due: Array.sortBy (\a b -> compare (overdue b) (overdue a)) (Array.filter (\{ remembered } -> remembered.due <= toIso today) known)
    , fresh: Array.take allowed fresh
    , waiting: max 0 (Array.length fresh - allowed)
    , total: Array.length alive
    }

elapsedAt :: Day -> Remembered -> Maybe Int
elapsedAt today remembered = (today - _) <$> remembered.last

dueCards :: Effect Json
dueCards = do
  today <- getToday
  { due, fresh } <- planFor today
  pure (encodeJson (map (\{ card, remembered } -> shown card (Just remembered.memory) (elapsedAt today remembered)) due <> map (\card -> shown card Nothing (Just 0)) fresh))
  where
  shown { cardId, page, front, back, options } memory elapsed = { cardId, page, front, back: fromLines back, options, memory, elapsed }

dueCount :: Effect Int
dueCount = do
  { due, fresh } <- getToday >>= planFor
  pure (Array.length due + Array.length fresh)

ahead :: Effect Ahead
ahead = do
  today <- getToday
  { known, waiting, total } <- planFor today
  pure { tomorrow: Array.length (Array.filter (\{ remembered } -> remembered.due == toIso (today + 1)) known), waiting, cards: total }

more :: Effect Json
more = do
  day <- toIso <$> getToday
  reviseProgress [] \progress ->
    let
      before = maybe 0 (\extra -> if extra.day == day then extra.count else 0) progress.extra
    in
      progress { extra = Just { day, count: before + moreAtOnce } }
  dueCards

touch :: Effect Int
touch = markActive *> dueCount

markActive :: Effect Unit
markActive = do
  today <- getToday
  progress <- readProgressWith [ "activity" ]
  unless (hasActed today progress) (writeProgress (act today 1 progress))

answered :: Ref (Array { cardId :: String, before :: Maybe Json, day :: Day })
answered = unsafePerformEffect (Ref.new [])

review :: { cardId :: String, grade :: Grade } -> Effect Int
review { cardId, grade } = do
  alive <- allCards <$> readPages
  unless (Array.any (\card -> card.cardId == cardId) alive) (throw words.errors.cardGone)
  today <- getToday
  progress <- readProgressWith [ "activity" ]
  let
    before = Object.lookup cardId progress.cards
    known = before >>= rememberedFrom
    elapsed = max 0 (fromMaybe 0 (known >>= elapsedAt today))
    { memory, days } = Memory.review grade elapsed (map _.memory known)
    after = { memory, last: Just today, due: toIso (today + days), born: Just (fromMaybe (toIso today) (known >>= _.born)) }
  Ref.modify_ (\all -> Array.snoc all { cardId, before, day: today }) answered
  writeProgress (act today 1 progress { cards = Object.insert cardId (fromRemembered after) progress.cards, reviews = progress.reviews + 1 })
  dueCount

takeBack :: String -> Effect Int
takeBack cardId = do
  session <- Ref.read answered
  case Array.unsnoc session of
    Just { init, last } | last.cardId == cardId -> do
      Ref.write init answered
      reviseProgress [ "activity" ] \progress -> act last.day (-1) progress
        { cards = Object.alter (const last.before) cardId progress.cards, reviews = progress.reviews - 1 }
      dueCount
    _ -> throw words.errors.cantUndo

updateTopic :: String -> TopicUpdate -> Curriculum -> Effect Unit
updateTopic slug update curriculum = case Array.find (\{ subject } -> subject.slug == slug) curriculum.topics of
  Nothing -> throw words.errors.noTopic
  Just { subject } -> do
    today <- getToday
    reviseProgress [ "topics" ] \progress ->
      let
        old = markOf progress slug
        goals = Array.filter (\goal -> Array.elem goal update.doneGoals) subject.goals
        reached = Array.length (Array.filter (\goal -> not (Array.elem goal old.doneGoals)) goals)
        gained = if update.mark == Just "Done" && old.mark /= Just "Done" then reached + 1 else reached
        marked = mark slug { mark: update.mark, doneGoals: goals } progress
      in
        if gained > 0 then act today gained marked else marked

stats :: Curriculum -> Effect Json
stats curriculum = do
  today <- getToday
  progress <- readProgressWith [ "topics", "activity" ]
  cards <- dueCount
  plan <- planFor today
  let
    subjects = map (\{ subject } -> { subject, status: statusOf progress subject }) curriculum.topics
    withStatus status = map _.subject (Array.filter (\subject -> subject.status == status) subjects)
    goals = sum (map (Array.length <<< _.doneGoals) (marks progress))
    marked = Array.length (Array.filter (\topic -> topic.mark == Just "Done") (marks progress))
    xp = 100 * marked + 10 * goals + 2 * progress.reviews
    level = floor (sqrt (toNumber xp / 100.0)) + 1
    free = Array.sortWith (\subject -> negate (unlocks (map _.subject subjects) subject.slug)) (withStatus Available)
    suggestion { slug, title, summary } = { slug, title, summary, status: statusName (maybe Locked _.status (Array.find (\{ subject } -> subject.slug == slug) subjects)) }
  pure $ encodeJson
    { streak: streak today progress
    , xp
    , level
    , levelStart: 100 * (level - 1) * (level - 1)
    , levelEnd: 100 * level * level
    , dueCards: cards
    , reviews: progress.reviews
    , available: Array.length free
    , learning: Array.length (withStatus Learning)
    , learned: Array.length (withStatus Learned)
    , heatmap: heatmap today progress
    , next: map suggestion (Array.take 4 (withStatus Learning <> free))
    , tracks: tracks curriculum progress
    , deck: deckOf today plan
    }

deckOf :: Day -> Plan -> Deck
deckOf today { known, total } =
  { total
  , unseen: total - Array.length known
  , young: Array.length known - mature
  , mature
  , retention: if Array.null chances then Nothing else Just (Int.round (100.0 * sum chances / toNumber (Array.length chances)))
  , lapses: sum (map _.remembered.memory.lapses known)
  , forecast: map (\offset -> Array.length (Array.filter (\day -> day == offset) waits)) (Array.range 0 (forecastDays - 1))
  }
  where
  memories = map _.remembered known
  mature = Array.length (Array.filter (\r -> r.memory.stability >= matureDays) memories)
  chances = Array.mapMaybe (\r -> (\elapsed -> Memory.recall (max 0 elapsed) r.memory.stability) <$> elapsedAt today r) memories
  waits = Array.mapMaybe (\r -> (\day -> max 0 (day - today)) <$> fromIso r.due) memories

matureDays :: Number
matureDays = 21.0

forecastDays :: Int
forecastDays = 14

newPerDay :: Int
newPerDay = 15

moreAtOnce :: Int
moreAtOnce = 10
