module Lainbit.Exam
  ( Plan
  , Chosen
  , Kept
  , Kind(..)
  , Item
  , Essay
  , Mock
  , Taken
  , Part
  , Drill
  , Origin(..)
  , Tally
  , Sheet
  , Roster
  , blank
  , roster
  , areas
  , agenda
  , extra
  , wake
  , reshape
  , isDone
  , isFinished
  , isCharged
  , isOpen
  , accomplish
  , forecast
  , finishing
  , nextExam
  , minutesOn
  , remember
  , forget
  , recordRecall
  , takeBack
  , restore
  , settleAs
  , waitFor
  , dueTopics
  , focusOf
  , percentOf
  , hitsOf
  , totalOf
  , weakest
  , weakTracks
  , drill
  , undrill
  , tallyOf
  , drilledOn
  , isMarked
  , duration
  , scoreOf
  , Step(..)
  , Deadline
  , Upcoming
  , steps
  , stepName
  , upcoming
  , alerts
  , whenLeft
  ) where

import Prelude

import Control.Alt ((<|>))
import Data.Argonaut.Core (Json)
import Data.Argonaut.Decode (class DecodeJson, JsonDecodeError(..), decodeJson)
import Data.Argonaut.Encode (class EncodeJson, encodeJson)
import Data.Array as Array
import Data.Either (Either(..))
import Data.Foldable (foldl, maximum, sum)
import Data.Int (round, toNumber)
import Data.Maybe (Maybe(..), fromMaybe, isNothing, maybe)
import Foreign.Object (Object)
import Foreign.Object as Object
import Lainbit.Exam.Days (Day, fromIso, toIso, weekdayOf)
import Lainbit.Memory as Memory
import Lainbit.Types (Grade(..), Memory, Status(..), Topic)

type Chosen = { id :: String, name :: String, date :: Maybe String }

data Step = Signup | Waiver | FirstRound | SecondRound | Results | Call

derive instance Eq Step

instance EncodeJson Step where
  encodeJson = encodeJson <<< case _ of
    Signup -> "signup"
    Waiver -> "waiver"
    FirstRound -> "first-round"
    SecondRound -> "second-round"
    Results -> "results"
    Call -> "call"

instance DecodeJson Step where
  decodeJson :: Json -> Either JsonDecodeError Step
  decodeJson json = decodeJson json >>= case _ of
    "signup" -> Right Signup
    "waiver" -> Right Waiver
    "first-round" -> Right FirstRound
    "second-round" -> Right SecondRound
    "results" -> Right Results
    "call" -> Right Call
    _ -> Left (UnexpectedValue json)

type Deadline = { id :: String, exam :: String, name :: String, step :: Step, day :: String, warn :: Int }

type Kept = { memory :: Memory, last :: String, due :: String, times :: Int }

data Kind = Study | Recall | Writing | Rehearsal | Practice

derive instance Eq Kind

instance EncodeJson Kind where
  encodeJson = encodeJson <<< case _ of
    Study -> "study"
    Recall -> "recall"
    Writing -> "writing"
    Rehearsal -> "rehearsal"
    Practice -> "practice"

instance DecodeJson Kind where
  decodeJson :: Json -> Either JsonDecodeError Kind
  decodeJson json = decodeJson json >>= case _ of
    "study" -> Right Study
    "recall" -> Right Recall
    "writing" -> Right Writing
    "rehearsal" -> Right Rehearsal
    "practice" -> Right Practice
    _ -> Left (UnexpectedValue json)

type Item =
  { kind :: Kind
  , slug :: String
  , track :: String
  , goals :: Array String
  , minutes :: Int
  , ticked :: Boolean
  , before :: Maybe Kept
  }

type Essay =
  { id :: String
  , day :: String
  , exam :: String
  , theme :: String
  , source :: String
  , answers :: Array String
  , text :: String
  , marks :: Array Int
  , finished :: Maybe String
  }

type Part = { area :: String, right :: Int, total :: Int }

data Origin = Bank | Paper

derive instance Eq Origin

instance EncodeJson Origin where
  encodeJson = encodeJson <<< case _ of
    Bank -> "bank"
    Paper -> "paper"

instance DecodeJson Origin where
  decodeJson :: Json -> Either JsonDecodeError Origin
  decodeJson json = decodeJson json >>= case _ of
    "bank" -> Right Bank
    "paper" -> Right Paper
    _ -> Left (UnexpectedValue json)

type Drill = { day :: String, track :: String, topic :: String, done :: Int, right :: Int, origin :: Origin }

type Tally = { right :: Int, done :: Int }

type Taken = { year :: Int, areas :: Array String, language :: Maybe String, chosen :: Object String }

type Mock =
  { id :: String
  , day :: String
  , exam :: String
  , name :: String
  , parts :: Array Part
  , essay :: Maybe Int
  , scores :: Maybe (Object Int)
  , taken :: Maybe Taken
  }

type Plan =
  { ready :: Boolean
  , started :: String
  , exams :: Array Chosen
  , minutes :: Array Int
  , focus :: Object Int
  , kept :: Object Kept
  , today :: Maybe { day :: String, items :: Array Item }
  , essays :: Array Essay
  , mocks :: Array Mock
  , goals :: Object Int
  , drills :: Array Drill
  , dates :: Array Deadline
  }

blank :: Plan
blank =
  { ready: false
  , started: ""
  , exams: [ { id: "enem", name: "ENEM", date: Nothing } ]
  , minutes: [ 90, 90, 90, 90, 90, 150, 0 ]
  , focus: Object.empty
  , kept: Object.empty
  , today: Nothing
  , essays: []
  , mocks: []
  , goals: Object.empty
  , drills: []
  , dates: []
  }

type Roster = { id :: String, name :: String, parts :: Array Part, papers :: Maybe { label :: String, url :: String } }

roster :: Array Roster
roster =
  [ { id: "enem"
    , name: "ENEM"
    , parts: map (\area -> { area: area.id, right: 0, total: 45 }) areas
    , papers: Just { label: "Provas e gabaritos no site do Inep", url: "https://www.gov.br/inep/pt-br/areas-de-atuacao/avaliacao-e-exames-educacionais/enem/provas-e-gabaritos" }
    }
  , { id: "fuvest", name: "Fuvest", parts: whole, papers: Just { label: "Site da Fuvest", url: "https://www.fuvest.br/" } }
  , { id: "unicamp", name: "Unicamp", parts: whole, papers: Just { label: "Provas no site da Comvest", url: "https://www.comvest.unicamp.br/vestibulares-anteriores/" } }
  , { id: "unesp", name: "Unesp", parts: whole, papers: Just { label: "Site do vestibular da Unesp", url: "https://vestibular.unesp.br/" } }
  , { id: "other", name: "Outra", parts: whole, papers: Nothing }
  ]
  where
  whole = [ { area: "all", right: 0, total: 0 } ]

areas :: Array { id :: String, name :: String, tone :: String, tracks :: Array String }
areas =
  [ { id: "languages", name: "Linguagens", tone: "tone-yellow", tracks: [ "Portuguese" ] }
  , { id: "humanities", name: "Humanas", tone: "tone-orange", tracks: [ "History", "Geography", "Society" ] }
  , { id: "sciences", name: "Natureza", tone: "tone-green", tracks: [ "Physics", "Chemistry", "Biology" ] }
  , { id: "math", name: "Matemática", tone: "tone-blue", tracks: [ "SchoolMath" ] }
  ]

minutesOn :: Plan -> Day -> Int
minutesOn plan day = fromMaybe 0 (Array.index plan.minutes (weekdayOf day))

nextExam :: Day -> Plan -> Maybe { name :: String, day :: Day }
nextExam today plan = Array.head (Array.sortWith _.day (Array.filter (\exam -> exam.day >= today) (Array.mapMaybe dated plan.exams)))
  where
  dated exam = { name: exam.name, day: _ } <$> (exam.date >>= fromIso)

steps :: Array Step
steps = [ Signup, Waiver, FirstRound, SecondRound, Results, Call ]

stepName :: Step -> String
stepName = case _ of
  Signup -> "Inscrição"
  Waiver -> "Isenção da taxa"
  FirstRound -> "Prova"
  SecondRound -> "Segunda fase"
  Results -> "Resultado"
  Call -> "Chamada"

type Upcoming = { deadline :: Deadline, day :: Day, left :: Int, isOwn :: Boolean }

upcoming :: Day -> Plan -> Array Upcoming
upcoming today plan = Array.sortWith _.day (Array.mapMaybe own plan.dates <> Array.mapMaybe tested plan.exams)
  where
  own deadline = (\day -> { deadline, day, left: day - today, isOwn: true }) <$> fromIso deadline.day
  tested exam = do
    date <- exam.date
    day <- fromIso date
    pure { deadline: { id: "exam-" <> exam.id, exam: exam.id, name: exam.name, step: FirstRound, day: date, warn: 7 }, day, left: day - today, isOwn: false }

alerts :: Day -> Plan -> Array Upcoming
alerts today plan = Array.filter (\one -> one.left >= 0 && one.left <= one.deadline.warn) (upcoming today plan)

whenLeft :: Int -> String
whenLeft = case _ of
  0 -> "é hoje"
  1 -> "é amanhã"
  left
    | left < 0 -> "já passou"
    | otherwise -> "em " <> show left <> " dias"

isFinished :: Topic -> Boolean
isFinished topic = topic.status == Learned || (not (Array.null topic.goals) && Array.all _.done topic.goals)

isCharged :: Plan -> Topic -> Boolean
isCharged plan topic = Array.any (\exam -> exam.id /= "enem") plan.exams || not (Array.elem topic.slug [ "polinomios-complexos", "fisica-moderna" ])

isStarted :: Topic -> Boolean
isStarted topic = topic.status == Learning || Array.any _.done topic.goals

isOpen :: Array Topic -> Topic -> Boolean
isOpen topics topic = isStarted topic || Array.all isPassed topic.prereqs
  where
  isPassed slug = maybe true isFinished (Array.find (\other -> other.slug == slug) topics)

focusOf :: Plan -> String -> Int
focusOf plan track = fromMaybe 100 (Object.lookup track plan.focus)

hitsOf :: Mock -> Int
hitsOf mock = sum (map _.right mock.parts)

totalOf :: Mock -> Int
totalOf mock = sum (map _.total mock.parts)

percentOf :: Mock -> Int
percentOf mock = if totalOf mock == 0 then 0 else round (100.0 * toNumber (hitsOf mock) / toNumber (totalOf mock))

weakest :: Plan -> Maybe String
weakest plan = weakMock plan <|> (Array.head (weakTracks plan) >>= areaOf)
  where
  areaOf track = _.id <$> Array.find (\area -> Array.elem track area.tracks) areas

weakMock :: Plan -> Maybe String
weakMock plan = do
  mock <- Array.last (Array.sortWith _.day (Array.filter (\m -> m.exam == "enem" && hitsOf m > 0) plan.mocks))
  low <- Array.head (Array.sortWith _.right mock.parts)
  if low.right * Array.length mock.parts * 10 < hitsOf mock * 9 then Just low.area else Nothing

drill :: Drill -> Plan -> Plan
drill fresh plan = plan { drills = maybe (Array.snoc plan.drills fresh) added (Array.findIndex (sameDrill fresh) plan.drills) }
  where
  added index = fromMaybe plan.drills (Array.modifyAt index (\old -> old { done = old.done + fresh.done, right = old.right + fresh.right }) plan.drills)

undrill :: Drill -> Plan -> Plan
undrill gone plan = plan { drills = Array.filter (not <<< sameDrill gone) plan.drills }

sameDrill :: Drill -> Drill -> Boolean
sameDrill a b = a.day == b.day && a.track == b.track && a.topic == b.topic && a.origin == b.origin

drilledOn :: Day -> String -> Plan -> Array Drill
drilledOn day track plan = Array.filter (\d -> d.day == toIso day && d.track == track && d.origin == Paper) plan.drills

tallyOf :: Array Drill -> Tally
tallyOf = foldl (\sum d -> { right: sum.right + d.right, done: sum.done + d.done }) { right: 0, done: 0 }

recentQuestions :: Int
recentQuestions = 60

weakTracks :: Plan -> Array String
weakTracks plan = map _.track (Array.sortBy lower (Array.filter isWeak measured))
  where
  latest = Array.reverse (Array.sortWith _.day (Array.takeEnd 400 plan.drills))
  recent track = foldl (\sum d -> if sum.done >= recentQuestions then sum else { right: sum.right + d.right, done: sum.done + d.done }) { right: 0, done: 0 } (Array.filter (\d -> d.track == track) latest)
  measured = Array.filter (\t -> t.done >= 10) (map (\track -> let t = recent track in { track, right: t.right, done: t.done }) (Array.nub (map _.track latest)))
  whole = { right: sum (map _.right measured), done: sum (map _.done measured) }
  isWeak t = t.right * 10 < t.done * 6 || (Array.length measured >= 2 && t.right * whole.done * 100 < whole.right * t.done * 85)
  lower a b = compare (a.right * b.done) (b.right * a.done)

pullOf :: Array String -> Plan -> String -> Number
pullOf weak plan track = toNumber (focusOf plan track) / 100.0 * (if Array.elem track weak then 1.5 else 1.0)

weakAll :: Plan -> Array String
weakAll plan = Array.nub (maybe [] tracksIn (weakMock plan) <> weakTracks plan)
  where
  tracksIn id = maybe [] _.tracks (Array.find (\area -> area.id == id) areas)

longestDay :: Plan -> Int
longestDay plan = fromMaybe 5 (Array.find (\index -> Array.index plan.minutes index == longest) [ 5, 6, 4, 3, 2, 1, 0 ])
  where
  longest = maximum plan.minutes

type Work = { spent :: Int, taken :: Array Item }

agenda :: Day -> Plan -> Array Topic -> Array Item
agenda = agendaWith { spent: 0, taken: [] }

agendaWith :: Work -> Day -> Plan -> Array Topic -> Array Item
agendaWith { spent, taken } day plan topics =
  if room <= 0 || daysLeft == Just 0 then [] else recalls <> special <> rehearsing <> fresh
  where
  weak = weakAll plan
  room = minutesOn plan day - spent
  daysLeft = (\exam -> exam.day - day) <$> nextExam day plan
  isEve = daysLeft == Just 1
  isClose = maybe false (_ <= 14) daysLeft

  mostRecalls
    | room < 30 = if Array.length (Array.filter (\t -> t.kind == Recall) taken) > 0 || weekdayOf day `mod` 2 == 1 then 0 else 1
    | room >= 180 || isClose = 3
    | otherwise = 2

  recalls = map recallOf (Array.take mostRecalls (Array.filter (\topic -> not (isTaken topic.slug)) (dueTopics day plan topics)))

  recallOf topic = (item Recall recallMinutes) { slug = topic.slug, track = topic.track }

  afterRecalls = room - sum (map _.minutes recalls)

  special
    | isEve = []
    | Array.any (\t -> Array.elem t.kind [ Writing, Rehearsal ]) taken = []
    | room >= 120 && isRehearsalDay = [ item Rehearsal (min 300 afterRecalls) ]
    | room >= 60 && isWritingDay = [ item Writing (min 60 afterRecalls) ]
    | otherwise = []

  since iso = maybe 0 (day - _) (fromIso iso)
  lastMock = maximum (map _.day plan.mocks)
  isRehearsalDay = weekdayOf day == longestDay plan && since (fromMaybe plan.started lastMock) >= maybe 21 (const 25) lastMock
  lastEssay = maximum (Array.mapMaybe _.finished plan.essays)
  isWritingDay = case lastEssay of
    Nothing -> weekdayOf day == longestDay plan || since plan.started > 7
    Just iso -> since iso > 7 || (since iso >= 4 && weekdayOf day == longestDay plan)

  left = afterRecalls - sum (map _.minutes special)

  rehearsing
    | not isClose || isEve || left < 30 || Array.null wanted = []
    | Array.any (\t -> t.kind == Practice) taken = []
    | otherwise = [ practiceOn 0 (min 45 left) ]

  forStudy = left - sum (map _.minutes rehearsing)

  fresh
    | isEve || forStudy < 15 = []
    | otherwise =
        let
          slots = max 1 (forStudy / 25)
          each = max 15 (min 60 (forStudy / slots) / 5 * 5)
          sizes = chunks slots
          pick wanted = choose weak each wanted (taken <> recalls) plan topics
          short = slots - sum (map (Array.length <<< _.goals) (pick sizes))
          found = if short <= 0 then pick sizes else pick (fromMaybe sizes (Array.modifyAt 0 (\size -> min 4 (size + short)) sizes))
        in
          if Array.null found && Array.null rehearsing && practices > 0 then map (\n -> practiceOn n (min 60 (forStudy / practices))) (Array.range 0 (practices - 1)) else found
        where
        practices = min (Array.length wanted) (if forStudy >= 80 then 2 else 1)

  isTaken slug = Array.any (\t -> t.slug == slug && t.slug /= "") taken

  practiceOn offset minutes = (item Practice (max 15 (minutes / 5 * 5))) { track = fromMaybe "SchoolMath" (Array.index wanted ((day + offset) `mod` max 1 (Array.length wanted))) }
  wanted = weighted (Array.filter (\track -> focusOf plan track > 0 && track /= "Writing") (Array.nub (map _.track topics)))
  weighted tracks = tracks <> Array.filter (\track -> pullOf weak plan track > 1.0) tracks

item :: Kind -> Int -> Item
item kind minutes = { kind, slug: "", track: "", goals: [], minutes, ticked: false, before: Nothing }

recallMinutes :: Int
recallMinutes = 15

dueTopics :: Day -> Plan -> Array Topic -> Array Topic
dueTopics day plan topics = map _.topic (Array.sortWith _.due (Array.mapMaybe waiting topics))
  where
  waiting topic = do
    kept <- Object.lookup topic.slug plan.kept
    due <- fromIso kept.due
    if due <= day && isFinished topic && kept.last /= toIso day && focusOf plan topic.track > 0 then Just { topic, due } else Nothing

chunks :: Int -> Array Int
chunks slots = Array.filter (_ > 0) (map size (Array.range 0 (pieces - 1)))
  where
  pieces = if slots > 9 then 4 else 3
  size index = min 4 ((slots + pieces - 1 - index) / pieces)

choose :: Array String -> Int -> Array Int -> Array Item -> Plan -> Array Topic -> Array Item
choose weak each sizes taken plan topics = (foldl step { items: [], used: map _.slug taken, tracks: map _.track (Array.filter (\t -> t.kind == Study) taken) } sizes).items
  where
  names = Array.filter (\track -> focusOf plan track > 0) (Array.nub (map _.track topics))

  candidates = Array.mapMaybe candidate names

  candidate track =
    let
      own = Array.filter (\topic -> topic.track == track) topics
      ready = Array.filter (\topic -> not (isFinished topic) && isOpen topics topic) own
      goals = own >>= _.goals
      covered = sum (map (\topic -> if isFinished topic then Array.length topic.goals else Array.length (Array.filter _.done topic.goals)) own)
    in
      if Array.null ready then Nothing
      else Just
        { track
        , queue: Array.filter isStarted ready <> Array.filter (not <<< isStarted) ready
        , score: toNumber covered / (toNumber (max 1 (Array.length goals)) * pullOf weak plan track)
        }

  step found size = case Array.head (fitting (\c -> not (Array.elem c.track found.tracks)) <> fitting (const true)) of
    Nothing -> found
    Just { track, topic } ->
      let
        goals = Array.take size (map _.text (Array.filter (not <<< _.done) topic.goals))
      in
        { items: Array.snoc found.items ((item Study (each * Array.length goals)) { slug = topic.slug, track = track, goals = goals })
        , used: Array.snoc found.used topic.slug
        , tracks: Array.snoc found.tracks track
        }
    where
    fitting isWanted = Array.mapMaybe open (Array.sortWith _.score (Array.filter isWanted candidates))
    open c = { track: c.track, topic: _ } <$> Array.find (\topic -> not (Array.elem topic.slug found.used)) c.queue

extra :: Day -> Plan -> Array Topic -> Maybe Item
extra day plan topics = case choose (weakAll plan) 25 [ 2 ] taken plan topics of
  [] -> Array.head (agendaWith { spent: 0, taken } day (plan { minutes = map (const 45) plan.minutes }) topics)
  found -> Array.head found
  where
  taken = maybe [] _.items plan.today

isDone :: Day -> Plan -> Array Topic -> Item -> Boolean
isDone day plan topics it = case it.kind of
  Study -> maybe true (\topic -> isFinished topic || Array.all (\goal -> goal.done || not (Array.elem goal.text it.goals)) topic.goals) (topicOf it.slug)
  Recall -> maybe false (\kept -> kept.last == toIso day) (Object.lookup it.slug plan.kept) || maybe true (not <<< isFinished) (topicOf it.slug)
  Writing -> it.ticked || Array.any (\essay -> essay.finished == Just (toIso day)) plan.essays
  Rehearsal -> it.ticked || Array.any (\mock -> mock.day == toIso day) plan.mocks
  Practice -> it.ticked || not (Array.null (drilledOn day it.track plan))
  where
  topicOf slug = Array.find (\topic -> topic.slug == slug) topics

wake :: Day -> Array Topic -> Array Topic -> Plan -> Plan
wake day topics planned plan =
  if Array.null topics then plan
  else if plan.ready then opened (noticed plan)
  else noticed plan
  where
  noticed before = foldl learn (before { kept = Object.filterWithKey (\slug _ -> Array.any (\topic -> topic.slug == slug && isFinished topic) topics) before.kept }) (Array.filter isFinished topics)

  learn current topic
    | Object.member topic.slug current.kept = current
    | otherwise = settleAs (Just (if Array.any _.done topic.goals then Good else Easy)) day topic.slug current

  opened current = case current.today of
    Just { day: opened' } | opened' == toIso day -> current
    _ -> current { today = Just { day: toIso day, items: agenda day current planned } }

keep :: Day -> Plan -> Memory.Outcome -> Int -> Kept
keep day plan { memory, days } times = { memory, last: toIso day, due: toIso (settle (day + clamp 1 longestWait days)), times }
  where
  settle wanted = fromMaybe wanted (Array.find (\other -> crowd other < 2) (Array.range wanted (wanted + 40)))
  crowd other = Array.length (Array.filter (\kept -> kept.due == toIso other) (Object.values plan.kept))

settleAs :: Maybe Grade -> Day -> String -> Plan -> Plan
settleAs grade day slug plan = plan { kept = Object.insert slug (maybe resting first grade) plan.kept }
  where
  others = plan { kept = Object.delete slug plan.kept }
  first chosen = keep day others (Memory.review chosen 0 Nothing) 0
  resting = (first Good) { due = "" }

waitFor :: Day -> String -> Plan -> Maybe Int
waitFor day slug plan = do
  kept <- Object.lookup slug plan.kept
  due <- fromIso kept.due
  pure (due - day)

longestWait :: Int
longestWait = 60

reshape :: Day -> Array Topic -> Plan -> Plan
reshape day topics plan = case plan.today of
  Just { items } ->
    let
      taken = Array.filter (isDone day plan topics) items
      spent = sum (map _.minutes taken)
    in
      plan { today = Just { day: toIso day, items: taken <> agendaWith { spent, taken } day plan topics } }
  Nothing -> plan

recordRecall :: Grade -> Day -> String -> Plan -> Plan
recordRecall grade day slug plan = case Object.lookup slug plan.kept of
  Nothing -> plan
  Just before ->
    let
      start = fromMaybe before (itemFor slug plan >>= _.before)
      elapsed = maybe 0 (day - _) (fromIso start.last)
      outcome = Memory.review grade elapsed (Just start.memory)
    in
      (withItem slug _ { before = Just start } plan) { kept = Object.insert slug (keep day (plan { kept = Object.delete slug plan.kept }) outcome (start.times + 1)) plan.kept }

remember :: Day -> String -> Plan -> Plan
remember = recordRecall Good

forget :: Day -> String -> Plan -> Plan
forget = recordRecall Again

takeBack :: String -> Plan -> Plan
takeBack slug plan = case itemFor slug plan >>= _.before of
  Nothing -> plan
  Just before -> restore slug before plan

restore :: String -> Kept -> Plan -> Plan
restore slug before plan = (withItem slug _ { before = Nothing } plan) { kept = Object.insert slug before plan.kept }

itemFor :: String -> Plan -> Maybe Item
itemFor slug plan = plan.today >>= \today -> Array.find (\it -> it.kind == Recall && it.slug == slug) today.items

withItem :: String -> (Item -> Item) -> Plan -> Plan
withItem slug change plan = plan { today = plan.today <#> \today -> today { items = map (\it -> if it.kind == Recall && it.slug == slug then change it else it) today.items } }

type Sheet = { plan :: Plan, topics :: Array Topic }

accomplish :: Day -> Item -> Sheet -> Sheet
accomplish day it { plan, topics } = case it.kind of
  Study ->
    let
      studied = map (\topic -> if topic.slug == it.slug then topic { goals = map (\goal -> if Array.elem goal.text it.goals then goal { done = true } else goal) topic.goals } else topic) topics
      finished = Array.any (\topic -> topic.slug == it.slug && isFinished topic) studied
    in
      { topics: studied
      , plan: if finished && isNothing (Object.lookup it.slug plan.kept) then plan { kept = Object.insert it.slug (keep day plan (Memory.review Good 0 Nothing) 0) plan.kept } else plan
      }
  Recall -> { plan: remember day it.slug plan, topics }
  Writing -> { plan: plan { essays = [ imagined ] }, topics }
  Rehearsal -> { plan: plan { mocks = Array.snoc plan.mocks { id: "", day: toIso day, exam: "", name: "", parts: [], essay: Nothing, scores: Nothing, taken: Nothing } }, topics }
  Practice -> { plan, topics }
  where
  imagined = { id: "", day: "", exam: "", theme: "", source: "", answers: [], text: "", marks: [], finished: Just (toIso day) }

settled :: Day -> Array Item -> Sheet -> Sheet
settled day items sheet = foldl (flip (accomplish day)) (sheet { plan = sheet.plan { today = Nothing } }) (Array.filter isReal items)
  where
  isReal it = it.kind /= Study || it.minutes >= 20 * Array.length it.goals || day `mod` 2 == 0

type Forecast = { day :: Day, items :: Array Item }

forecast :: Int -> Day -> Plan -> Array Topic -> Array Forecast
forecast count day plan topics = (foldl step { sheet: { plan, topics }, days: [] } (Array.range 0 (count - 1))).days
  where
  step { sheet, days } index =
    let
      date = day + index
      items = case sheet.plan.today of
        Just today | index == 0 && today.day == toIso day -> today.items
        _ -> agenda date sheet.plan sheet.topics
    in
      { sheet: settled date items sheet, days: Array.snoc days { day: date, items } }

finishing :: Day -> Plan -> Array Topic -> { day :: Maybe Day, left :: Int }
finishing day plan topics = go day { plan: plan { today = Nothing }, topics }
  where
  isWanted topic = focusOf plan topic.track > 0 && not (isFinished topic)
  horizon = day + 730
  lastDay = maybe horizon _.day (nextExam day plan)

  go date sheet
    | not (Array.any isWanted sheet.topics) = { day: Just (date - 1), left: 0 }
    | date >= lastDay = { day: Nothing, left: Array.length (Array.filter isWanted sheet.topics) }
    | otherwise = go (date + 1) (settled date (agenda date sheet.plan sheet.topics) sheet)

isMarked :: Essay -> Boolean
isMarked essay = Array.length essay.marks == 5 && Array.all (_ >= 0) essay.marks

duration :: Int -> String
duration minutes
  | minutes < 60 = show minutes <> " min"
  | minutes `mod` 60 == 0 = show (minutes / 60) <> " h"
  | otherwise = show (minutes / 60) <> " h " <> show (minutes `mod` 60)

scoreOf :: Mock -> Maybe Int
scoreOf mock = do
  scores <- mock.scores
  let values = Object.values scores <> Array.fromFoldable mock.essay
  if Object.size scores < 4 then Nothing else Just (sum values / Array.length values)
