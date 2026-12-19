module Lainbit.Exam
  ( Plan (..)
  , Chosen (..)
  , Board (..)
  , Weight (..)
  , Kept (..)
  , Agenda (..)
  , Item (..)
  , Task (..)
  , Change (..)
  , Drill (..)
  , drilled
  , weakAll
  , weakTracks
  , Ending (..)
  , blank
  , scoresOf
  , boardName
  , examName
  , rhythms
  , levels
  , subjects
  , topicsIn
  , tracksIn
  , weightOf
  , revised
  , wake
  , agenda
  , itemsOf
  , pending
  , isDone
  , studied
  , extra
  , forecast
  , finishing
  , nextExam
  , daysUntil
  , waitFor
  , dueTopics
  , recall
  , restore
  , settleAs
  , weekdayOf
  , isFinished
  , isStarted
  , isOpen
  , known
  ) where

import Data.Aeson (FromJSON (..), ToJSON (..), Value (..), defaultOptions, genericParseJSON)
import Data.List (find, nub, partition, sortBy, sortOn)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe, isJust, listToMaybe, mapMaybe)
import Data.Ord (Down (..), clamp)
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Time.Calendar (Day, addDays, dayOfWeek, diffDays, fromGregorian)
import GHC.Generics (Generic)
import Lainbit.Board (Board (..), boardName, examName)
import Lainbit.Curriculum (curriculum)
import Lainbit.Dates (Chosen (..), Deadline)
import Lainbit.Essay (Essay (..))
import Lainbit.Mock (Mock (..), Sitting, weakArea)
import Lainbit.Paper (tracksOf)
import Lainbit.Progress (Mark (..), Progress (..), TopicProgress (..))
import Lainbit.Roadmap (Course (Enem), Slug, Topic (..), Track (Writing), trackCourse)
import Lainbit.Sisu (Choices (..), latestScores, unchosen)
import Lainbit.Srs (CardState, Grade (..))
import Lainbit.Srs qualified as Srs
import Lainbit.Study qualified as Study

data Weight = Excluded | Normal | Priority
  deriving stock (Show, Eq, Ord, Enum, Bounded, Generic)
  deriving anyclass (ToJSON, FromJSON)

data Kept = Kept
  { state :: CardState
  , due :: Maybe Day
  , times :: Int
  }
  deriving stock (Show, Eq, Generic)
  deriving anyclass (ToJSON, FromJSON)

data Task
  = Study Track Slug [Text]
  | Recall Track Slug (Maybe Kept)
  | Compose
  | Rehearse
  | Practice Track
  deriving stock (Show, Eq, Generic)
  deriving anyclass (ToJSON, FromJSON)

data Item = Item
  { task :: Task
  , minutes :: Int
  , ticked :: Bool
  }
  deriving stock (Show, Eq, Generic)
  deriving anyclass (ToJSON, FromJSON)

data Agenda = Agenda
  { day :: Day
  , items :: [Item]
  }
  deriving stock (Show, Eq, Generic)
  deriving anyclass (ToJSON, FromJSON)

data Drill = Drill
  { day :: Day
  , track :: Track
  , topic :: Slug
  , done :: Int
  , right :: Int
  }
  deriving stock (Show, Eq, Generic)
  deriving anyclass (ToJSON, FromJSON)

data Plan = Plan
  { started :: Maybe Day
  , exams :: [Chosen]
  , week :: [Int]
  , weights :: Map Track Weight
  , kept :: Map Slug Kept
  , current :: Maybe Agenda
  , written :: Set Day
  , rehearsed :: Set Day
  , drills :: [Drill]
  , essays :: [Essay]
  , mocks :: [Mock]
  , goals :: Map Board Int
  , sitting :: Maybe Sitting
  , sisu :: Choices
  , dates :: [Deadline]
  }
  deriving stock (Show, Eq, Generic)
  deriving anyclass (ToJSON)

instance FromJSON Plan where
  parseJSON = genericParseJSON defaultOptions . completed
    where
      completed = \case
        Object saved | Object usual <- toJSON blank -> Object (saved <> usual)
        other -> other

blank :: Plan
blank =
  Plan
    { started = Nothing
    , exams = [enrolled Inep]
    , week = [90, 90, 90, 90, 90, 150, 0]
    , weights = Map.empty
    , kept = Map.empty
    , current = Nothing
    , written = Set.empty
    , rehearsed = Set.empty
    , drills = []
    , essays = []
    , mocks = []
    , goals = Map.empty
    , sitting = Nothing
    , sisu = unchosen
    , dates = []
    }

scoresOf :: Plan -> [Int]
scoresOf plan = fromMaybe (latestScores plan.mocks plan.essays) plan.sisu.mine

writingDays :: Plan -> Set Day
writingDays plan = plan.written <> Set.fromList (mapMaybe (.finished) plan.essays)

rehearsalDays :: Plan -> Set Day
rehearsalDays plan = plan.rehearsed <> Set.fromList (map (.day) plan.mocks)

rhythms :: [(Text, [Int])]
rhythms =
  [ ("Pouco", [30, 30, 30, 30, 30, 60, 0])
  , ("Médio", blank.week)
  , ("Bastante", [180, 180, 180, 180, 180, 240, 60])
  ]

levels :: [Int]
levels = [0, 15, 30, 45, 60, 90, 120, 150, 180, 240, 300, 360, 480]

enrolled :: Board -> Chosen
enrolled board =
  Chosen {board, label = if board == Other then "Minha prova" else boardName board, date = Nothing}

data Change
  = Enrol Board
  | Schedule Board (Maybe Day)
  | Entitle Text
  | Rhythm [Int]
  | Spend Int Int
  | Weigh Track Weight
  | Begin
  | Tick Int
  | Forget Slug
  | StudyMore

revised :: Day -> Progress -> Change -> Plan -> Plan
revised today progress change plan = case change of
  Enrol board -> plan {exams = toggledBoard board plan.exams}
  Schedule board date -> plan {exams = [if one.board == board then one {date} else one | one <- plan.exams]}
  Entitle label -> plan {exams = [if one.board == Other then one {label} else one | one <- plan.exams]}
  Rhythm week
    | week == plan.week -> plan
    | otherwise -> reshape today progress plan {week}
  Spend weekday minutes ->
    let after = plan {week = replaced weekday minutes plan.week}
     in if weekday == weekdayOf today then reshape today progress after else after
  Weigh track weight -> reshape today progress plan {weights = Map.insert track weight plan.weights}
  Begin -> wake today progress plan {started = Just today}
  Tick index -> maybe plan (tick today progress index plan) (listToMaybe (drop index (itemsOf plan)))
  Forget slug -> recall Again today slug plan
  StudyMore -> maybe plan (\more -> withItems (<> [more]) plan) (extra today progress plan)

toggledBoard :: Board -> [Chosen] -> [Chosen]
toggledBoard board exams
  | length others == length exams = exams <> [enrolled board]
  | null others = exams
  | otherwise = others
  where
    others = filter ((/= board) . (.board)) exams

replaced :: Int -> a -> [a] -> [a]
replaced index value values = [if at == index then value else old | (at, old) <- zip [0 ..] values]

withItems :: ([Item] -> [Item]) -> Plan -> Plan
withItems change plan = plan {current = fmap (\now -> now {items = change now.items}) plan.current}

itemsOf :: Plan -> [Item]
itemsOf plan = maybe [] (.items) plan.current

pending :: Day -> Progress -> Plan -> [Item]
pending today progress plan = filter (not . isDone today progress plan) (itemsOf plan)

subjects :: Plan -> [Topic]
subjects plan
  | any ((/= Inep) . (.board)) plan.exams = charged
  | otherwise = filter ((`notElem` ["polinomios-complexos", "fisica-moderna"]) . (.slug)) charged

charged :: [Topic]
charged = filter ((== Enem) . trackCourse . (.track)) curriculum

tracksIn :: Plan -> [Track]
tracksIn = nub . map (.track) . subjects

topicsIn :: Plan -> Track -> [Topic]
topicsIn plan track = filter ((== track) . (.track)) (subjects plan)

weightOf :: Plan -> Track -> Weight
weightOf plan track = Map.findWithDefault Normal track plan.weights

isPlanned :: Plan -> Track -> Bool
isPlanned plan track = weightOf plan track /= Excluded

isFinished, isStarted :: Progress -> Topic -> Bool
isFinished progress topic =
  markOf progress topic == Just Done
    || (not (null topic.goals) && all (`Set.member` done) topic.goals)
  where
    done = Study.goalsDone progress topic
isStarted progress topic = markOf progress topic == Just Studying || not (Set.null (Study.goalsDone progress topic))

markOf :: Progress -> Topic -> Maybe Mark
markOf progress topic = Map.lookup topic.slug progress.topics >>= (.mark)

isOpen :: Progress -> Plan -> Topic -> Bool
isOpen progress plan topic = isStarted progress topic || all passed topic.prereqs
  where
    passed slug = maybe True (isFinished progress) (find ((== slug) . (.slug)) (subjects plan))

known :: Topic -> Progress -> TopicProgress
known topic progress
  | not (isFinished progress topic) = TopicProgress {mark = Just Done, doneGoals = done}
  | all (`Set.member` done) topic.goals = TopicProgress {mark = Just Studying, doneGoals = Set.empty}
  | otherwise = TopicProgress {mark = Just Studying, doneGoals = done}
  where
    done = Study.goalsDone progress topic

nextExam :: Day -> Plan -> Maybe Chosen
nextExam today plan = listToMaybe (sortOn (.date) (filter (maybe False (>= today) . (.date)) plan.exams))

daysUntil :: Day -> Plan -> Maybe Int
daysUntil today plan = daysFrom today <$> (nextExam today plan >>= (.date))

daysFrom :: Day -> Day -> Int
daysFrom from to = fromIntegral (diffDays to from)

weekdayOf :: Day -> Int
weekdayOf day = fromEnum (dayOfWeek day) - 1

ordinal :: Day -> Int
ordinal = daysFrom (fromGregorian 1970 1 1)

minutesOn :: Plan -> Day -> Int
minutesOn plan day = sum (take 1 (drop (weekdayOf day) plan.week))

longestDay :: Plan -> Int
longestDay plan = fromMaybe 5 (find isLongest [5, 6, 4, 3, 2, 1, 0])
  where
    isLongest index = take 1 (drop index plan.week) == [maximum (0 : plan.week)]

drilled :: Drill -> Plan -> Plan
drilled fresh plan
  | any isSame plan.drills =
      plan {drills = map (\old -> if isSame old then added old else old) plan.drills}
  | otherwise = plan {drills = plan.drills <> [fresh]}
  where
    isSame old = (old.day, old.track, old.topic) == (fresh.day, fresh.track, fresh.topic)
    added old = old {done = old.done + fresh.done, right = old.right + fresh.right}

data Tally = Tally
  { hits :: Int
  , tries :: Int
  }

weakTracks :: Plan -> [Track]
weakTracks plan =
  map
    fst
    (sortBy (\(_, one) (_, other) -> compare (one.hits * other.tries) (other.hits * one.tries)) weak)
  where
    latest = sortOn (Down . (.day)) (take recentDrills (reverse plan.drills))
    measured =
      [ (track, tally)
      | track <- nub (map (.track) latest)
      , let tally = recent (filter ((== track) . (.track)) latest)
      , tally.tries >= 10
      ]
    recent = foldl counting (Tally 0 0)
    counting tally drill
      | tally.tries >= recentQuestions = tally
      | otherwise = Tally {hits = tally.hits + drill.right, tries = tally.tries + drill.done}
    whole = Tally {hits = sum (map ((.hits) . snd) measured), tries = sum (map ((.tries) . snd) measured)}
    weak = filter (isWeak . snd) measured
    isWeak tally =
      tally.hits * 10 < tally.tries * 6
        || (length measured >= 2 && tally.hits * whole.tries * 100 < whole.hits * tally.tries * 85)

weakAll :: Plan -> [Track]
weakAll plan = nub (foldMap tracksOf (weakArea plan.mocks) <> weakTracks plan)

recentDrills, recentQuestions :: Int
recentDrills = 400
recentQuestions = 60

pullOf :: Plan -> Track -> Double
pullOf plan track =
  (if weightOf plan track == Priority then 2 else 1)
    * (if track `elem` weakAll plan then 1.5 else 1)

data Work = Work
  { spent :: Int
  , taken :: [Item]
  }

agenda :: Day -> Progress -> Plan -> [Item]
agenda = agendaAfter (Work 0 [])

agendaAfter :: Work -> Day -> Progress -> Plan -> [Item]
agendaAfter work today progress plan
  | room <= 0 || daysLeft == Just 0 = []
  | otherwise = recalls <> special <> rehearsing <> fresh
  where
    room = minutesOn plan today - work.spent
    daysLeft = daysUntil today plan
    isEve = daysLeft == Just 1
    isClose = maybe False (<= 14) daysLeft
    tasks = map (.task) work.taken
    isLongest = weekdayOf today == longestDay plan

    mostRecalls
      | room < 30 = if any isRecall tasks || odd (weekdayOf today) then 0 else 1
      | room >= 180 || isClose = 3
      | otherwise = 2
    recalls =
      [ item recallMinutes (Recall topic.track topic.slug Nothing)
      | topic <-
          take
            mostRecalls
            ( filter
                ((`notElem` mapMaybe slugOf work.taken) . (.slug))
                (dueAmong (subjects plan) today progress plan)
            )
      ]
    afterRecalls = room - total recalls

    special
      | isEve || any (`elem` [Compose, Rehearse]) tasks = []
      | room >= 120 && isRehearsalDay = [item (min 300 afterRecalls) Rehearse]
      | room >= 60 && isWritingDay = [item (min 60 afterRecalls) Compose]
      | otherwise = []
    since = maybe 0 (`daysFrom` today)
    isRehearsalDay =
      isLongest && case Set.lookupMax (rehearsalDays plan) of
        Nothing -> since plan.started >= 21
        latest -> since latest >= 25
    isWritingDay = case Set.lookupMax (writingDays plan) of
      Nothing -> isLongest || since plan.started > 7
      latest -> since latest > 7 || (since latest >= 4 && isLongest)
    left = afterRecalls - total special

    rehearsing
      | not isClose || isEve || left < 30 || null wanted || any isPractice tasks = []
      | otherwise = [practice 0 (min 45 left)]
    forStudy = left - total rehearsing

    fresh
      | isEve || forStudy < 15 = []
      | null found && null rehearsing =
          [practice turn (min 60 (forStudy `div` practices)) | turn <- [0 .. practices - 1]]
      | otherwise = found
    slots = max 1 (forStudy `div` 25)
    each = max 15 (min 60 (forStudy `div` slots) `div` 5 * 5)
    sizes = chunks slots
    pick asked = choose each asked (work.taken <> recalls) progress plan
    short = slots - sum (map (length . goalsOf) (pick sizes))
    found
      | short <= 0 = pick sizes
      | otherwise =
          pick [if at == (0 :: Int) then min 4 (size + short) else size | (at, size) <- zip [0 ..] sizes]
    practices = min (length wanted) (if forStudy >= 80 then 2 else 1)

    practice turn minutes =
      item
        (max 15 (minutes `div` 5 * 5))
        (Practice (wanted !! ((ordinal today + turn) `mod` length wanted)))
    planned = filter (\track -> isPlanned plan track && track /= Writing) (tracksIn plan)
    wanted = planned <> filter ((> 1) . pullOf plan) planned

item :: Int -> Task -> Item
item minutes task = Item {task, minutes, ticked = False}

total :: [Item] -> Int
total = sum . map (.minutes)

recallMinutes :: Int
recallMinutes = 15

isRecall, isPractice :: Task -> Bool
isRecall = \case Recall {} -> True; _ -> False
isPractice = \case Practice _ -> True; _ -> False

slugOf :: Item -> Maybe Slug
slugOf one = case one.task of
  Study _ slug _ -> Just slug
  Recall _ slug _ -> Just slug
  _ -> Nothing

goalsOf :: Item -> [Text]
goalsOf one = case one.task of
  Study _ _ goals -> goals
  _ -> []

dueTopics :: Day -> Progress -> Plan -> [Topic]
dueTopics = dueAmong curriculum

dueAmong :: [Topic] -> Day -> Progress -> Plan -> [Topic]
dueAmong topics today progress plan = map snd (sortOn fst (mapMaybe waiting topics))
  where
    waiting topic = case Map.lookup topic.slug plan.kept of
      Just now
        | Just due <- now.due
        , due <= today
        , now.state.seen /= Just today
        , isFinished progress topic
        , isPlanned plan topic.track ->
            Just (due, topic)
      _ -> Nothing

chunks :: Int -> [Int]
chunks slots = filter (> 0) [min 4 ((slots + pieces - 1 - index) `div` pieces) | index <- [0 .. pieces - 1]]
  where
    pieces = if slots > 9 then 4 else 3

data Candidate = Candidate
  { subject :: Track
  , queue :: [Topic]
  , score :: Double
  }

choose :: Int -> [Int] -> [Item] -> Progress -> Plan -> [Item]
choose each sizes taken progress plan = go sizes (mapMaybe slugOf taken) [track | Study track _ _ <- map (.task) taken]
  where
    candidates = sortOn (.score) (mapMaybe candidate (filter (isPlanned plan) (tracksIn plan)))
    candidate track
      | null ready = Nothing
      | otherwise =
          Just
            Candidate
              { subject = track
              , queue = begun <> untouched
              , score = covered / (goals * pullOf plan track)
              }
      where
        own = topicsIn plan track
        ready = filter (\topic -> not (isFinished progress topic) && isOpen progress plan topic) own
        (begun, untouched) = partition (isStarted progress) ready
        goals = fromIntegral (max 1 (sum (map (length . (.goals)) own)))
        covered = fromIntegral (sum (map reached own))
        reached topic
          | isFinished progress topic = length topic.goals
          | otherwise = length (filter (`Set.member` Study.goalsDone progress topic) topic.goals)
    go [] _ _ = []
    go (size : rest) used tracks = case mapMaybe open (unseen <> candidates) of
      [] -> []
      topic : _ ->
        let goals = take size (filter (`Set.notMember` Study.goalsDone progress topic) topic.goals)
         in item (each * length goals) (Study topic.track topic.slug goals)
              : go rest (topic.slug : used) (topic.track : tracks)
      where
        unseen = filter ((`notElem` tracks) . (.subject)) candidates
        open one = find ((`notElem` used) . (.slug)) one.queue

extra :: Day -> Progress -> Plan -> Maybe Item
extra today progress plan =
  listToMaybe
    ( choose 25 [2] taken progress plan
        <> agendaAfter (Work 0 taken) today progress plan {week = map (const 45) plan.week}
    )
  where
    taken = itemsOf plan

isDone :: Day -> Progress -> Plan -> Item -> Bool
isDone today progress plan one = case one.task of
  Study _ slug goals -> maybe True (reached goals) (Study.topicAt slug)
  Recall _ slug _ ->
    (Map.lookup slug plan.kept >>= (.state.seen)) == Just today
      || maybe True (not . isFinished progress) (Study.topicAt slug)
  Compose -> today `Set.member` writingDays plan
  Rehearse -> today `Set.member` rehearsalDays plan
  Practice _ -> one.ticked
  where
    reached goals topic =
      isFinished progress topic
        || all (`Set.member` Study.goalsDone progress topic) (filter (`elem` topic.goals) goals)

studied :: Day -> Item -> Plan -> Progress -> Maybe (Topic, TopicProgress)
studied today one plan progress = case one.task of
  Study _ slug goals -> change (Set.fromList goals) <$> Study.topicAt slug
  _ -> Nothing
  where
    change goals topic
      | isDone today progress plan one =
          let rest = Study.goalsDone progress topic `Set.difference` goals
           in (topic, TopicProgress {mark = if Set.null rest then Nothing else Just Studying, doneGoals = rest})
      | otherwise = (topic, reaching goals topic progress)

reaching :: Set Text -> Topic -> Progress -> TopicProgress
reaching goals topic progress = TopicProgress {mark = Just (if isWhole then Done else Studying), doneGoals}
  where
    doneGoals = Study.goalsDone progress topic <> goals
    isWhole = isFinished progress topic || all (`Set.member` doneGoals) topic.goals

tick :: Day -> Progress -> Int -> Plan -> Item -> Plan
tick today progress index plan one = case one.task of
  Study {} -> plan
  Recall _ slug before
    | done -> maybe id (restore slug) before plan
    | otherwise -> recall Good today slug plan
  Compose -> plan {written = flipped plan.written}
  Rehearse -> plan {rehearsed = flipped plan.rehearsed}
  Practice _ -> withItems (replaced index one {ticked = not done}) plan
  where
    done = isDone today progress plan one
    flipped = if done then Set.delete today else Set.insert today

recall :: Grade -> Day -> Slug -> Plan -> Plan
recall grade today slug plan = case Map.lookup slug plan.kept of
  Nothing -> plan
  Just now ->
    let start =
          fromMaybe
            now
            (listToMaybe [before | Recall _ same (Just before) <- map (.task) (itemsOf plan), same == slug])
     in (keeping (Just start) slug plan)
          { kept = Map.insert slug (keep today slug plan grade (Just start.state) (start.times + 1)) plan.kept
          }

restore :: Slug -> Kept -> Plan -> Plan
restore slug before plan = (keeping Nothing slug plan) {kept = Map.insert slug before plan.kept}

keeping :: Maybe Kept -> Slug -> Plan -> Plan
keeping before slug = withItems (map change)
  where
    change one = case one.task of
      Recall track same _ | same == slug -> one {task = Recall track slug before}
      _ -> one

keep :: Day -> Slug -> Plan -> Grade -> Maybe CardState -> Int -> Kept
keep today slug plan grade before times = Kept {state, due = Just (fromMaybe wanted (find isQuiet [wanted .. addDays 40 wanted])), times}
  where
    state = Srs.review today grade before
    wanted = addDays (clamp (1, longestWait) (diffDays state.due today)) today
    isQuiet day = length (filter ((== Just day) . (.due)) (Map.elems (Map.delete slug plan.kept))) < 2

longestWait :: Integer
longestWait = 60

waitFor :: Day -> Slug -> Plan -> Maybe Int
waitFor today slug plan = daysFrom today <$> (Map.lookup slug plan.kept >>= (.due))

wake :: Day -> Progress -> Plan -> Plan
wake today progress plan
  | isJust plan.started && fmap (.day) plan.current /= Just today =
      noticed {current = Just Agenda {day = today, items = agenda today progress noticed}}
  | otherwise = noticed
  where
    finished = filter (isFinished progress) curriculum
    remaining = Map.restrictKeys plan.kept (Set.fromList (map (.slug) finished))
    noticed = foldl notice plan {kept = remaining} finished
    notice now topic = learn today (if Set.null (Study.goalsDone progress topic) then Easy else Good) topic now

learn :: Day -> Grade -> Topic -> Plan -> Plan
learn today grade topic plan
  | topic.slug `Map.member` plan.kept = plan
  | otherwise = settleAs (Just grade) today topic.slug plan

settleAs :: Maybe Grade -> Day -> Slug -> Plan -> Plan
settleAs grade today slug plan = plan {kept = Map.insert slug (maybe resting first grade) plan.kept}
  where
    first chosen = keep today slug plan chosen Nothing 0
    resting = (first Good) {due = Nothing}

reshape :: Day -> Progress -> Plan -> Plan
reshape today progress plan = withItems renewed plan
  where
    renewed items =
      let taken = filter (isDone today progress plan) items
       in taken <> agendaAfter (Work (total taken) taken) today progress plan

data Sheet = Sheet
  { plan :: Plan
  , progress :: Progress
  }

settled :: Day -> [Item] -> Sheet -> Sheet
settled day items sheet = foldl (accomplish day) sheet {plan = sheet.plan {current = Nothing}} (filter isReal items)
  where
    isReal one = case one.task of
      Study _ _ goals -> one.minutes >= 20 * length goals || even (ordinal day)
      _ -> True

accomplish :: Day -> Sheet -> Item -> Sheet
accomplish day sheet@Sheet {plan, progress} one = case one.task of
  Study _ slug goals -> maybe sheet (reach (Set.fromList goals)) (Study.topicAt slug)
  Recall _ slug _ -> Sheet {plan = recall Good day slug plan, progress}
  Compose -> Sheet {plan = plan {written = Set.insert day plan.written}, progress}
  Rehearse -> Sheet {plan = plan {rehearsed = Set.insert day plan.rehearsed}, progress}
  Practice _ -> sheet
  where
    reach goals topic =
      let after = progress {topics = Map.insert topic.slug (reaching goals topic progress) progress.topics}
       in Sheet {plan = if isFinished after topic then learn day Good topic plan else plan, progress = after}

forecast :: Int -> Day -> Progress -> Plan -> [Agenda]
forecast count today progress plan = go count today Sheet {plan, progress}
  where
    go 0 _ _ = []
    go left day sheet = Agenda {day, items} : go (left - 1 :: Int) (succ day) (settled day items sheet)
      where
        items = case sheet.plan.current of
          Just now | now.day == day -> now.items
          _ -> agenda day sheet.progress sheet.plan

data Ending = Covered Day | Missing Int
  deriving stock (Show, Eq)

finishing :: Day -> Progress -> Plan -> Ending
finishing today progress plan = go today Sheet {plan = plan {current = Nothing}, progress}
  where
    lastDay = fromMaybe (addDays 730 today) (nextExam today plan >>= (.date))
    go day sheet
      | null missing = Covered (pred day)
      | day >= lastDay = Missing (length missing)
      | otherwise = go (succ day) (settled day (agenda day sheet.progress sheet.plan) sheet)
      where
        missing =
          [topic | topic <- subjects plan, isPlanned plan topic.track, not (isFinished sheet.progress topic)]
