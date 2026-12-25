module Lainbit.Drills
  ( Booklet (..)
  , originOf
  , Deal (..)
  , topicOf
  , Since (..)
  , Filters (..)
  , unfiltered
  , isFiltered
  , Desk (..)
  , examHere
  , scope
  , tallied
  , countIn
  , bancasIn
  , examsIn
  , listed
  , careerAnswers
  , missedIn
  , answeredIn
  , Stream (..)
  , started
  , wanted
  , arrived
  , facing
  , replying
  , advanced
  , Group (..)
  , groups
  , dailyGoal
  , resultsOn
  , streakOn
  ) where

import Data.Aeson (FromJSON)
import Data.Char (ord)
import Data.List (partition, sortOn)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe, isJust, listToMaybe)
import Data.Ord (Down (..))
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import Data.Time.Calendar (Day, addDays, showGregorian, toGregorian)
import GHC.Generics (Generic)
import Lainbit.CivilService (civilService)
import Lainbit.Questions (Answer (..), Answers, Origin (..), Question (..))
import Lainbit.Roadmap (Slug, Topic (..))

data Booklet = Booklet
  { exam :: Text
  , name :: Text
  , banca :: Text
  , year :: Int
  , file :: Text
  , count :: Int
  , topics :: Map Slug Int
  }
  deriving stock (Show, Eq, Generic)
  deriving anyclass (FromJSON)

originOf :: Booklet -> Origin
originOf booklet = Origin {name = booklet.name, banca = booklet.banca}

data Deal = Anything | Mistakes | About Slug
  deriving stock (Show, Read, Eq)

topicOf :: Deal -> Maybe Slug
topicOf = \case
  About slug -> Just slug
  _ -> Nothing

data Since = Ever | TwoYears | FiveYears
  deriving stock (Show, Read, Eq, Enum, Bounded)

data Filters = Filters
  { banca :: Maybe Text
  , since :: Since
  , exam :: Maybe Text
  }
  deriving stock (Show, Read, Eq)

unfiltered :: Filters
unfiltered = Filters {banca = Nothing, since = Ever, exam = Nothing}

isFiltered :: Filters -> Bool
isFiltered = (/= unfiltered)

data Desk = Desk
  { today :: Day
  , deal :: Deal
  , filters :: Filters
  , onlyMissed :: Bool
  }
  deriving stock (Show, Eq)

yearOf :: Day -> Int
yearOf day = let (year, _, _) = toGregorian day in fromInteger year

isRecent :: Desk -> Booklet -> Bool
isRecent desk booklet = case desk.filters.since of
  Ever -> True
  TwoYears -> booklet.year >= yearOf desk.today - 1
  FiveYears -> booklet.year >= yearOf desk.today - 4

covers :: Deal -> Booklet -> Bool
covers deal booklet = maybe True (`Map.member` booklet.topics) (topicOf deal)

narrowed :: Desk -> [Booklet] -> [Booklet]
narrowed desk = filter fits
  where
    fits booklet =
      covers desk.deal booklet
        && isRecent desk booklet
        && maybe True (== booklet.banca) desk.filters.banca

examHere :: Desk -> [Booklet] -> Maybe Text
examHere desk booklets = case desk.filters.exam of
  Just exam | any ((== exam) . (.exam)) (narrowed desk booklets) -> Just exam
  _ -> Nothing

scope :: Desk -> [Booklet] -> [Booklet]
scope desk booklets = case examHere desk booklets of
  Just exam -> filter ((== exam) . (.exam)) near
  Nothing -> near
  where
    near = narrowed desk booklets

tallied :: [Booklet] -> Map Slug Int
tallied = Map.unionsWith (+) . map (.topics)

countIn :: Deal -> Booklet -> Int
countIn deal booklet = maybe booklet.count (\slug -> Map.findWithDefault 0 slug booklet.topics) (topicOf deal)

bancasIn :: Desk -> [Booklet] -> [(Text, Int)]
bancasIn desk booklets = sortOn (Down . snd) (Map.toList (Map.union found none))
  where
    none = Map.fromList [(booklet.banca, 0) | booklet <- booklets]
    found =
      Map.fromListWith
        (+)
        [ (booklet.banca, countIn desk.deal booklet)
        | booklet <- booklets
        , covers desk.deal booklet
        , isRecent desk booklet
        ]

examsIn :: Desk -> [Booklet] -> [(Text, Text, Int)]
examsIn desk booklets =
  sortOn
    (\(_, name, _) -> name)
    [(exam, name, total) | (exam, (name, total)) <- Map.toList counts]
  where
    counts =
      Map.fromListWith
        (\(name, more) (_, total) -> (name, more + total))
        [(booklet.exam, (booklet.name, countIn desk.deal booklet)) | booklet <- narrowed desk booklets]

listed :: [Text] -> Text
listed names = case reverse names of
  final : rest@(_ : _) -> T.intercalate ", " (reverse rest) <> " e " <> final
  _ -> T.concat names

careerAnswers :: Answers -> Answers
careerAnswers = Map.filter (any (`Set.member` slugs) . (.topics))
  where
    slugs = Set.fromList (map (.slug) civilService)

missedIn :: Deal -> Answers -> Answers
missedIn deal = Map.filter (\answer -> not answer.right && isAbout deal answer.topics)

isAbout :: Deal -> [Slug] -> Bool
isAbout deal slugs = maybe True (`elem` slugs) (topicOf deal)

paperOf :: Text -> Text
paperOf code = fromMaybe code (T.stripSuffix "-" (T.dropWhileEnd (/= '-') code))

keyOf :: Booklet -> Text
keyOf booklet = booklet.exam <> "-" <> T.pack (show booklet.year)

answeredIn :: Desk -> Answers -> [Booklet] -> Map Text Int
answeredIn desk answers booklets =
  Map.fromListWith
    (+)
    [ (paper, 1)
    | (code, answer) <- Map.toList answers
    , isAbout desk.deal answer.topics
    , not (desk.onlyMissed && answer.right)
    , let paper = paperOf code
    , paper `Set.member` papers
    ]
  where
    papers = Set.fromList (map keyOf booklets)

data Stream = Stream
  { waiting :: [Booklet]
  , order :: [Question]
  , at :: Int
  , picked :: Maybe Int
  , isTurning :: Bool
  }
  deriving stock (Show, Eq)

started :: Desk -> Answers -> [Booklet] -> Stream
started desk answers booklets =
  Stream {waiting = papers, order = [], at = 0, picked = Nothing, isTurning = False}
  where
    here = scope desk booklets
    done = answeredIn desk answers here
    answeredOf booklet = Map.findWithDefault 0 (keyOf booklet) done
    papers
      | desk.onlyMissed = filter ((> 0) . answeredOf) here
      | otherwise = shuffled open <> closed
    (open, closed) = partition (\booklet -> answeredOf booklet < countIn desk.deal booklet) here
    shuffled = sortOn (\booklet -> (booklet.year < yearOf desk.today - 2, scattered desk.today (keyOf booklet)))

scattered :: Day -> Text -> Int
scattered day name =
  T.foldl'
    (\total letter -> (total * 31 + ord letter) `mod` 999983)
    7
    (name <> T.pack (showGregorian day))

papersAtOnce, questionsAhead :: Int
papersAtOnce = 8
questionsAhead = 10

wanted :: Stream -> [Booklet]
wanted stream
  | length stream.order - 1 - stream.at < questionsAhead = take papersAtOnce stream.waiting
  | otherwise = []

arrived :: Desk -> Answers -> [Question] -> Stream -> Stream
arrived desk answers found stream =
  stream
    { waiting = drop papersAtOnce stream.waiting
    , order = stream.order <> freshFirst answers (dealt fitting)
    }
  where
    fitting =
      filter
        (\question -> isAbout desk.deal question.topics && (not desk.onlyMissed || isMissed question))
        found
    isMissed question = maybe False (not . (.right)) (Map.lookup question.code answers)
    dealt
      | isJust desk.filters.exam = sortOn (\question -> (question.year, question.number))
      | otherwise = sortOn (scattered desk.today . (.code))

freshFirst :: Answers -> [Question] -> [Question]
freshFirst answers questions = fresh <> known
  where
    (known, fresh) = partition ((`Map.member` answers) . (.code)) questions

facing :: Stream -> Maybe Question
facing stream = listToMaybe (drop stream.at stream.order)

replying :: Int -> Stream -> Stream
replying index stream = stream {picked = Just index}

advanced :: Desk -> Answers -> Stream -> Stream
advanced desk answers stream
  | stream.at + 1 < length stream.order = turned {at = stream.at + 1}
  | otherwise = turned {at = 0, order = freshFirst answers (filter isLeft stream.order)}
  where
    turned = stream {picked = Nothing, isTurning = True}
    isLeft question = not desk.onlyMissed || maybe True (not . (.right)) (Map.lookup question.code answers)

data Group = Group
  { name :: Text
  , isMixed :: Bool
  , slugs :: [Slug]
  }
  deriving stock (Show, Eq)

groups :: [Group]
groups =
  [ Group
      "Caem em quase todo concurso"
      True
      [ "portugues-concursos"
      , "raciocinio-logico"
      , "matematica-concursos"
      , "informatica-concursos"
      , "direito-constitucional"
      , "direito-administrativo"
      , "administracao-publica"
      ]
  , Group
      "Direito"
      False
      [ "direito-civil"
      , "processo-civil"
      , "direito-penal"
      , "processo-penal"
      , "legislacao-penal-especial"
      , "direitos-humanos"
      , "direito-do-trabalho"
      , "processo-do-trabalho"
      , "direito-previdenciario"
      ]
  , Group
      "Contas, impostos e bancos"
      False
      [ "contabilidade-geral"
      , "direito-tributario"
      , "estatistica-concursos"
      , "matematica-financeira"
      , "conhecimentos-bancarios"
      , "vendas-negociacao"
      ]
  , Group
      "Educação"
      False
      [ "didatica"
      , "psicologia-educacao"
      , "curriculo-escolar"
      , "legislacao-educacional"
      , "educacao-inclusiva"
      , "alfabetizacao-letramento"
      , "gestao-escolar"
      ]
  ]

dailyGoal :: Int
dailyGoal = 10

resultsOn :: Day -> Answers -> [Bool]
resultsOn day answers = [answer.right | answer <- Map.elems answers, answer.day == day]

streakOn :: Day -> Answers -> Int
streakOn today answers = length (takeWhile (`Set.member` days) (iterate (addDays (-1)) latest))
  where
    days = Set.fromList (map (.day) (Map.elems answers))
    latest = if today `Set.member` days then today else addDays (-1) today
