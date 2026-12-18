module Lainbit.Questions
  ( Area (..)
  , areaName
  , tracksOf
  , Language (..)
  , Shelf (..)
  , Figure (..)
  , Piece (..)
  , Option (..)
  , Question (..)
  , Answer (..)
  , Answers
  , Score (..)
  , letterOf
  , isRight
  , answered
  , carded
  , drillOf
  , scores
  , weakest
  , topicsOn
  , sourceName
  , creditOf
  , cardOf
  , isCarded
  , hasDrawnOptions
  ) where

import Data.Aeson (FromJSON (..), ToJSON, Value, withObject, withText, (.!=), (.:), (.:?))
import Data.Aeson.Types (Parser)
import Data.Char (chr, ord)
import Data.List (elemIndex, find, sortBy)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (isJust, listToMaybe, mapMaybe)
import Data.Ord (Down (..), comparing)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Time.Calendar (Day)
import GHC.Generics (Generic)
import Lainbit.Curriculum (curriculum)
import Lainbit.Exam (Board (..), Drill (..), Plan, boardName, weakTracks)
import Lainbit.Format (Kind (Done, Task), prefix, tagged)
import Lainbit.Outline (Block (..))
import Lainbit.Roadmap (Slug, Topic (..), Track (..))

data Area = Letters | Humanities | Nature | Numeracy
  deriving stock (Show, Eq, Ord, Enum, Bounded)

instance FromJSON Area where
  parseJSON =
    oneOf
      [ ("languages", Letters)
      , ("humanities", Humanities)
      , ("sciences", Nature)
      , ("math", Numeracy)
      ]

areaName :: Area -> Text
areaName = \case
  Letters -> "Linguagens"
  Humanities -> "Humanas"
  Nature -> "Natureza"
  Numeracy -> "Matemática"

tracksOf :: Area -> [Track]
tracksOf = \case
  Letters -> [Portuguese]
  Humanities -> [History, Geography, Society]
  Nature -> [Physics, Chemistry, Biology]
  Numeracy -> [SchoolMath]

data Language = English | Spanish
  deriving stock (Show, Read, Eq, Enum, Bounded)

instance FromJSON Language where
  parseJSON = oneOf [("en", English), ("es", Spanish)]

oneOf :: [(Text, a)] -> Value -> Parser a
oneOf names = withText "name" $ \name ->
  maybe (fail ("unknown name " <> T.unpack name)) pure (lookup name names)

boardOf :: Value -> Parser Board
boardOf = oneOf [("enem", Inep), ("fuvest", Fuvest), ("unicamp", Unicamp), ("unesp", Unesp)]

data Shelf = Shelf
  { exam :: Board
  , year :: Int
  , area :: Area
  , file :: Text
  , topics :: Map Slug Int
  }
  deriving stock (Show, Eq)

instance FromJSON Shelf where
  parseJSON = withObject "Shelf" $ \shelf ->
    Shelf
      <$> (shelf .: "exam" >>= boardOf)
      <*> shelf .: "year"
      <*> shelf .: "area"
      <*> shelf .: "file"
      <*> shelf .: "topics"

data Figure = Figure
  { image :: Text
  , width :: Int
  , height :: Int
  }
  deriving stock (Show, Eq, Generic)
  deriving anyclass (FromJSON)

data Piece
  = Passage Text
  | Heading Text
  | Credit Text
  | Drawing Figure
  deriving stock (Show, Eq)

instance FromJSON Piece where
  parseJSON value = withObject "Piece" read' value
    where
      read' piece = do
        image <- piece .:? "image" :: Parser (Maybe Text)
        kind <- piece .:? "kind" :: Parser (Maybe Text)
        case (image, kind) of
          (Just _, _) -> Drawing <$> parseJSON value
          (_, Just "title") -> Heading <$> piece .: "text"
          (_, Just "source") -> Credit <$> piece .: "text"
          _ -> Passage <$> piece .: "text"

data Option = Option
  { content :: Text
  , figure :: Maybe Figure
  }
  deriving stock (Show, Eq)

data Question = Question
  { code :: Text
  , exam :: Board
  , edition :: Maybe Text
  , year :: Int
  , booklet :: Text
  , number :: Int
  , topics :: [Slug]
  , language :: Maybe Language
  , support :: [Piece]
  , statement :: Text
  , below :: [Piece]
  , options :: [Option]
  , answer :: Int
  , source :: Maybe Text
  }
  deriving stock (Show, Eq)

instance FromJSON Question where
  parseJSON = withObject "Question" $ \question -> do
    contents <- question .: "options"
    figures <- question .:? "optionImages" .!= []
    letter <- question .: "answer"
    answer <-
      maybe
        (fail ("no option " <> T.unpack letter))
        pure
        (elemIndex letter (map letterOf [0 .. length contents - 1]))
    Question
      <$> question .: "id"
      <*> (question .: "exam" >>= boardOf)
      <*> question .:? "edition"
      <*> question .: "year"
      <*> question .: "booklet"
      <*> question .: "number"
      <*> question .: "topics"
      <*> question .:? "language"
      <*> question .:? "support" .!= []
      <*> question .: "statement"
      <*> question .:? "below" .!= []
      <*> pure (zipWith Option contents (figures <> repeat Nothing))
      <*> pure answer
      <*> question .:? "source"

letterOf :: Int -> Text
letterOf index = T.singleton (chr (ord 'A' + index))

data Answer = Answer
  { chosen :: Int
  , right :: Bool
  , day :: Day
  , topics :: [Slug]
  , times :: Int
  , carded :: Bool
  }
  deriving stock (Show, Eq, Generic)
  deriving anyclass (ToJSON, FromJSON)

type Answers = Map Text Answer

isRight :: Question -> Int -> Bool
isRight question = (== question.answer)

answered :: Day -> Question -> Int -> Answers -> Answers
answered day question chosen answers = Map.insert question.code answer answers
  where
    before = Map.lookup question.code answers
    answer =
      Answer
        { chosen
        , right = isRight question chosen
        , day
        , topics = question.topics
        , times = maybe 1 ((+ 1) . (.times)) before
        , carded = maybe False (.carded) before
        }

carded :: Question -> Answers -> Answers
carded question = Map.adjust (\answer -> answer {carded = True}) question.code

drillOf :: Day -> Question -> Int -> Maybe Drill
drillOf day question chosen = do
  topic <- find ((`elem` question.topics) . (.slug)) curriculum
  pure
    Drill
      { day
      , track = topic.track
      , topic = topic.slug
      , done = 1
      , right = fromEnum (isRight question chosen)
      }

data Score = Score
  { slug :: Slug
  , right :: Int
  , total :: Int
  }
  deriving stock (Show, Eq)

scores :: Answers -> [Score]
scores answers =
  sortBy
    (weaker <> comparing (Down . (.total)))
    [Score {slug, right, total} | (slug, (right, total)) <- tally]
  where
    tally =
      Map.toList $
        Map.fromListWith
          (\(right, total) (others, rest) -> (right + others, total + rest))
          [(slug, (fromEnum answer.right, 1)) | answer <- Map.elems answers, slug <- answer.topics]
    weaker one other = compare (one.right * other.total) (other.right * one.total)

weakest :: Plan -> Maybe Area
weakest plan = do
  track <- listToMaybe (weakTracks plan)
  find ((track `elem`) . tracksOf) [minBound .. maxBound]

topicsOn :: [Shelf] -> Map Slug Int
topicsOn = Map.unionsWith (+) . map (.topics)

sourceName :: Question -> Text
sourceName question = boardName question.exam <> maybe "" ((" " <>) . T.toUpper) question.edition

creditOf :: Board -> Text
creditOf = \case
  Inep -> "Inep"
  Unicamp -> "Comvest, Unicamp"
  Unesp -> "Vunesp, Unesp"
  board -> boardName board

keyOwner :: Board -> Text
keyOwner = \case
  Inep -> "do Inep"
  Unicamp -> "da Comvest"
  Unesp -> "da Vunesp"
  board -> "da " <> boardName board

cardOf :: Question -> [Block]
cardOf question =
  Block 0 (tagged (T.intercalate "\n\n" asked))
    : zipWith option [0 ..] question.options
      <> [Block 1 ("Gabarito oficial " <> keyOwner question.exam <> ": " <> letterOf question.answer)]
  where
    asked =
      originOf question
        : context
          <> ["(Tem figura: abra a prova pelo link.)" | any isDrawing (question.support <> question.below)]
          <> [question.statement]
          <> textsOf question.below
    texts = textsOf question.support
    context = if sum (map T.length texts) <= longestContext then texts else []
    option index one =
      Block 1 (prefix (if index == question.answer then Done else Task) <> one.content)
    isDrawing = \case
      Drawing _ -> True
      _ -> False

longestContext :: Int
longestContext = 600

textsOf :: [Piece] -> [Text]
textsOf = mapMaybe text'
  where
    text' = \case
      Passage text -> Just text
      Heading text -> Just text
      _ -> Nothing

originOf :: Question -> Text
originOf question = maybe place (\source -> "[" <> place <> "](" <> source <> ")") question.source
  where
    place = sourceName question <> " " <> shown question.year <> ", questão " <> shown question.number
    shown = T.pack . show

isCarded :: Question -> [Block] -> Bool
isCarded question = any ((originOf question `T.isInfixOf`) . (.text))

hasDrawnOptions :: Question -> Bool
hasDrawnOptions question = any (isJust . (.figure)) question.options
