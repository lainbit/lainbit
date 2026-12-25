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
  , topicsOn
  , missedFrom
  , holds
  , Origin (..)
  , sourceName
  , placeOf
  , isJudgement
  , shownLetter
  , answerLabel
  , cardOf
  , isCarded
  , hasDrawnOptions
  ) where

import Control.Applicative (optional)
import Data.Aeson (FromJSON (..), ToJSON, Value, withObject, (.!=), (.:), (.:?))
import Data.Aeson.Types (Parser)
import Data.Char (chr, ord)
import Data.List (elemIndex, find, sortBy)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe, isJust, mapMaybe, maybeToList)
import Data.Ord (Down (..), comparing)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Time.Calendar (Day)
import GHC.Generics (Generic)
import Lainbit.Board (examName)
import Lainbit.Curriculum (curriculum)
import Lainbit.Exam (Board (..), Drill (..), boardName)
import Lainbit.Format (Kind (Done, Task), prefix, tagged)
import Lainbit.Outline (Block (..))
import Lainbit.Paper
import Lainbit.Roadmap (Slug, Topic (..))

boardOf :: Value -> Parser Board
boardOf = oneOf [(code, board) | (board, code) <- boardCodes]

boardCodes :: [(Board, Text)]
boardCodes = [(Inep, "enem"), (Fuvest, "fuvest"), (Unicamp, "unicamp"), (Unesp, "unesp")]

data Shelf = Shelf
  { exam :: Board
  , year :: Int
  , edition :: Maybe Text
  , area :: Area
  , file :: Text
  , count :: Int
  , topics :: Map Slug Int
  }
  deriving stock (Show, Eq)

instance FromJSON Shelf where
  parseJSON = withObject "Shelf" $ \shelf ->
    Shelf
      <$> (shelf .: "exam" >>= boardOf)
      <*> shelf .: "year"
      <*> shelf .:? "edition"
      <*> shelf .: "area"
      <*> shelf .: "file"
      <*> shelf .: "count"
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

data Origin = Origin
  { name :: Text
  , banca :: Text
  }
  deriving stock (Show, Eq, Generic)
  deriving anyclass (FromJSON)

data Question = Question
  { code :: Text
  , exam :: Board
  , edition :: Maybe Text
  , year :: Int
  , booklet :: Text
  , number :: Int
  , origin :: Maybe Origin
  , area :: Maybe Area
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
      <*> (fromMaybe Other <$> optional (question .: "exam" >>= boardOf))
      <*> question .:? "edition"
      <*> question .: "year"
      <*> question .: "booklet"
      <*> question .: "number"
      <*> pure Nothing
      <*> optional (question .: "area")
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

topicsOn :: [Shelf] -> Map Slug Int
topicsOn = Map.unionsWith (+) . map (.topics)

missedFrom :: Board -> Answers -> [Text]
missedFrom board answers =
  [ code
  | name <- maybeToList (lookup board boardCodes)
  , (code, answer) <- Map.toList answers
  , not answer.right
  , (name <> "-") `T.isPrefixOf` code
  ]

holds :: [Text] -> Shelf -> Bool
holds codes shelf = any (edition `T.isPrefixOf`) codes
  where
    edition =
      foldMap (<> "-") $
        maybeToList (lookup shelf.exam boardCodes)
          <> [T.pack (show shelf.year)]
          <> maybeToList shelf.edition

sourceName :: Question -> Text
sourceName question =
  maybe (examName question.exam) (.name) question.origin
    <> maybe "" ((" " <>) . T.toUpper) question.edition

placeOf :: Question -> Text
placeOf question =
  sourceName question
    <> " "
    <> shown question.year
    <> (if isJudgement question then ", item " else ", questão ")
    <> shown question.number
  where
    shown = T.pack . show

isJudgement :: Question -> Bool
isJudgement question = map (.content) question.options == ["Certo", "Errado"]

shownLetter :: Question -> Int -> Text
shownLetter question index
  | isJudgement question = if index == 0 then "C" else "E"
  | otherwise = letterOf index

answerLabel :: Question -> Text
answerLabel question
  | isJudgement question = if question.answer == 0 then "Certo" else "Errado"
  | otherwise = letterOf question.answer

keyOwner :: Question -> Text
keyOwner question = maybe (boardOwner question.exam) (ownerOf . (.banca)) question.origin
  where
    ownerOf banca
      | banca `elem` ["Cebraspe", "IBADE", "Igeduc", "Selecon"] = "do " <> banca
      | otherwise = "da " <> banca

boardOwner :: Board -> Text
boardOwner = \case
  Inep -> "do Inep"
  Unicamp -> "da Comvest"
  Unesp -> "da Vunesp"
  board -> "da " <> boardName board

cardOf :: Question -> [Block]
cardOf question =
  Block 0 (tagged (T.intercalate "\n\n" asked))
    : zipWith option [0 ..] question.options
      <> [Block 1 ("Gabarito oficial " <> keyOwner question <> ": " <> answerLabel question)]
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
    place = placeOf question

isCarded :: Question -> [Block] -> Bool
isCarded question = any ((originOf question `T.isInfixOf`) . (.text))

hasDrawnOptions :: Question -> Bool
hasDrawnOptions question = any (isJust . (.figure)) question.options
