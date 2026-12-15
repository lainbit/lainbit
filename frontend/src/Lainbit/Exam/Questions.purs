module Lainbit.Exam.Questions
  ( Question
  , Piece
  , Figure
  , Shelf
  , Answer
  , Answers
  , Score
  , shelves
  , questionsIn
  , loadAnswers
  , reviseAnswers
  , answered
  , carded
  , scores
  , countFor
  , cardOf
  , isCarded
  , letterAt
  , letters
  , answersKey
  , loadLanguage
  , saveLanguage
  , hasFigureOptions
  , examName
  , keyOwner
  , paperName
  , fetchJson
  ) where

import Prelude

import Control.Promise (toAffE)
import Data.Argonaut.Core (Json, stringify)
import Data.Argonaut.Decode (class DecodeJson, decodeJson, parseJson, printJsonDecodeError)
import Data.Argonaut.Encode (encodeJson)
import Data.Array as Array
import Data.Either (either, hush)
import Data.Foldable (foldl, sum)
import Data.Maybe (Maybe(..), fromMaybe, isJust, maybe)
import Data.String (Pattern(..), joinWith)
import Data.String as String
import Data.Tuple (Tuple(..))
import Effect (Effect)
import Effect.Aff (Aff, error, throwError)
import Effect.Class (liftEffect)
import Effect.Ref (Ref)
import Effect.Ref as Ref
import Effect.Unsafe (unsafePerformEffect)
import Foreign.Object (Object)
import Foreign.Object as Object
import Lainbit.Browser (call, get, page, thing)
import Lainbit.Dom (store, stored)
import Lainbit.Types (Block)

type Piece =
  { text :: Maybe String
  , kind :: Maybe String
  , image :: Maybe String
  , alt :: Maybe String
  , width :: Maybe Int
  , height :: Maybe Int
  }

type Figure = { image :: String, alt :: String, width :: Int, height :: Int }

type Question =
  { id :: String
  , exam :: String
  , year :: Int
  , day :: Int
  , booklet :: String
  , number :: Int
  , area :: String
  , topics :: Array String
  , language :: Maybe String
  , support :: Maybe (Array Piece)
  , statement :: String
  , below :: Maybe (Array Piece)
  , options :: Array String
  , optionImages :: Maybe (Array (Maybe Figure))
  , answer :: String
  , source :: String
  , key :: String
  }

type Shelf = { exam :: String, year :: Int, area :: String, file :: String, count :: Int, topics :: Object Int }

type Answer = { chosen :: String, right :: Boolean, day :: String, area :: String, topics :: Array String, times :: Int, carded :: Boolean }

type Answers = Object Answer

type Score = { slug :: String, right :: Int, total :: Int }

fetchedFiles :: Ref (Object Json)
fetchedFiles = unsafePerformEffect (Ref.new Object.empty)

fetchJson :: forall a. DecodeJson a => String -> Aff a
fetchJson path = do
  kept <- liftEffect (Object.lookup path <$> Ref.read fetchedFiles)
  json <- case kept of
    Just json -> pure json
    Nothing -> do
      response <- toAffE (call "fetch" [ thing path ] page)
      isOk <- liftEffect (get "ok" response)
      unless isOk (throwError (error "As questões não carregaram. Confira a internet e tente de novo."))
      json <- toAffE (call "json" [] response)
      liftEffect (Ref.modify_ (Object.insert path json) fetchedFiles)
      pure json
  either (throwError <<< error <<< printJsonDecodeError) pure (decodeJson json)

shelves :: Aff (Array Shelf)
shelves = fetchJson "questions/index.json"

questionsIn :: Shelf -> Aff (Array Question)
questionsIn shelf = fetchJson ("questions/" <> shelf.file)

loadAnswers :: Effect Answers
loadAnswers = do
  saved <- stored answersKey
  pure (fromMaybe Object.empty (saved >>= \text -> hush (parseJson text >>= decodeJson)))

reviseAnswers :: (Answers -> Answers) -> Effect Answers
reviseAnswers change = do
  before <- loadAnswers
  let after = change before
  store answersKey (stringify (encodeJson after))
  pure after

answered :: String -> Question -> String -> Answers -> Answers
answered day question chosen answers = Object.insert question.id
  { chosen
  , right: chosen == question.answer
  , day
  , area: question.area
  , topics: question.topics
  , times: maybe 1 (\old -> old.times + 1) before
  , carded: maybe false _.carded before
  }
  answers
  where
  before = Object.lookup question.id answers

carded :: String -> Answers -> Answers
carded id = Object.update (\answer -> Just answer { carded = true }) id

scores :: Answers -> Array Score
scores answers = Array.sortBy weaker (map toScore (Object.toUnfoldable tally))
  where
  tally = foldl add Object.empty (Object.values answers)
  add found answer = foldl (\acc slug -> Object.alter (Just <<< bump answer <<< fromMaybe { right: 0, total: 0 }) slug acc) found answer.topics
  bump answer score = { right: score.right + (if answer.right then 1 else 0), total: score.total + 1 }
  toScore (Tuple slug score) = { slug, right: score.right, total: score.total }
  weaker a b = compare (a.right * b.total) (b.right * a.total) <> compare b.total a.total

countFor :: String -> Array Shelf -> Int
countFor slug = sum <<< map (fromMaybe 0 <<< Object.lookup slug <<< _.topics)

cardOf :: Question -> Array Block
cardOf question =
  [ { indent: 0, text: joinWith "\n\n" ([ originOf question ] <> context <> figureNote <> [ question.statement ] <> after) <> " #card" } ]
    <> Array.mapWithIndex option question.options
    <> [ { indent: 1, text: "Gabarito oficial " <> keyOwner question.exam <> ": " <> question.answer } ]
  where
  textsOf pieces = Array.mapMaybe _.text (Array.filter (\piece -> piece.kind /= Just "source") pieces)
  texts = textsOf (fromMaybe [] question.support)
  after = textsOf (fromMaybe [] question.below)
  context = if sum (map String.length texts) <= 600 then texts else []
  hasFigure = Array.any (isJust <<< _.image) (fromMaybe [] question.support <> fromMaybe [] question.below)
  figureNote = if hasFigure then [ "(Tem figura: abra a prova pelo link.)" ] else []
  option index text = { indent: 1, text: (if letterAt index == question.answer then "DONE " else "TODO ") <> text }

originOf :: Question -> String
originOf question = "[" <> examName question.exam <> " " <> show question.year <> ", questão " <> show question.number <> "](" <> question.source <> ")"

isCarded :: Question -> Array Block -> Boolean
isCarded question = Array.any (\block -> String.contains (Pattern (originOf question)) block.text)

letterAt :: Int -> String
letterAt index = fromMaybe "" (Array.index letters index)

letters :: Array String
letters = [ "A", "B", "C", "D", "E" ]

answersKey :: String
answersKey = "lainbit.answers"

examName :: String -> String
examName = case _ of
  "enem" -> "Enem"
  "fuvest" -> "Fuvest"
  "unicamp" -> "Unicamp"
  "unesp" -> "Unesp"
  other -> String.toUpper other

keyOwner :: String -> String
keyOwner = case _ of
  "enem" -> "do Inep"
  "fuvest" -> "da Fuvest"
  "unicamp" -> "da Comvest"
  "unesp" -> "da Vunesp"
  other -> "da " <> examName other

paperName :: Question -> String
paperName question = case question.exam of
  "enem" -> "caderno " <> question.booklet
  _ -> "prova " <> question.booklet

hasFigureOptions :: Question -> Boolean
hasFigureOptions question = Array.any isJust (fromMaybe [] question.optionImages)

languageKey :: String
languageKey = "lainbit.language"

loadLanguage :: Effect String
loadLanguage = do
  saved <- stored languageKey
  pure (if saved == Just "es" then "es" else "en")

saveLanguage :: String -> Effect Unit
saveLanguage = store languageKey
