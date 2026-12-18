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
  , sourceName
  , bancaOf
  , isJudgement
  , shownLetter
  , answerLabel
  , keyOwner
  , paperName
  , fetchJson
  ) where

import Prelude

import Data.Argonaut.Core (Json)
import Data.Argonaut.Decode (class DecodeJson, decodeJson, printJsonDecodeError)
import Data.Array as Array
import Data.Either (either)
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
import Lainbit.Fetch as Fetch
import Lainbit.Storage (Key)
import Lainbit.Storage as Storage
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
  , edition :: Maybe String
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

type Shelf = { exam :: String, edition :: Maybe String, year :: Int, area :: String, file :: String, count :: Int, topics :: Object Int }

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
      loaded <- Fetch.json path
      json <- maybe (throwError (error "As questões não carregaram. Confira a internet e tente de novo.")) pure loaded
      liftEffect (Ref.modify_ (Object.insert path json) fetchedFiles)
      pure json
  either (throwError <<< error <<< printJsonDecodeError) pure (decodeJson json)

shelves :: Aff (Array Shelf)
shelves = fetchJson "questions/index.json"

questionsIn :: Shelf -> Aff (Array Question)
questionsIn shelf = fetchJson ("questions/" <> shelf.file)

loadAnswers :: Effect Answers
loadAnswers = fromMaybe Object.empty <$> Storage.read answersKey

reviseAnswers :: (Answers -> Answers) -> Effect Answers
reviseAnswers change = do
  before <- loadAnswers
  let after = change before
  Storage.write answersKey after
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
    <> [ { indent: 1, text: "Gabarito oficial " <> keyOwner question.exam question.year <> ": " <> answerLabel question } ]
  where
  textsOf pieces = Array.mapMaybe _.text (Array.filter (\piece -> piece.kind /= Just "source") pieces)
  texts = textsOf (fromMaybe [] question.support)
  after = textsOf (fromMaybe [] question.below)
  context = if sum (map String.length texts) <= 600 then texts else []
  hasFigure = Array.any (isJust <<< _.image) (fromMaybe [] question.support <> fromMaybe [] question.below)
  figureNote = if hasFigure then [ "(Tem figura: abra a prova pelo link.)" ] else []
  option index text = { indent: 1, text: (if letterAt index == question.answer then "DONE " else "TODO ") <> text }

originOf :: Question -> String
originOf question = "[" <> sourceName question <> " " <> show question.year <> (if isJudgement question then ", item " else ", questão ") <> show question.number <> "](" <> question.source <> ")"

isCarded :: Question -> Array Block -> Boolean
isCarded question = Array.any (\block -> String.contains (Pattern (originOf question)) block.text)

letterAt :: Int -> String
letterAt index = fromMaybe "" (Array.index letters index)

letters :: Array String
letters = [ "A", "B", "C", "D", "E" ]

answersKey :: Key Answers
answersKey = Storage.key "lainbit.answers"

examName :: String -> String
examName = case _ of
  "enem" -> "Enem"
  "fuvest" -> "Fuvest"
  "unicamp" -> "Unicamp"
  "unesp" -> "Unesp"
  "caixa" -> "Caixa"
  "receita" -> "Receita Federal"
  "tjsp" -> "TJ-SP"
  "trt8" -> "TRT-8"
  "pfdelegado" -> "PF (Delegado)"
  "inssanalista" -> "INSS (Analista)"
  "pcal" -> "PC-AL"
  "pcro" -> "PC-RO"
  "pcse" -> "PC-SE"
  "tjam" -> "TJ-AM"
  "tjpa" -> "TJ-PA"
  "sefazal" -> "Sefaz-AL"
  "sefazdf" -> "SEEC-DF"
  "sefazrs" -> "Sefaz-RS"
  "sefazes" -> "Sefaz-ES"
  "sefazse" -> "Sefaz-SE (manhã)"
  "sefazse2" -> "Sefaz-SE (tarde)"
  "pcam" -> "PC-AM"
  "pcdf" -> "PC-DF"
  "pcpb" -> "PC-PB"
  "tjce" -> "TJ-CE"
  "trf1" -> "TRF-1"
  "trt7" -> "TRT-7"
  "trt10" -> "TRT-10"
  "trt8analista" -> "TRT-8 (Analista)"
  "tcerj" -> "TCE-RJ"
  "banrisul" -> "Banrisul"
  "banese" -> "Banese"
  "trt13" -> "TRT-13"
  "trt16" -> "TRT-16"
  "csjt" -> "CSJT (Juiz do Trabalho)"
  "cnu" -> "CNU"
  "cnubloco4" -> "CNU (Bloco 4)"
  "cnubloco8" -> "CNU (Bloco 8, tarde)"
  "cnubloco8lp" -> "CNU (Bloco 8, manhã)"
  "dpdf" -> "DPDF"
  "pcma" -> "PC-MA"
  "pcpe" -> "PC-PE"
  "sefazce" -> "Sefaz-CE"
  "tjrj" -> "TJ-RJ"
  "tjpr" -> "TJ-PR"
  other -> String.toUpper other

sourceName :: Question -> String
sourceName question = examName question.exam <> maybe "" (\edition -> " " <> String.toUpper edition) question.edition

keyOwner :: String -> Int -> String
keyOwner exam year = case exam of
  "enem" -> "do Inep"
  "fuvest" -> "da Fuvest"
  "unicamp" -> "da Comvest"
  "unesp" -> "da Vunesp"
  other -> case bancaOf other year of
    Just "Cebraspe" -> "do Cebraspe"
    Just banca -> "da " <> banca
    Nothing -> "da " <> examName other

bancaOf :: String -> Int -> Maybe String
bancaOf exam year = case exam of
  "bnb" | year >= 2024 -> Just "Cesgranrio"
  "pf" -> Just "Cebraspe"
  "prf" -> Just "Cebraspe"
  "inss" -> Just "Cebraspe"
  "bb" -> Just "Cesgranrio"
  "caixa" -> Just "Cesgranrio"
  "tjsp" -> Just "Vunesp"
  "trt8" -> Just "Cebraspe"
  "receita" -> Just "FGV"
  "basa" -> Just "Cesgranrio"
  "banrisul" -> Just "Cesgranrio"
  "banese" -> Just "Cesgranrio"
  "cnu" -> Just "Cesgranrio"
  "cnubloco4" -> Just "Cesgranrio"
  "cnubloco8" -> Just "Cesgranrio"
  "cnubloco8lp" -> Just "Cesgranrio"
  "trt13" -> Just "FGV"
  "trt16" -> Just "FGV"
  "csjt" -> Just "FGV"
  "sefazes" -> Just "FGV"
  "pcam" -> Just "FGV"
  "tjdft" -> Just "FGV"
  other
    | Array.elem other cebraspe -> Just "Cebraspe"
    | String.take 3 other == "trt" -> Just "FCC"
    | otherwise -> Nothing
  where
  cebraspe = [ "pfdelegado", "inssanalista", "anm", "bnb", "pcal", "pcro", "pcse", "stj", "tjam", "tjpa", "sefazal", "sefazdf", "sefazrs", "sefazse", "sefazse2", "pcdf", "pcpb", "depen", "stm", "trf1", "tjce", "trt7", "trt10", "trt8analista", "tcu", "tcerj", "dpu", "dpdf", "mpu", "pcma", "pcpe", "sefazce", "tjrj", "tjpr", "cnj" ]

isJudgement :: Question -> Boolean
isJudgement question = question.options == [ "Certo", "Errado" ]

shownLetter :: Question -> String -> String
shownLetter question letter
  | isJudgement question = if letter == "A" then "C" else "E"
  | otherwise = letter

answerLabel :: Question -> String
answerLabel question
  | isJudgement question = if question.answer == "A" then "Certo" else "Errado"
  | otherwise = question.answer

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
  saved <- Storage.readText languageKey
  pure (if saved == Just "es" then "es" else "en")

saveLanguage :: String -> Effect Unit
saveLanguage = Storage.writeText languageKey
