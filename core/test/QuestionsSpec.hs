module QuestionsSpec (spec) where

import Data.Aeson qualified as Aeson
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Time.Calendar (Day, fromGregorian)
import Lainbit.Exam (Board (..), Drill (..), Plan (..), blank, drilled, weakTracks)
import Lainbit.Flashcard (Flashcard (..), flashcards)
import Lainbit.Flashcard qualified as Flashcard
import Lainbit.Outline (Block (..))
import Lainbit.Questions
import Lainbit.Roadmap (Track (..))
import Test.Hspec

today :: Day
today = fromGregorian 2026 3 2

question :: Question
question =
  Question
    { code = "enem-1"
    , exam = Inep
    , edition = Just "ppl"
    , year = 2023
    , booklet = "azul"
    , number = 7
    , origin = Nothing
    , area = Just Nature
    , topics = ["cinematica", "leis-newton"]
    , language = Nothing
    , support = [Passage "Um carro anda.", Credit "INEP"]
    , statement = "Qual a velocidade?"
    , below = []
    , options = [Option "1 m/s" Nothing, Option "2 m/s" Nothing]
    , answer = 1
    , source = Just "https://a.b/p.pdf"
    }

spec :: Spec
spec = describe "Questions" $ do
  it "reads a question as the web writes it" $
    Aeson.eitherDecode
      "{\"id\":\"enem-1\",\"exam\":\"enem\",\"edition\":\"ppl\",\"year\":2023,\"day\":1,\"booklet\":\"azul\",\"number\":7,\"area\":\"sciences\",\"topics\":[\"cinematica\",\"leis-newton\"],\"support\":[{\"text\":\"Um carro anda.\"},{\"text\":\"INEP\",\"kind\":\"source\"}],\"statement\":\"Qual a velocidade?\",\"options\":[\"1 m/s\",\"2 m/s\"],\"answer\":\"B\",\"source\":\"https://a.b/p.pdf\"}"
      `shouldBe` Right question

  it "refuses an answer that is not among the options" $
    ( Aeson.decode
        "{\"id\":\"a\",\"exam\":\"enem\",\"year\":1,\"booklet\":\"a\",\"number\":1,\"topics\":[],\"statement\":\"\",\"options\":[\"1\"],\"answer\":\"C\"}"
        :: Maybe Question
    )
      `shouldBe` Nothing

  it "keeps the last answer, how many times it came and the card" $ do
    let once = carded question (answered today question 0 Map.empty)
        twice = answered today question 1 once
    fmap (.right) (Map.lookup "enem-1" once) `shouldBe` Just False
    fmap (\one -> (one.right, one.times, one.carded)) (Map.lookup "enem-1" twice)
      `shouldBe` Just (True, 2, True)

  it "knows which papers hold the missed questions" $ do
    let wrong = answered today question {code = "enem-2023-ppl-7"} 0 Map.empty
        shelf edition = Shelf Inep 2023 edition Nature "" 1 Map.empty
    missedFrom Inep wrong `shouldBe` ["enem-2023-ppl-7"]
    missedFrom Fuvest wrong `shouldBe` []
    holds (missedFrom Inep wrong) (shelf (Just "ppl")) `shouldBe` True
    holds (missedFrom Inep wrong) (shelf (Just "x")) `shouldBe` False

  it "puts the weakest topics first" $ do
    let other = question {code = "enem-2", topics = ["leis-newton"]}
        answers = answered today other 1 (answered today question 0 Map.empty)
    scores answers `shouldBe` [Score "cinematica" 0 1, Score "leis-newton" 1 2]

  it "makes a card with the right option marked" $ do
    let blocks = cardOf question
    isCarded question blocks `shouldBe` True
    isCarded question [Block 0 "outra"] `shouldBe` False
    case flashcards blocks of
      [card] -> do
        map (.right) (concat card.options) `shouldBe` [False, True]
        card.front
          `shouldBe` ("[Enem PPL 2023, questão 7](https://a.b/p.pdf)\n\nUm carro anda.\n\nQual a velocidade?" :: Text)
      cards -> expectationFailure (show cards)

  it "adds up the answers of a day and finds the weak track" $ do
    let answer topic track right = drilled Drill {day = today, track, topic, done = 1, right}
        plan = foldr ($) blank (replicate 10 (answer "a" Physics 0) <> replicate 10 (answer "b" Biology 1))
    length plan.drills `shouldBe` 2
    weakTracks plan `shouldBe` [Physics]

  it "reads a plan saved before there were drills" $ do
    let old =
          "{\"started\":null,\"exams\":[],\"week\":[1],\"weights\":[],\"kept\":{},\"current\":null,\"written\":[],\"rehearsed\":[]}"
    Aeson.eitherDecode old `shouldBe` Right blank {exams = [], week = [1]}
