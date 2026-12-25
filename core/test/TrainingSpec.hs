module TrainingSpec (spec) where

import Data.Map.Strict qualified as Map
import Data.Text qualified as T
import Data.Time.Calendar (Day, addDays, fromGregorian)
import Lainbit.Exam (Board (..))
import Lainbit.Questions
import Lainbit.Roadmap (Slug, Track (..))
import Lainbit.Training
import Test.Hspec

today :: Day
today = fromGregorian 2026 3 2

asked :: Int -> Slug -> Question
asked number topic =
  Question
    { code = "enem-2023-" <> T.pack (show number)
    , exam = Inep
    , edition = Nothing
    , year = 2023
    , booklet = "azul"
    , number
    , origin = Nothing
    , area = Just Nature
    , topics = [topic]
    , language = Nothing
    , support = []
    , statement = ""
    , below = []
    , options = [Option "a" Nothing, Option "b" Nothing]
    , answer = 1
    , source = Nothing
    }

missedOn, rightOn :: Integer -> Question -> Answers -> Answers
missedOn ago question = answered (addDays (-ago) today) question 0
rightOn ago question = answered (addDays (-ago) today) question 1

numbers :: [Pick] -> [(Int, Bool)]
numbers picks = [(pick.question.number, pick.wasMissed) | pick <- picks]

spec :: Spec
spec = describe "Training" $ do
  let pool = [asked number (if even number then "a" else "b") | number <- [1 .. 20]]

  it "takes turns between the common topics" $
    map fst (numbers (mixed today Map.empty ["a", "b"] [] pool))
      `shouldBe` [2, 1, 4, 3, 6, 5, 8, 7, 10, 9]

  it "brings back up to three missed questions, the oldest first, but not from today" $ do
    let answers = foldr ($) Map.empty (zipWith ($) [missedOn 1, missedOn 3, missedOn 0] pool)
    filter snd (numbers (mixed today answers ["a", "b"] [] pool)) `shouldBe` [(2, True), (1, True)]

  it "repeats the oldest answers when nothing new is left" $ do
    let few = take 3 pool
        answers = foldr ($) Map.empty (zipWith ($) [rightOn 1, rightOn 9, missedOn 0] few)
    numbers (focused today answers few) `shouldBe` [(2, False), (1, False), (3, False)]
    numbers (retaken answers few) `shouldBe` [(3, True)]

  it "keeps the foreign language apart from the subject it belongs to" $ do
    let shelf exam = Shelf exam 2023 Nothing Letters "" 1 (Map.fromList [("lingua-estrangeira", 5)])
        spanish = Subject Portuguese (Just Spanish)
    covers (OnSubject spanish) (shelf Inep) `shouldBe` True
    covers (OnSubject spanish) (shelf Fuvest) `shouldBe` False
    covers (OnSubject (Subject Portuguese Nothing)) (shelf Inep) `shouldBe` False
    aimed (Subject Physics Nothing) (OnTopic "lingua-estrangeira")
      `shouldBe` OnSubject (Subject Portuguese (Just English))
    map subjectName (subjects Fuvest) `shouldNotContain` ["Espanhol"]
