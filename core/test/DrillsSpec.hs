module DrillsSpec (spec) where

import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Text qualified as T
import Data.Time.Calendar (Day, addDays, fromGregorian)
import Lainbit.Board (Board (Other))
import Lainbit.CivilService (civilService)
import Lainbit.Drills
import Lainbit.Outline (Block (..))
import Lainbit.Questions
import Lainbit.Roadmap (Topic (..))
import Test.Hspec

today :: Day
today = fromGregorian 2026 12 25

booklet :: Text -> Text -> Int -> [(Text, Int)] -> Booklet
booklet exam banca year topics =
  Booklet
    { exam
    , name = T.toUpper exam
    , banca
    , year
    , file = exam
    , count = sum (map snd topics)
    , topics = Map.fromList topics
    }

booklets :: [Booklet]
booklets =
  [ booklet "pf" "Cebraspe" 2018 [("direito-penal", 2), ("raciocinio-logico", 1)]
  , booklet "pf" "Cebraspe" 2025 [("direito-penal", 3)]
  , booklet "tjsp" "Vunesp" 2026 [("direito-civil", 4)]
  ]

question :: Text -> Int -> Text -> Question
question paper number topic =
  Question
    { code = paper <> "-" <> T.pack (show number)
    , exam = Other
    , edition = Nothing
    , year = 2025
    , booklet = "Agente"
    , number
    , origin = Just Origin {name = "PF", banca = "Cebraspe"}
    , area = Nothing
    , topics = [topic]
    , language = Nothing
    , support = []
    , statement = "Julgue o item."
    , below = []
    , options = [Option "Certo" Nothing, Option "Errado" Nothing]
    , answer = 1
    , source = Nothing
    }

desk :: Desk
desk = Desk {today, deal = Anything, filters = unfiltered, onlyMissed = False}

only, from :: Text -> Filters
only banca = Filters {banca = Just banca, since = Ever, exam = Nothing}
from exam = Filters {banca = Nothing, since = Ever, exam = Just exam}

recent :: Filters
recent = Filters {banca = Nothing, since = TwoYears, exam = Nothing}

spec :: Spec
spec = describe "public exam drills" $ do
  it "narrows the papers by board, year and topic" $ do
    map (.exam) (scope desk {filters = only "Vunesp"} booklets) `shouldBe` ["tjsp"]
    map (.year) (scope desk {filters = recent} booklets) `shouldBe` [2025, 2026]
    map (.year) (scope desk {deal = About "raciocinio-logico"} booklets) `shouldBe` [2018]

  it "shows the other papers when the chosen exam has none left" $ do
    let wantedDesk = desk {deal = About "direito-civil", filters = from "pf"}
    examHere wantedDesk booklets `shouldBe` Nothing
    map (.exam) (scope wantedDesk booklets) `shouldBe` ["tjsp"]

  it "keeps boards without questions in the list" $
    bancasIn desk {deal = About "direito-civil"} booklets `shouldBe` [("Vunesp", 4), ("Cebraspe", 0)]

  it "adds up the questions of every topic" $
    Map.lookup "direito-penal" (tallied booklets) `shouldBe` Just 5

  it "goes on to the fresh questions and starts over at the end" $ do
    let one = question "pf-2025" 1 "direito-penal"
        two = question "pf-2025" 2 "direito-penal"
        inOrder = desk {filters = from "pf"}
        answers = answered today one 1 Map.empty
        stream = arrived inOrder answers [one, two] (started inOrder answers booklets)
    fmap (.code) (facing stream) `shouldBe` Just "pf-2025-2"
    let later = advanced inOrder answers (replying 0 stream)
    fmap (.code) (facing later) `shouldBe` Just "pf-2025-1"
    later.picked `shouldBe` Nothing
    fmap (.code) (facing (advanced inOrder answers later)) `shouldBe` Just "pf-2025-2"

  it "only opens papers with mistakes when retaking" $ do
    let wrong = question "pf-2025" 1 "direito-penal"
        right = question "tjsp-2026" 1 "direito-civil"
        answers = answered today wrong 0 (answered today right 1 Map.empty)
        retake = desk {deal = Mistakes, onlyMissed = True}
        stream = started retake answers booklets
    map (.file) (wanted stream) `shouldBe` ["pf"]
    map (.code) (arrived retake answers [wrong, question "pf-2025" 2 "direito-penal"] stream).order
      `shouldBe` ["pf-2025-1"]

  it "counts the days in a row, even before today's first answer" $ do
    let on day number = answered day (question "pf-2025" number "direito-penal") 1
        answers = on (addDays (-1) today) 1 (on (addDays (-2) today) 2 Map.empty)
    streakOn today answers `shouldBe` 2
    streakOn today (on today 3 answers) `shouldBe` 3
    resultsOn today (on today 3 answers) `shouldBe` [True]

  it "words a right or wrong item the way the exam does" $ do
    let one = question "pf-2025" 7 "direito-penal"
    placeOf one `shouldBe` "PF 2025, item 7"
    map (shownLetter one) [0, 1] `shouldBe` ["C", "E"]
    (last (cardOf one)).text `shouldBe` "Gabarito oficial do Cebraspe: Errado"

  it "groups every topic that has questions" $
    filter (`notElem` concatMap (.slugs) groups) (map (.slug) civilService)
      `shouldBe` ["redacao-concursos"]
