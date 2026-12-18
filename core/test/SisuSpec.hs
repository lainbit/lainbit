module SisuSpec (spec) where

import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Time.Calendar (Day, addDays, fromGregorian)
import Lainbit.Exam (Board (..))
import Lainbit.Mock
import Lainbit.Paper (Area (..))
import Lainbit.Sisu
import Test.Hspec

today :: Day
today = fromGregorian 2026 3 2

offer :: Text -> Double -> Offer
offer course cutoff =
  Offer
    { college = 0
    , campus = ""
    , city = "São Paulo"
    , course
    , degree = "Bacharelado"
    , shift = "Noturno"
    , seats = 20
    , weights = [1, 2.5, 1, 1.5, 2]
    , minimums = [0, 0, 0, 400, 500, 0]
    , cutoff
    }

table :: Table
table =
  Table
    { edition = "2026"
    , source = ""
    , cutoffKind = "official"
    , colleges =
        [ College {short = "UFSP", name = "Universidade Federal de São Paulo", state = "SP"}
        , College {short = "UFPA", name = "Universidade Federal do Pará", state = "PA"}
        ]
    , offers =
        [ offer "Química" 600
        , offer "Física Médica" 700
        , (offer "Medicina" 800) {college = 1, city = "Belém/Icoaraci"}
        , (offer "Medicina" 750) {college = 1}
        ]
    }

scored :: Int -> Day -> Map.Map Area Int -> Maybe Int -> Mock
scored number day scores essay =
  Mock {number, day, board = Inep, name = "", parts = [], essay, scores, taken = Nothing}

spec :: Spec
spec = describe "Sisu" $ do
  it "weighs the scores as each course does" $ do
    weighted [1, 1, 1, 1, 1] [500, 600, 700, 800, 900] `shouldBe` 700
    weighted [1, 2.5, 1, 1.5, 2] [600, 600, 600, 600, 600] `shouldBe` 600
    weighted [0, 0, 0, 0, 0] [600, 600, 600, 600, 600] `shouldBe` 0

  it "says how far the cutoff is" $ do
    verdictOf [600, 600, 600, 600, 600] (offer "Química" 600) `shouldBe` Above 0
    verdictOf [600, 600, 600, 600, 600] (offer "Química" 650) `shouldBe` Below 50
    verdictOf [900, 900, 900, 399, 900] (offer "Química" 600) `shouldBe` BelowMinimum [3]
    isWithin [900, 900, 900, 399, 900] (offer "Química" 600) `shouldBe` False
    isWithin [900, 900, 900, 400, 900] (offer "Química" 600) `shouldBe` True

  it "finds the start of every word in any order, the hardest first" $ do
    let found query = map (.offer.course) (matching query (catalogued table))
    found "" `shouldBe` []
    found "fis SAO" `shouldBe` ["Física Médica"]
    found "ísica" `shouldBe` []
    found "icoaraci" `shouldBe` ["Medicina"]
    found "noturno quimica ufsp" `shouldBe` ["Química"]
    found "direito" `shouldBe` []

  it "reads a state code as a whole word" $
    map (.offer.cutoff) (matching "pa" (catalogued table)) `shouldBe` [800, 750]

  it "offers popular courses with their range" $
    [idea.cutoffs | idea <- (catalogued table).ideas, idea.course `elem` ["Medicina", "Direito"]]
      `shouldBe` [Just (750, 800), Nothing]

  it "takes the newest score of each area" $
    latestScores
      [ scored 1 today (Map.fromList [(Nature, 610)]) Nothing
      , scored 2 (addDays (-9) today) (Map.fromList [(Nature, 500), (Letters, 520)]) (Just 840)
      ]
      []
      `shouldBe` [520, 0, 610, 0, 840]

  it "writes numbers with a comma" $
    map (decimal 2) [719.86, 600, 0.005, 1.005] `shouldBe` ["719,86", "600,00", "0,01", "1,00"]
