module MockSpec (spec) where

import Data.Aeson qualified as Aeson
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Time.Calendar (Day, fromGregorian)
import Lainbit.Exam (Board (..), Plan (..), blank, weakAll)
import Lainbit.Mock
import Lainbit.Paper
import Lainbit.Questions (Question (..), Shelf (..))
import Lainbit.Roadmap (Track (..))
import Lainbit.Scale
import Lainbit.Sitting
import Test.Hspec

today :: Day
today = fromGregorian 2026 3 2

shelf :: Board -> Int -> Area -> Int -> Shelf
shelf exam year area count =
  Shelf {exam, year, edition = Nothing, area, file = "", count, topics = Map.empty}

shelves :: [Shelf]
shelves =
  [shelf Inep 2024 area 45 | area <- [Humanities, Letters, Nature]]
    <> [special]
    <> [shelf Fuvest 2023 Letters 20, shelf Fuvest 2023 Nature 31]

special :: Shelf
special =
  Shelf
    { exam = Inep
    , year = 2025
    , edition = Just "ppl"
    , area = Numeracy
    , file = ""
    , count = 45
    , topics = Map.empty
    }

question :: Text -> Int -> Area -> Maybe Language -> Question
question code number area language =
  Question
    { code
    , exam = Inep
    , edition = Nothing
    , year = 2024
    , booklet = "azul"
    , number
    , origin = Nothing
    , area = Just area
    , topics = []
    , language
    , support = []
    , statement = ""
    , below = []
    , options = []
    , answer = 1
    , source = Nothing
    }

questions :: [Question]
questions =
  [ question "h" 46 Humanities Nothing
  , question "l" 6 Letters Nothing
  , question "en" 1 Letters (Just English)
  , question "es" 1 Letters (Just Spanish)
  , question "m" 136 Numeracy Nothing
  ]

sitting :: Sitting
sitting = begun Inep 2024 Spanish firstDay

firstDay :: Offer
firstDay =
  Offer {label = "1º dia", hint = Nothing, areas = [Letters, Humanities], minutes = 330, count = 90}

scored :: [Int] -> Mock
scored hits =
  noted today Inep "" [Part (Just area) right 45 | (area, right) <- zip [minBound ..] hits] []

items :: Maybe Items
items =
  Aeson.decode
    "{\"scale\":{\"languages\":{\"slope\":100,\"shift\":500}},\"areas\":{\"languages\":{\"bank\":{\"l\":[1,0,0.2],\"es\":[1,0,0.2]},\"others\":[]}}}"

spec :: Spec
spec = describe "Mocks" $ do
  it "offers the days, or the whole paper, and then each area" $ do
    map (.label) (offersOf Inep 2024 shelves) `shouldBe` ["1º dia", "Linguagens", "Humanas", "Natureza"]
    map (\one -> (one.label, one.count, one.minutes)) (offersOf Fuvest 2023 shelves)
      `shouldBe` [("Prova inteira", 51, 300), ("Linguagens", 20, 70), ("Natureza", 31, 105)]

  it "leaves other editions out of the years" $
    yearsOf Inep shelves `shouldBe` [2024]

  it "orders the paper by area and number, with one language" $
    map (.code) (ordered sitting.paper questions) `shouldBe` ["es", "l", "h"]

  it "takes an answer back when it is picked again" $ do
    let picked = picking "l" 1 sitting
    picked.paper.chosen `shouldBe` Map.fromList [("l", 1)]
    (picking "l" 1 picked).paper.chosen `shouldBe` Map.empty
    (picking "l" 2 picked).paper.chosen `shouldBe` Map.fromList [("l", 2)]

  it "flags and unflags a question" $ do
    (flagging "l" sitting).flagged `shouldBe` Set.fromList ["l"]
    (flagging "l" (flagging "l" sitting)).flagged `shouldBe` Set.empty

  it "grades what was handed in" $ do
    let handed = picking "h" 0 (picking "l" 1 sitting)
        mock = graded today handed (ordered sitting.paper questions) items [scored [1]]
    mock.number `shouldBe` 2
    mock.name `shouldBe` "Enem 2024, 1º dia"
    mock.parts `shouldBe` [Part (Just Letters) 1 2, Part (Just Humanities) 0 1]
    Map.keys mock.scores `shouldBe` [Letters]

  it "scores higher for more right answers" $ do
    let score right = items >>= \known -> estimate known Letters [Response "l" right, Response "es" right]
        fromHits right = items >>= \known -> fromCount known Letters right 45
    score True `shouldSatisfy` (> score False)
    (items >>= \known -> estimate known Nature [Response "l" True]) `shouldBe` Nothing
    fromHits 45 `shouldBe` fmap (`highest` Letters) items
    fromHits 30 `shouldSatisfy` (> fromHits 20)

  it "counts only parts that make sense" $ do
    isCountable (blankParts Inep []) `shouldBe` False
    isCountable [Part Nothing 10 90] `shouldBe` True
    isCountable [Part Nothing 91 90] `shouldBe` False
    isCountable [Part Nothing 1 0] `shouldBe` False

  it "averages only a full exam" $ do
    let full = (scored [30, 30, 30, 30]) {scores = Map.fromList (zip [minBound ..] [600, 610, 620, 630])}
    averageOf full `shouldBe` Just 615
    averageOf full {essay = Just 900} `shouldBe` Just 672
    averageOf (scored [30, 30, 30, 30]) `shouldBe` Nothing

  it "pulls the plan towards the area that lagged" $ do
    weakArea [scored [30, 28, 12, 25]] `shouldBe` Just Nature
    weakArea [scored [30, 30, 29, 30]] `shouldBe` Nothing
    weakAll blank {mocks = [scored [30, 28, 25, 12]]} `shouldBe` [SchoolMath]
