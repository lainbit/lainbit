module Lainbit.Body
  ( Region (..)
  , Group (..)
  , Side (..)
  , Figure (..)
  , Shapes (..)
  , regions
  , regionNamed
  , offered
  , musclesOf
  , bonesOf
  , matching
  , brief
  , isEssential
  , isMainBone
  , regionWith
  , Place (..)
  , placeAt
  ) where

import Data.Aeson (FromJSON)
import Data.List (find, nub)
import Data.Maybe (listToMaybe)
import Data.Text (Text)
import Data.Text qualified as T
import GHC.Generics (Generic)
import Lainbit.Search (finds)

data Group = Head | Trunk | Arm | Leg
  deriving stock (Show, Eq, Enum, Bounded)

data Region = Region
  { key :: Text
  , group :: Group
  , name :: Text
  , place :: Text
  , isBehind :: Bool
  , muscles :: [Text]
  , bones :: [Text]
  }
  deriving stock (Show, Eq)

data Side = Front | Back
  deriving stock (Show, Eq, Enum, Bounded)

data Figure = Figure
  { areas :: [(Text, [Double])]
  , muscles :: [(Text, [Double])]
  }
  deriving stock (Show, Eq, Generic)
  deriving anyclass (FromJSON)

data Shapes = Shapes
  { front :: Figure
  , back :: Figure
  }
  deriving stock (Show, Eq, Generic)
  deriving anyclass (FromJSON)

data Place = OnRegion Text | OnMuscle Text
  deriving stock (Show, Eq)

placeAt :: Bool -> Bool -> Figure -> (Double, Double) -> Maybe Place
placeAt withMuscles onlyEssential figure at
  | withMuscles, Just muscle <- topmost (filter (kept . fst) figure.muscles) = Just (OnMuscle muscle)
  | otherwise = OnRegion <$> topmost figure.areas
  where
    kept muscle = not onlyEssential || isEssential muscle
    topmost shapes = listToMaybe [name | (name, outline) <- reverse shapes, outline `surrounds` at]

surrounds :: [Double] -> (Double, Double) -> Bool
surrounds outline (x, y) = odd (length (filter crossed (zip corners (drop 1 corners <> take 1 corners))))
  where
    corners = paired outline
    paired = \case
      a : b : rest -> (a, b) : paired rest
      _ -> []
    crossed ((ax, ay), (bx, by)) = (ay > y) /= (by > y) && x < (bx - ax) * (y - ay) / (by - ay) + ax

brief :: Text -> Text
brief = T.takeWhile (/= ',')

isEssential :: Text -> Bool
isEssential = (`elem` mainMuscles) . brief

isMainBone :: Text -> Bool
isMainBone = (`elem` mainBones)

regionNamed :: Text -> Maybe Region
regionNamed wanted = find ((== wanted) . (.key)) regions

regionWith :: Text -> Maybe Region
regionWith muscle = find (elem (brief muscle) . map brief . (.muscles)) regions

offered :: Bool -> [Region]
offered onlyEssential = [region | region <- regions, not onlyEssential || region.key `elem` mainRegions]

musclesOf, bonesOf :: Bool -> Region -> [Text]
musclesOf onlyEssential region
  | onlyEssential = nub (filter isEssential (map brief region.muscles))
  | otherwise = region.muscles
bonesOf onlyEssential region = [bone | bone <- region.bones, not onlyEssential || isMainBone bone]

matching :: Text -> Region -> Bool
matching query region = any (finds query) (region.name : region.muscles)

mainRegions, mainMuscles, mainBones :: [Text]
mainRegions =
  [ "face"
  , "neck_front"
  , "chest"
  , "abdomen"
  , "upper_back"
  , "lower_back"
  , "glutes"
  , "shoulder"
  , "arm_front"
  , "arm_back"
  , "forearm_front"
  , "hand"
  , "thigh_front"
  , "thigh_back"
  , "knee_front"
  , "shin"
  , "calf"
  , "foot"
  ]
mainMuscles =
  [ "Esternocleidomastóideo"
  , "Trapézio"
  , "Deltoide"
  , "Peitoral maior"
  , "Grande dorsal"
  , "Reto abdominal"
  , "Oblíquo externo do abdome"
  , "Bíceps braquial"
  , "Tríceps braquial"
  , "Glúteo máximo"
  , "Reto femoral"
  , "Vasto lateral"
  , "Vasto medial"
  , "Sartório"
  , "Bíceps femoral"
  , "Semitendíneo"
  , "Semimembranáceo"
  , "Gastrocnêmio"
  , "Sóleo"
  , "Tibial anterior"
  ]
mainBones =
  [ "Osso frontal"
  , "Osso parietal"
  , "Osso occipital"
  , "Osso temporal"
  , "Mandíbula"
  , "Maxila"
  , "Clavícula"
  , "Escápula"
  , "Corpo do esterno"
  , "Úmero"
  , "Rádio"
  , "Ulna"
  , "Osso do quadril"
  , "Sacro"
  , "Fêmur"
  , "Patela"
  , "Tíbia"
  , "Fíbula"
  , "Calcâneo"
  ]

regions :: [Region]
regions =
  [ Region
      "face"
      Head
      "Face"
      "A frente da cabeça, da testa ao queixo."
      False
      []
      ["Osso frontal", "Mandíbula", "Maxila", "Osso zigomático", "Osso nasal"]
  , Region
      "head_back"
      Head
      "Cabeça posterior"
      "A parte de trás do crânio."
      True
      []
      ["Osso occipital", "Osso parietal"]
  , Region
      "neck_front"
      Head
      "Pescoço anterior"
      "A frente do pescoço, entre o queixo e as clavículas."
      False
      ["Esternocleidomastóideo", "Platisma", "Esterno-hióideo", "Omo-hióideo"]
      ["Osso hioide"]
  , Region
      "nape"
      Head
      "Nuca"
      "A parte de trás do pescoço."
      True
      ["Trapézio, parte descendente", "Esplênio da cabeça", "Semiespinal da cabeça"]
      ["Atlas", "Áxis"]
  , Region
      "chest"
      Trunk
      "Tórax (peito)"
      "A frente do tronco, das clavículas até o fim das costelas."
      False
      [ "Peitoral maior, parte clavicular"
      , "Peitoral maior, parte esternocostal"
      , "Peitoral maior, parte abdominal"
      , "Peitoral menor"
      , "Serrátil anterior"
      ]
      ["Corpo do esterno", "Manúbrio do esterno", "Clavícula"]
  , Region
      "abdomen"
      Trunk
      "Abdome"
      "A barriga, abaixo das costelas e acima da pelve."
      False
      ["Reto abdominal", "Oblíquo externo do abdome"]
      []
  , Region
      "pelvis"
      Trunk
      "Região púbica e virilha"
      "A parte mais baixa da frente do tronco."
      False
      ["Ilíaco", "Psoas maior", "Pectíneo"]
      ["Osso do quadril"]
  , Region
      "upper_back"
      Trunk
      "Dorso (costas)"
      "A parte de cima das costas, onde ficam as escápulas."
      True
      [ "Trapézio, parte transversa"
      , "Trapézio, parte ascendente"
      , "Romboide maior"
      , "Romboide menor"
      , "Infraespinal"
      , "Redondo maior"
      ]
      ["Escápula"]
  , Region
      "lower_back"
      Trunk
      "Lombar"
      "A parte de baixo das costas, acima do quadril."
      True
      ["Grande dorsal", "Iliocostal do lombo", "Longuíssimo do tórax"]
      [ "Primeira vértebra lombar"
      , "Segunda vértebra lombar"
      , "Terceira vértebra lombar"
      , "Quarta vértebra lombar"
      , "Quinta vértebra lombar"
      ]
  , Region
      "glutes"
      Trunk
      "Glúteos"
      "As nádegas."
      True
      ["Glúteo máximo", "Glúteo médio", "Glúteo mínimo", "Piriforme"]
      ["Osso do quadril", "Sacro"]
  , Region
      "shoulder"
      Arm
      "Ombro"
      "Onde o braço se liga ao tronco."
      False
      [ "Deltoide, parte clavicular"
      , "Deltoide, parte acromial"
      , "Deltoide, parte espinal"
      , "Supraespinal"
      ]
      ["Clavícula", "Escápula"]
  , Region
      "arm_front"
      Arm
      "Braço anterior"
      "A frente do braço, do ombro ao cotovelo. É onde fica o bíceps."
      False
      ["Bíceps braquial, cabeça longa", "Bíceps braquial, cabeça curta", "Braquial", "Coracobraquial"]
      ["Úmero"]
  , Region
      "arm_back"
      Arm
      "Braço posterior"
      "A parte de trás do braço. É onde fica o tríceps."
      True
      [ "Tríceps braquial, cabeça longa"
      , "Tríceps braquial, cabeça lateral"
      , "Tríceps braquial, cabeça medial"
      ]
      ["Úmero"]
  , Region
      "elbow"
      Arm
      "Cotovelo"
      "A articulação entre o braço e o antebraço."
      True
      ["Ancôneo"]
      ["Úmero", "Rádio", "Ulna"]
  , Region
      "forearm_front"
      Arm
      "Antebraço anterior"
      "O lado da palma, do cotovelo ao punho. Dobra o punho e os dedos."
      False
      [ "Flexor radial do carpo"
      , "Palmar longo"
      , "Flexor ulnar do carpo, cabeça umeral"
      , "Flexor superficial dos dedos"
      , "Braquiorradial"
      ]
      ["Rádio", "Ulna"]
  , Region
      "forearm_back"
      Arm
      "Antebraço posterior"
      "O lado do dorso da mão. Estende o punho e os dedos."
      True
      [ "Extensor dos dedos"
      , "Extensor radial longo do carpo"
      , "Extensor radial curto do carpo"
      , "Extensor ulnar do carpo"
      ]
      ["Rádio", "Ulna"]
  , Region
      "hand"
      Arm
      "Mão"
      "Do punho às pontas dos dedos."
      False
      ["Abdutor curto do polegar", "Oponente do polegar", "Abdutor do dedo mínimo da mão"]
      ["Escafoide", "Semilunar", "Capitato", "Hamato", "Piramidal", "Pisiforme", "Trapézio", "Trapezoide"]
  , Region
      "thigh_front"
      Leg
      "Coxa anterior"
      "A frente da coxa. É o quadríceps, que estica o joelho."
      False
      ["Reto femoral", "Vasto lateral", "Vasto medial", "Vasto intermédio", "Sartório", "Adutor longo"]
      ["Fêmur"]
  , Region
      "thigh_back"
      Leg
      "Coxa posterior"
      "A parte de trás da coxa, entre o glúteo e o joelho. São os isquiotibiais, que dobram o joelho."
      True
      ["Bíceps femoral, cabeça longa", "Bíceps femoral, cabeça curta", "Semitendíneo", "Semimembranáceo"]
      ["Fêmur"]
  , Region
      "knee_front"
      Leg
      "Joelho"
      "A articulação entre a coxa e a perna, vista de frente."
      False
      []
      ["Patela", "Fêmur", "Tíbia"]
  , Region
      "knee_back"
      Leg
      "Fossa poplítea"
      "A parte de trás do joelho."
      True
      ["Poplíteo", "Plantar"]
      ["Fêmur", "Tíbia"]
  , Region
      "shin"
      Leg
      "Perna anterior (canela)"
      "A frente da perna, do joelho ao tornozelo."
      False
      ["Tibial anterior", "Extensor longo dos dedos do pé", "Fibular longo"]
      ["Tíbia", "Fíbula"]
  , Region
      "calf"
      Leg
      "Panturrilha"
      "A parte de trás da perna. Estica o tornozelo."
      True
      ["Gastrocnêmio, cabeça lateral", "Gastrocnêmio, cabeça medial", "Sóleo", "Tibial posterior"]
      ["Tíbia", "Fíbula"]
  , Region
      "foot"
      Leg
      "Pé"
      "Do tornozelo às pontas dos dedos."
      False
      ["Abdutor do hálux", "Flexor curto dos dedos do pé"]
      ["Calcâneo", "Tálus", "Navicular", "Cuboide"]
  ]
