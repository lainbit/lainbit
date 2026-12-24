module Lainbit.Anatomy.Regions (Region, groups, regions, region, mainRegions, mainMuscles, mainBones) where

import Prelude

import Data.Array as Array
import Data.Maybe (Maybe)

type Region =
  { id :: String
  , group :: String
  , name :: String
  , where_ :: String
  , back :: Boolean
  , muscles :: Array String
  , bones :: Array String
  }

mainRegions :: Array String
mainRegions = [ "face", "neck_front", "chest", "abdomen", "upper_back", "lower_back", "glutes", "shoulder", "arm_front", "arm_back", "forearm_front", "hand", "thigh_front", "thigh_back", "knee_front", "shin", "calf", "foot" ]

mainMuscles :: Array String
mainMuscles = [ "Esternocleidomastóideo", "Trapézio", "Deltoide", "Peitoral maior", "Grande dorsal", "Reto abdominal", "Oblíquo externo do abdome", "Bíceps braquial", "Tríceps braquial", "Glúteo máximo", "Reto femoral", "Vasto lateral", "Vasto medial", "Sartório", "Bíceps femoral", "Semitendíneo", "Semimembranáceo", "Gastrocnêmio", "Sóleo", "Tibial anterior" ]

mainBones :: Array String
mainBones = [ "Osso frontal", "Osso parietal", "Osso occipital", "Osso temporal", "Mandíbula", "Maxila", "Clavícula", "Escápula", "Corpo do esterno", "Úmero", "Rádio", "Ulna", "Osso do quadril", "Sacro", "Fêmur", "Patela", "Tíbia", "Fíbula", "Calcâneo" ]

groups :: Array String
groups = [ "Cabeça e pescoço", "Tronco", "Braço", "Perna" ]

region :: String -> Maybe Region
region id = Array.find (\found -> found.id == id) regions

head :: String
head = "Cabeça e pescoço"

trunk :: String
trunk = "Tronco"

arm :: String
arm = "Braço"

leg :: String
leg = "Perna"

regions :: Array Region
regions =
  [ { id: "face", group: head, name: "Face", where_: "A frente da cabeça, da testa ao queixo.", back: false, muscles: [], bones: [ "Osso frontal", "Mandíbula", "Maxila", "Osso zigomático", "Osso nasal" ] }
  , { id: "head_back", group: head, name: "Cabeça posterior", where_: "A parte de trás do crânio.", back: true, muscles: [], bones: [ "Osso occipital", "Osso parietal" ] }
  , { id: "neck_front", group: head, name: "Pescoço anterior", where_: "A frente do pescoço, entre o queixo e as clavículas.", back: false, muscles: [ "Esternocleidomastóideo", "Platisma", "Esterno-hióideo", "Omo-hióideo" ], bones: [ "Osso hioide" ] }
  , { id: "nape", group: head, name: "Nuca", where_: "A parte de trás do pescoço.", back: true, muscles: [ "Trapézio, parte descendente", "Esplênio da cabeça", "Semiespinal da cabeça" ], bones: [ "Atlas", "Áxis" ] }
  , { id: "chest", group: trunk, name: "Tórax (peito)", where_: "A frente do tronco, das clavículas até o fim das costelas.", back: false, muscles: [ "Peitoral maior, parte clavicular", "Peitoral maior, parte esternocostal", "Peitoral maior, parte abdominal", "Peitoral menor", "Serrátil anterior" ], bones: [ "Corpo do esterno", "Manúbrio do esterno", "Clavícula" ] }
  , { id: "abdomen", group: trunk, name: "Abdome", where_: "A barriga, abaixo das costelas e acima da pelve.", back: false, muscles: [ "Reto abdominal", "Oblíquo externo do abdome" ], bones: [] }
  , { id: "pelvis", group: trunk, name: "Região púbica e virilha", where_: "A parte mais baixa da frente do tronco.", back: false, muscles: [ "Ilíaco", "Psoas maior", "Pectíneo" ], bones: [ "Osso do quadril" ] }
  , { id: "upper_back", group: trunk, name: "Dorso (costas)", where_: "A parte de cima das costas, onde ficam as escápulas.", back: true, muscles: [ "Trapézio, parte transversa", "Trapézio, parte ascendente", "Romboide maior", "Romboide menor", "Infraespinal", "Redondo maior" ], bones: [ "Escápula" ] }
  , { id: "lower_back", group: trunk, name: "Lombar", where_: "A parte de baixo das costas, acima do quadril.", back: true, muscles: [ "Grande dorsal", "Iliocostal do lombo", "Longuíssimo do tórax" ], bones: [ "Primeira vértebra lombar", "Segunda vértebra lombar", "Terceira vértebra lombar", "Quarta vértebra lombar", "Quinta vértebra lombar" ] }
  , { id: "glutes", group: trunk, name: "Glúteos", where_: "As nádegas.", back: true, muscles: [ "Glúteo máximo", "Glúteo médio", "Glúteo mínimo", "Piriforme" ], bones: [ "Osso do quadril", "Sacro" ] }
  , { id: "shoulder", group: arm, name: "Ombro", where_: "Onde o braço se liga ao tronco.", back: false, muscles: [ "Deltoide, parte clavicular", "Deltoide, parte acromial", "Deltoide, parte espinal", "Supraespinal" ], bones: [ "Clavícula", "Escápula" ] }
  , { id: "arm_front", group: arm, name: "Braço anterior", where_: "A frente do braço, do ombro ao cotovelo. É onde fica o bíceps.", back: false, muscles: [ "Bíceps braquial, cabeça longa", "Bíceps braquial, cabeça curta", "Braquial", "Coracobraquial" ], bones: [ "Úmero" ] }
  , { id: "arm_back", group: arm, name: "Braço posterior", where_: "A parte de trás do braço. É onde fica o tríceps.", back: true, muscles: [ "Tríceps braquial, cabeça longa", "Tríceps braquial, cabeça lateral", "Tríceps braquial, cabeça medial" ], bones: [ "Úmero" ] }
  , { id: "elbow", group: arm, name: "Cotovelo", where_: "A articulação entre o braço e o antebraço.", back: true, muscles: [ "Ancôneo" ], bones: [ "Úmero", "Rádio", "Ulna" ] }
  , { id: "forearm_front", group: arm, name: "Antebraço anterior", where_: "O lado da palma, do cotovelo ao punho. Dobra o punho e os dedos.", back: false, muscles: [ "Flexor radial do carpo", "Palmar longo", "Flexor ulnar do carpo, cabeça umeral", "Flexor superficial dos dedos", "Braquiorradial" ], bones: [ "Rádio", "Ulna" ] }
  , { id: "forearm_back", group: arm, name: "Antebraço posterior", where_: "O lado do dorso da mão. Estende o punho e os dedos.", back: true, muscles: [ "Extensor dos dedos", "Extensor radial longo do carpo", "Extensor radial curto do carpo", "Extensor ulnar do carpo" ], bones: [ "Rádio", "Ulna" ] }
  , { id: "hand", group: arm, name: "Mão", where_: "Do punho às pontas dos dedos.", back: false, muscles: [ "Abdutor curto do polegar", "Oponente do polegar", "Abdutor do dedo mínimo da mão" ], bones: [ "Escafoide", "Semilunar", "Capitato", "Hamato", "Piramidal", "Pisiforme", "Trapézio", "Trapezoide" ] }
  , { id: "thigh_front", group: leg, name: "Coxa anterior", where_: "A frente da coxa. É o quadríceps, que estica o joelho.", back: false, muscles: [ "Reto femoral", "Vasto lateral", "Vasto medial", "Vasto intermédio", "Sartório", "Adutor longo" ], bones: [ "Fêmur" ] }
  , { id: "thigh_back", group: leg, name: "Coxa posterior", where_: "A parte de trás da coxa, entre o glúteo e o joelho. São os isquiotibiais, que dobram o joelho.", back: true, muscles: [ "Bíceps femoral, cabeça longa", "Bíceps femoral, cabeça curta", "Semitendíneo", "Semimembranáceo" ], bones: [ "Fêmur" ] }
  , { id: "knee_front", group: leg, name: "Joelho", where_: "A articulação entre a coxa e a perna, vista de frente.", back: false, muscles: [], bones: [ "Patela", "Fêmur", "Tíbia" ] }
  , { id: "knee_back", group: leg, name: "Fossa poplítea", where_: "A parte de trás do joelho.", back: true, muscles: [ "Poplíteo", "Plantar" ], bones: [ "Fêmur", "Tíbia" ] }
  , { id: "shin", group: leg, name: "Perna anterior (canela)", where_: "A frente da perna, do joelho ao tornozelo.", back: false, muscles: [ "Tibial anterior", "Extensor longo dos dedos do pé", "Fibular longo" ], bones: [ "Tíbia", "Fíbula" ] }
  , { id: "calf", group: leg, name: "Panturrilha", where_: "A parte de trás da perna. Estica o tornozelo.", back: true, muscles: [ "Gastrocnêmio, cabeça lateral", "Gastrocnêmio, cabeça medial", "Sóleo", "Tibial posterior" ], bones: [ "Tíbia", "Fíbula" ] }
  , { id: "foot", group: leg, name: "Pé", where_: "Do tornozelo às pontas dos dedos.", back: false, muscles: [ "Abdutor do hálux", "Flexor curto dos dedos do pé" ], bones: [ "Calcâneo", "Tálus", "Navicular", "Cuboide" ] }
  ]
