module Lainbit.Organs
  ( Part (..)
  , Manifest
  , Organ (..)
  , Layer (..)
  , Stop (..)
  , Spot (..)
  , layers
  , journey
  , organOf
  , bare
  , partKey
  , matters
  , spotOf
  ) where

import Data.Aeson (FromJSON)
import Data.List (find)
import Data.Map.Strict (Map)
import Data.Maybe (fromMaybe, listToMaybe, mapMaybe)
import Data.Text (Text)
import Data.Text qualified as T
import GHC.Generics (Generic)
import Lainbit.Body

data Part = Part
  { id :: Text
  , kind :: Text
  , name :: Text
  , quiz :: Bool
  , low :: (Double, Double, Double)
  , step :: (Double, Double, Double)
  , positions :: Int
  , vertices :: Int
  , indices :: Int
  , triangles :: Int
  }
  deriving stock (Show, Eq, Generic)
  deriving anyclass (FromJSON)

type Manifest = Map Text [Part]

data Organ = Organ
  { kind :: Text
  , name :: Text
  , does :: Text
  , fails :: Text
  }
  deriving stock (Show, Eq)

data Layer = Layer
  { system :: Text
  , name :: Text
  }
  deriving stock (Show, Eq)

data Stop = Stop
  { organ :: Text
  , title :: Text
  , told :: Text
  }
  deriving stock (Show, Eq)

data Spot = Spot
  { key :: Text
  , name :: Text
  , question :: Text
  , nudge :: Maybe Text
  , told :: Text
  }
  deriving stock (Show, Eq)

organOf :: Text -> Maybe Organ
organOf wanted = find ((== wanted) . (.kind)) organs

bare :: Text -> Text
bare name =
  fromMaybe name . listToMaybe $
    mapMaybe (`T.stripSuffix` name) [" direito", " direita", " esquerdo", " esquerda"]

partKey :: Part -> Text
partKey part = "part:" <> part.kind <> ":" <> bare part.name

matters :: Bool -> Text -> Part -> Bool
matters onlyEssential system part
  | not onlyEssential = True
  | system == "muscular" = isEssential (bare part.name)
  | system == "skeletal" = isMainBone (bare part.name)
  | otherwise = True

spotOf :: Text -> Maybe Spot
spotOf key = case T.splitOn ":" key of
  "part" : kind : rest ->
    let name = T.intercalate ":" rest
     in Just
          Spot
            { key
            , name
            , question = "Onde fica e para que serve: " <> name <> "?"
            , nudge = Nothing
            , told = maybe "Confira a posição no Corpo humano." (.does) (organOf kind)
            }
  _ -> do
    region <- regionNamed key
    pure
      Spot
        { key
        , name = region.name
        , question = "Onde fica: " <> region.name <> "?"
        , nudge = Just "Aponte no seu próprio corpo."
        , told = region.place
        }

layers :: [Layer]
layers =
  [ Layer "body" "Pele"
  , Layer "skeletal" "Esqueleto"
  , Layer "muscular" "Músculos"
  , Layer "digestive" "Digestório"
  , Layer "respiratory" "Respiratório"
  , Layer "circulatory" "Circulatório"
  , Layer "urinary" "Urinário"
  , Layer "nervous" "Nervoso"
  , Layer "endocrine" "Endócrino"
  , Layer "reproductive" "Reprodutor masculino"
  ]

journey :: [Stop]
journey =
  [ Stop
      "mouth"
      "Na boca"
      "Mastigação (digestão mecânica) e amilase salivar (digestão química do amido), em pH próximo do neutro."
  , Stop
      "esophagus"
      "Descendo o esôfago"
      "O peristaltismo empurra o bolo alimentar. Funciona até de cabeça para baixo, porque não depende da gravidade."
  , Stop
      "stomach"
      "No estômago"
      "Em pH por volta de 2, a pepsina quebra proteínas. A amilase da saliva para de agir. O bolo vira quimo."
  , Stop
      "small_intestine"
      "No intestino delgado"
      "Chegam a bile, que emulsiona gorduras, e o suco pancreático, cujo bicarbonato neutraliza o ácido. Aqui ocorre a maior parte da absorção."
  , Stop
      "large_intestine"
      "No intestino grosso"
      "Água e sais são absorvidos, bactérias fermentam restos e produzem vitamina K, e o que sobra vira fezes."
  ]

organs :: [Organ]
organs =
  [ Organ
      "mouth"
      "Boca e língua"
      "Os dentes trituram o alimento e a saliva, com a amilase, começa a digerir o amido. A língua mistura tudo em um bolo alimentar."
      "Sem mastigar bem, as enzimas alcançam menos superfície do alimento e o resto da digestão fica mais lento."
  , Organ
      "esophagus"
      "Esôfago"
      "Leva o bolo alimentar até o estômago com contrações em onda, o peristaltismo. Ele não digere nada."
      "Se a válvula na entrada do estômago não fecha direito, o ácido volta e causa azia, o refluxo."
  , Organ
      "stomach"
      "Estômago"
      "Mistura o alimento com o suco gástrico. O ácido clorídrico ativa a pepsina, que começa a digerir as proteínas."
      "Quando o muco protetor é vencido, o ácido agride a parede e surge a gastrite ou a úlcera, muitas vezes ligada à bactéria H. pylori."
  , Organ
      "liver"
      "Fígado"
      "Produz a bile, guarda glicose como glicogênio, transforma substâncias tóxicas e converte amônia em ureia."
      "A bilirrubina se acumula e a pele amarela (icterícia). Hepatites e cirrose comprometem essas funções."
  , Organ
      "gallbladder"
      "Vesícula biliar"
      "Armazena e concentra a bile, liberada no duodeno para emulsionar gorduras. A bile não tem enzimas."
      "Cálculos podem obstruir a saída da bile, causando dor e dificultando a digestão de gorduras."
  , Organ
      "pancreas"
      "Pâncreas"
      "Lança enzimas e bicarbonato no duodeno e produz os hormônios insulina e glucagon, que controlam a glicemia."
      "Sem insulina, ou quando as células não respondem a ela, a glicose sobra no sangue. É o diabetes."
  , Organ
      "small_intestine"
      "Intestino delgado"
      "Termina a digestão e absorve a maior parte dos nutrientes, ajudado pelas vilosidades e microvilosidades."
      "Na doença celíaca, o glúten provoca uma reação que achata as vilosidades e reduz a absorção."
  , Organ
      "large_intestine"
      "Intestino grosso"
      "Absorve água e sais minerais, abriga a microbiota e forma as fezes."
      "Se a água é mal absorvida, vem a diarreia. Se é absorvida demais, a prisão de ventre."
  , Organ
      "heart"
      "Coração"
      "Bombeia o sangue em dois circuitos. O lado direito manda para os pulmões e o esquerdo para o resto do corpo."
      "Quando uma artéria coronária entope, parte do músculo fica sem oxigênio. É o infarto."
  , Organ
      "arteries"
      "Artérias"
      "Levam o sangue que sai do coração, sob alta pressão, com paredes espessas e elásticas."
      "Placas de gordura estreitam o vaso (aterosclerose) e aumentam o risco de infarto e AVC."
  , Organ
      "veins"
      "Veias"
      "Trazem o sangue de volta ao coração, sob baixa pressão, com válvulas que impedem o refluxo."
      "Válvulas fracas deixam o sangue se acumular nas pernas, formando varizes."
  , Organ
      "airways"
      "Traqueia e brônquios"
      "Conduzem o ar até os pulmões. Cílios e muco retêm partículas e microrganismos."
      "Na asma, os brônquios inflamam e se contraem, dificultando a passagem do ar."
  , Organ
      "right_lung"
      "Pulmão direito"
      "Tem três lobos. Nos alvéolos, o oxigênio passa para o sangue e o gás carbônico sai, por difusão."
      "O enfisema, comum em fumantes, destrói alvéolos e reduz a área de troca de gases."
  , Organ
      "left_lung"
      "Pulmão esquerdo"
      "Tem dois lobos e deixa espaço para o coração. A troca de gases acontece nos alvéolos."
      "Na pneumonia, os alvéolos se enchem de líquido e a troca de gases cai."
  , Organ
      "diaphragm"
      "Diafragma"
      "Contrai e desce para o ar entrar, relaxa e sobe para o ar sair."
      "Se ele é paralisado, por lesão no nervo frênico, a ventilação fica muito prejudicada."
  , Organ
      "bone"
      "Esqueleto"
      "Sustenta, protege órgãos, permite o movimento, guarda cálcio e, na medula óssea vermelha, produz células do sangue."
      "Na osteoporose, o osso perde massa e quebra com facilidade."
  , Organ
      "frontal_lobe"
      "Lobo frontal"
      "Planejamento, decisão, controle de impulsos e, em geral no lado esquerdo, a produção da fala."
      "Lesões mudam o comportamento e podem dificultar falar."
  , Organ
      "motor_cortex"
      "Área motora"
      "Comanda os movimentos voluntários. Cada lado do cérebro move o lado oposto do corpo."
      "Um AVC aqui paralisa o lado contrário do corpo."
  , Organ
      "sensory_cortex"
      "Área somestésica"
      "Recebe tato, dor, temperatura e posição do corpo."
      "A pessoa perde sensibilidade no lado oposto."
  , Organ
      "parietal_lobe"
      "Lobo parietal"
      "Integra os sentidos e a noção de espaço, além de participar da leitura e do cálculo."
      "Lesões atrapalham a orientação e o reconhecimento do próprio corpo."
  , Organ
      "temporal_lobe"
      "Lobo temporal"
      "Audição, compreensão da linguagem e reconhecimento de rostos e objetos."
      "Pode haver dificuldade para entender a fala ou reconhecer pessoas."
  , Organ
      "occipital_lobe"
      "Lobo occipital"
      "Processa a visão."
      "Lesões podem causar cegueira mesmo com os olhos saudáveis."
  , Organ
      "cerebellum"
      "Cerebelo"
      "Equilíbrio, postura e coordenação fina dos movimentos."
      "Os movimentos ficam desajeitados. O álcool o afeta e a pessoa cambaleia."
  , Organ
      "midbrain"
      "Mesencéfalo"
      "Parte do tronco encefálico ligada a reflexos visuais e auditivos e ao movimento dos olhos."
      "A degeneração de neurônios de dopamina nesta região está ligada ao Parkinson."
  , Organ
      "pons"
      "Ponte"
      "Liga o cérebro ao cerebelo e à medula e ajuda a regular a respiração."
      "Lesões aqui podem comprometer movimentos e respiração."
  , Organ
      "medulla"
      "Bulbo"
      "Controla respiração, batimentos, pressão e reflexos como tosse, vômito e deglutição."
      "Uma lesão grave pode ser fatal, porque para funções vitais."
  , Organ
      "hypothalamus"
      "Hipotálamo"
      "Regula fome, sede, temperatura e sono e comanda a hipófise. Produz ADH e ocitocina."
      "Desregula a temperatura, o apetite e vários hormônios."
  , Organ
      "hippocampus"
      "Hipocampo"
      "Essencial para formar memórias novas."
      "É uma das primeiras regiões atingidas no Alzheimer."
  , Organ
      "pituitary"
      "Hipófise"
      "Glândula que comanda outras. Libera GH, TSH, ACTH, FSH, LH e prolactina e armazena ADH e ocitocina."
      "Falta de GH na infância causa nanismo e excesso causa gigantismo."
  , Organ
      "pineal"
      "Glândula pineal"
      "Produz melatonina no escuro e ajuda a regular o ciclo de sono."
      "O ritmo de sono e vigília se desorganiza."
  , Organ
      "thymus"
      "Timo"
      "Onde os linfócitos T amadurecem. É maior na infância."
      "Sem ele na infância, a imunidade celular fica muito comprometida."
  , Organ
      "adrenals"
      "Glândulas suprarrenais"
      "O córtex produz cortisol e aldosterona. A medula produz adrenalina, da reação de luta ou fuga."
      "A falta desses hormônios causa fraqueza e pressão baixa, como na doença de Addison."
  , Organ
      "testes"
      "Testículos"
      "Produzem espermatozoides por meiose e o hormônio testosterona. Ficam fora do abdome para manter temperatura menor."
      "Se não descem para a bolsa escrotal, a produção de espermatozoides é prejudicada."
  , Organ
      "epididymis"
      "Epidídimos"
      "Armazenam os espermatozoides enquanto eles amadurecem e ganham mobilidade."
      "A inflamação, epididimite, causa dor e pode afetar a fertilidade."
  , Organ
      "deferent"
      "Ductos deferentes"
      "Levam os espermatozoides do epidídimo à uretra."
      "São cortados na vasectomia. A ejaculação continua, sem espermatozoides."
  , Organ
      "seminal"
      "Vesículas seminais"
      "Produzem um líquido com frutose, que dá energia aos espermatozoides."
      "O sêmen perde volume e nutrientes."
  , Organ
      "prostate"
      "Próstata"
      "Acrescenta ao sêmen um líquido que ajuda a mobilidade dos espermatozoides."
      "O aumento com a idade aperta a uretra e dificulta urinar."
  , Organ
      "muscle"
      "Músculo"
      "Os músculos esqueléticos se contraem com o deslizamento da actina sobre a miosina, usando ATP e cálcio, e puxam os ossos pelos tendões."
      "Sem oxigênio suficiente no esforço intenso, a célula recorre à fermentação lática, e a fadiga aparece."
  , Organ
      "right_kidney"
      "Rim direito"
      "Filtra o sangue nos néfrons, reabsorve o que o corpo precisa e forma a urina, controlando água e sais."
      "Na insuficiência renal, ureia e outras sobras se acumulam no sangue e pode ser preciso fazer hemodiálise."
  , Organ
      "left_kidney"
      "Rim esquerdo"
      "Filtra o sangue nos néfrons. Sob o hormônio ADH, reabsorve mais água e a urina fica concentrada."
      "Sem ADH, ou sem resposta a ele, a pessoa elimina muita urina diluída. É o diabetes insípido."
  , Organ
      "bladder"
      "Bexiga"
      "Armazena a urina que chega pelos ureteres até ela sair pela uretra."
      "Bactérias que sobem pela uretra causam a cistite, mais comum em mulheres por a uretra ser curta."
  ]
