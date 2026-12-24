module Lainbit.Anatomy.Organs (layers, insides, organ, journey) where

import Prelude

import Data.Array as Array
import Data.Maybe (Maybe)

layers :: Array { id :: String, label :: String }
layers =
  [ { id: "body", label: "Pele" }
  , { id: "skeletal", label: "Esqueleto" }
  , { id: "muscular", label: "Músculos" }
  , { id: "digestive", label: "Digestório" }
  , { id: "respiratory", label: "Respiratório" }
  , { id: "circulatory", label: "Circulatório" }
  , { id: "urinary", label: "Urinário" }
  , { id: "nervous", label: "Nervoso" }
  , { id: "endocrine", label: "Endócrino" }
  , { id: "reproductive", label: "Reprodutor masculino" }
  ]

insides :: Array { id :: String, label :: String, title :: String, text :: String }
insides =
  [ { id: "villus", label: "Vilosidade", title: "Vilosidade intestinal", text: "Dobras minúsculas que multiplicam a área de absorção, aqui cortada ao meio. As bolinhas amarelas são glicose e aminoácidos indo para o sangue. As brancas são gorduras indo para o vaso quilífero, que é linfático." }
  , { id: "alveolus", label: "Alvéolo", title: "Troca de gases no alvéolo", text: "O oxigênio, em azul claro, passa do ar para o sangue. O gás carbônico, em cinza, faz o caminho contrário. Os dois atravessam a parede fina por difusão, sem gastar energia." }
  , { id: "nephron", label: "Néfron", title: "Néfron, a unidade do rim", text: "O sangue é filtrado no glomérulo. No túbulo proximal voltam ao sangue a glicose e boa parte da água. A alça de Henle e o ducto coletor concentram a urina." }
  ]

type Organ = { id :: String, name :: String, does :: String, fails :: String }

organ :: String -> Maybe Organ
organ id = Array.find (\found -> found.id == id) organs

organs :: Array Organ
organs =
  [ { id: "mouth", name: "Boca e língua", does: "Os dentes trituram o alimento e a saliva, com a amilase, começa a digerir o amido. A língua mistura tudo em um bolo alimentar.", fails: "Sem mastigar bem, as enzimas alcançam menos superfície do alimento e o resto da digestão fica mais lento." }
  , { id: "esophagus", name: "Esôfago", does: "Leva o bolo alimentar até o estômago com contrações em onda, o peristaltismo. Ele não digere nada.", fails: "Se a válvula na entrada do estômago não fecha direito, o ácido volta e causa azia, o refluxo." }
  , { id: "stomach", name: "Estômago", does: "Mistura o alimento com o suco gástrico. O ácido clorídrico ativa a pepsina, que começa a digerir as proteínas.", fails: "Quando o muco protetor é vencido, o ácido agride a parede e surge a gastrite ou a úlcera, muitas vezes ligada à bactéria H. pylori." }
  , { id: "liver", name: "Fígado", does: "Produz a bile, guarda glicose como glicogênio, transforma substâncias tóxicas e converte amônia em ureia.", fails: "A bilirrubina se acumula e a pele amarela (icterícia). Hepatites e cirrose comprometem essas funções." }
  , { id: "gallbladder", name: "Vesícula biliar", does: "Armazena e concentra a bile, liberada no duodeno para emulsionar gorduras. A bile não tem enzimas.", fails: "Cálculos podem obstruir a saída da bile, causando dor e dificultando a digestão de gorduras." }
  , { id: "pancreas", name: "Pâncreas", does: "Lança enzimas e bicarbonato no duodeno e produz os hormônios insulina e glucagon, que controlam a glicemia.", fails: "Sem insulina, ou quando as células não respondem a ela, a glicose sobra no sangue. É o diabetes." }
  , { id: "small_intestine", name: "Intestino delgado", does: "Termina a digestão e absorve a maior parte dos nutrientes, ajudado pelas vilosidades e microvilosidades.", fails: "Na doença celíaca, o glúten provoca uma reação que achata as vilosidades e reduz a absorção." }
  , { id: "large_intestine", name: "Intestino grosso", does: "Absorve água e sais minerais, abriga a microbiota e forma as fezes.", fails: "Se a água é mal absorvida, vem a diarreia. Se é absorvida demais, a prisão de ventre." }
  , { id: "heart", name: "Coração", does: "Bombeia o sangue em dois circuitos. O lado direito manda para os pulmões e o esquerdo para o resto do corpo.", fails: "Quando uma artéria coronária entope, parte do músculo fica sem oxigênio. É o infarto." }
  , { id: "arteries", name: "Artérias", does: "Levam o sangue que sai do coração, sob alta pressão, com paredes espessas e elásticas.", fails: "Placas de gordura estreitam o vaso (aterosclerose) e aumentam o risco de infarto e AVC." }
  , { id: "veins", name: "Veias", does: "Trazem o sangue de volta ao coração, sob baixa pressão, com válvulas que impedem o refluxo.", fails: "Válvulas fracas deixam o sangue se acumular nas pernas, formando varizes." }
  , { id: "airways", name: "Traqueia e brônquios", does: "Conduzem o ar até os pulmões. Cílios e muco retêm partículas e microrganismos.", fails: "Na asma, os brônquios inflamam e se contraem, dificultando a passagem do ar." }
  , { id: "right_lung", name: "Pulmão direito", does: "Tem três lobos. Nos alvéolos, o oxigênio passa para o sangue e o gás carbônico sai, por difusão.", fails: "O enfisema, comum em fumantes, destrói alvéolos e reduz a área de troca de gases." }
  , { id: "left_lung", name: "Pulmão esquerdo", does: "Tem dois lobos e deixa espaço para o coração. A troca de gases acontece nos alvéolos.", fails: "Na pneumonia, os alvéolos se enchem de líquido e a troca de gases cai." }
  , { id: "diaphragm", name: "Diafragma", does: "Contrai e desce para o ar entrar, relaxa e sobe para o ar sair.", fails: "Se ele é paralisado, por lesão no nervo frênico, a ventilação fica muito prejudicada." }
  , { id: "bone", name: "Esqueleto", does: "Sustenta, protege órgãos, permite o movimento, guarda cálcio e, na medula óssea vermelha, produz células do sangue.", fails: "Na osteoporose, o osso perde massa e quebra com facilidade." }
  , { id: "frontal_lobe", name: "Lobo frontal", does: "Planejamento, decisão, controle de impulsos e, em geral no lado esquerdo, a produção da fala.", fails: "Lesões mudam o comportamento e podem dificultar falar." }
  , { id: "motor_cortex", name: "Área motora", does: "Comanda os movimentos voluntários. Cada lado do cérebro move o lado oposto do corpo.", fails: "Um AVC aqui paralisa o lado contrário do corpo." }
  , { id: "sensory_cortex", name: "Área somestésica", does: "Recebe tato, dor, temperatura e posição do corpo.", fails: "A pessoa perde sensibilidade no lado oposto." }
  , { id: "parietal_lobe", name: "Lobo parietal", does: "Integra os sentidos e a noção de espaço, além de participar da leitura e do cálculo.", fails: "Lesões atrapalham a orientação e o reconhecimento do próprio corpo." }
  , { id: "temporal_lobe", name: "Lobo temporal", does: "Audição, compreensão da linguagem e reconhecimento de rostos e objetos.", fails: "Pode haver dificuldade para entender a fala ou reconhecer pessoas." }
  , { id: "occipital_lobe", name: "Lobo occipital", does: "Processa a visão.", fails: "Lesões podem causar cegueira mesmo com os olhos saudáveis." }
  , { id: "cerebellum", name: "Cerebelo", does: "Equilíbrio, postura e coordenação fina dos movimentos.", fails: "Os movimentos ficam desajeitados. O álcool o afeta e a pessoa cambaleia." }
  , { id: "midbrain", name: "Mesencéfalo", does: "Parte do tronco encefálico ligada a reflexos visuais e auditivos e ao movimento dos olhos.", fails: "A degeneração de neurônios de dopamina nesta região está ligada ao Parkinson." }
  , { id: "pons", name: "Ponte", does: "Liga o cérebro ao cerebelo e à medula e ajuda a regular a respiração.", fails: "Lesões aqui podem comprometer movimentos e respiração." }
  , { id: "medulla", name: "Bulbo", does: "Controla respiração, batimentos, pressão e reflexos como tosse, vômito e deglutição.", fails: "Uma lesão grave pode ser fatal, porque para funções vitais." }
  , { id: "hypothalamus", name: "Hipotálamo", does: "Regula fome, sede, temperatura e sono e comanda a hipófise. Produz ADH e ocitocina.", fails: "Desregula a temperatura, o apetite e vários hormônios." }
  , { id: "hippocampus", name: "Hipocampo", does: "Essencial para formar memórias novas.", fails: "É uma das primeiras regiões atingidas no Alzheimer." }
  , { id: "pituitary", name: "Hipófise", does: "Glândula que comanda outras. Libera GH, TSH, ACTH, FSH, LH e prolactina e armazena ADH e ocitocina.", fails: "Falta de GH na infância causa nanismo e excesso causa gigantismo." }
  , { id: "pineal", name: "Glândula pineal", does: "Produz melatonina no escuro e ajuda a regular o ciclo de sono.", fails: "O ritmo de sono e vigília se desorganiza." }
  , { id: "thymus", name: "Timo", does: "Onde os linfócitos T amadurecem. É maior na infância.", fails: "Sem ele na infância, a imunidade celular fica muito comprometida." }
  , { id: "adrenals", name: "Glândulas suprarrenais", does: "O córtex produz cortisol e aldosterona. A medula produz adrenalina, da reação de luta ou fuga.", fails: "A falta desses hormônios causa fraqueza e pressão baixa, como na doença de Addison." }
  , { id: "testes", name: "Testículos", does: "Produzem espermatozoides por meiose e o hormônio testosterona. Ficam fora do abdome para manter temperatura menor.", fails: "Se não descem para a bolsa escrotal, a produção de espermatozoides é prejudicada." }
  , { id: "epididymis", name: "Epidídimos", does: "Armazenam os espermatozoides enquanto eles amadurecem e ganham mobilidade.", fails: "A inflamação, epididimite, causa dor e pode afetar a fertilidade." }
  , { id: "deferent", name: "Ductos deferentes", does: "Levam os espermatozoides do epidídimo à uretra.", fails: "São cortados na vasectomia. A ejaculação continua, sem espermatozoides." }
  , { id: "seminal", name: "Vesículas seminais", does: "Produzem um líquido com frutose, que dá energia aos espermatozoides.", fails: "O sêmen perde volume e nutrientes." }
  , { id: "prostate", name: "Próstata", does: "Acrescenta ao sêmen um líquido que ajuda a mobilidade dos espermatozoides.", fails: "O aumento com a idade aperta a uretra e dificulta urinar." }
  , { id: "muscle", name: "Músculo", does: "Os músculos esqueléticos se contraem com o deslizamento da actina sobre a miosina, usando ATP e cálcio, e puxam os ossos pelos tendões.", fails: "Sem oxigênio suficiente no esforço intenso, a célula recorre à fermentação lática, e a fadiga aparece." }
  , { id: "right_kidney", name: "Rim direito", does: "Filtra o sangue nos néfrons, reabsorve o que o corpo precisa e forma a urina, controlando água e sais.", fails: "Na insuficiência renal, ureia e outras sobras se acumulam no sangue e pode ser preciso fazer hemodiálise." }
  , { id: "left_kidney", name: "Rim esquerdo", does: "Filtra o sangue nos néfrons. Sob o hormônio ADH, reabsorve mais água e a urina fica concentrada.", fails: "Sem ADH, ou sem resposta a ele, a pessoa elimina muita urina diluída. É o diabetes insípido." }
  , { id: "bladder", name: "Bexiga", does: "Armazena a urina que chega pelos ureteres até ela sair pela uretra.", fails: "Bactérias que sobem pela uretra causam a cistite, mais comum em mulheres por a uretra ser curta." }
  , { id: "epithelium", name: "Epitélio com microvilosidades", does: "Uma única camada de células que absorve os nutrientes. As microvilosidades aumentam ainda mais a área.", fails: "Se as vilosidades se achatam, como na doença celíaca, a absorção despenca." }
  , { id: "capillary", name: "Capilares sanguíneos", does: "Recebem glicose, aminoácidos, sais e água. Daqui o sangue vai primeiro para o fígado, pela veia porta.", fails: "Com pouca irrigação, o nutriente absorvido não é levado embora e a absorção para." }
  , { id: "lacteal", name: "Vaso quilífero", does: "Capilar linfático que recebe as gorduras, empacotadas em quilomícrons.", fails: "Se a linfa não drena, as gorduras e vitaminas A, D, E e K são mal aproveitadas." }
  , { id: "wall", name: "Parede do intestino", does: "Sustenta as vilosidades e tem a musculatura lisa que faz o peristaltismo.", fails: "Inflamações da parede atrapalham tanto o movimento quanto a absorção." }
  , { id: "sac", name: "Alvéolos", does: "Sacos de parede com uma só célula de espessura e área total enorme, o que favorece a difusão.", fails: "O enfisema destrói as paredes e reduz a área de troca." }
  , { id: "bronchiole", name: "Bronquíolo", does: "Último trecho que leva o ar até os alvéolos.", fails: "Na bronquiolite e na asma ele se estreita e o ar passa com dificuldade." }
  , { id: "arterial", name: "Capilar que chega", does: "Ramo da artéria pulmonar. Na pequena circulação, a artéria leva sangue pobre em oxigênio.", fails: "Um coágulo aqui é a embolia pulmonar, e o trecho ventilado deixa de trocar gases." }
  , { id: "venous", name: "Capilar que sai", does: "Segue para as veias pulmonares, que levam sangue rico em oxigênio ao lado esquerdo do coração.", fails: "Se a troca falha, o sangue volta ao coração com pouco oxigênio." }
  , { id: "glomerulus", name: "Glomérulo", does: "Novelo de capilares onde a pressão empurra água e moléculas pequenas para fora. Proteínas e células ficam no sangue.", fails: "Proteína ou sangue na urina indicam que o filtro está lesado." }
  , { id: "capsule", name: "Cápsula de Bowman", does: "Recolhe o filtrado que sai do glomérulo.", fails: "Sem filtrar, o sangue acumula ureia." }
  , { id: "proximal", name: "Túbulo contorcido proximal", does: "Reabsorve toda a glicose em condições normais, além de aminoácidos, sais e muita água.", fails: "No diabetes, a glicose excede a capacidade de reabsorção, aparece na urina e arrasta água." }
  , { id: "henle", name: "Alça de Henle", does: "Cria o gradiente de concentração no rim, essencial para economizar água.", fails: "Sem o gradiente, a urina não se concentra." }
  , { id: "distal", name: "Túbulo contorcido distal", does: "Ajusta sais e pH. A aldosterona aumenta aqui a reabsorção de sódio.", fails: "Falta de aldosterona faz perder sódio e derruba a pressão." }
  , { id: "collecting", name: "Ducto coletor", does: "Junta a urina de vários néfrons. O ADH abre canais de água e concentra a urina.", fails: "O álcool inibe o ADH, por isso se urina mais e vem a desidratação." }
  ]

journey :: Array { organ :: String, title :: String, text :: String }
journey =
  [ { organ: "mouth", title: "Na boca", text: "Mastigação (digestão mecânica) e amilase salivar (digestão química do amido), em pH próximo do neutro." }
  , { organ: "esophagus", title: "Descendo o esôfago", text: "O peristaltismo empurra o bolo alimentar. Funciona até de cabeça para baixo, porque não depende da gravidade." }
  , { organ: "stomach", title: "No estômago", text: "Em pH por volta de 2, a pepsina quebra proteínas. A amilase da saliva para de agir. O bolo vira quimo." }
  , { organ: "small_intestine", title: "No intestino delgado", text: "Chegam a bile, que emulsiona gorduras, e o suco pancreático, cujo bicarbonato neutraliza o ácido. Aqui ocorre a maior parte da absorção." }
  , { organ: "large_intestine", title: "No intestino grosso", text: "Água e sais são absorvidos, bactérias fermentam restos e produzem vitamina K, e o que sobra vira fezes." }
  ]
