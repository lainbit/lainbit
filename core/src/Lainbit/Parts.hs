{- FOURMOLU_DISABLE -}
module Lainbit.Parts
  ( Part (..)
  , partsOf
  ) where

import Data.Aeson (ToJSON)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import GHC.Generics (Generic)

import Lainbit.Roadmap (Slug)

data Part = Part
  { name :: Text
  , goals :: [Text]
  , lessons :: [Text]
  }
  deriving stock (Show, Eq, Generic)
  deriving anyclass (ToJSON)

partsOf :: Slug -> [Part]
partsOf slug = Map.findWithDefault [] slug parts

parts :: Map Slug [Part]
parts =
  Map.fromList
    [ ( "redacao-dissertacao"
      , [ Part "Estrutura" ["Introdução com tese", "Desenvolvimento com argumento e exemplo", "Conclusão", "Paragrafação"] ["https://www.youtube.com/watch?v=nEImAvz96EI", "https://www.youtube.com/watch?v=CjUCTZstyK8"]
        , Part "Tese" ["Delimitar o tema", "Tomar posição", "Justificar com causa"] ["https://www.youtube.com/watch?v=WfP2bl5xb5E", "https://www.youtube.com/watch?v=m01EJtAnW3Q"]
        , Part "Competências" ["O que a competência 1 avalia", "O que a competência 2 avalia", "O que a competência 3 avalia", "O que zera uma redação"] []
        ]
      )
    , ( "redacao-coesao"
      , [ Part "Conectivos" ["Conectivos de adição e oposição", "Conectivos de causa e conclusão", "Coesão referencial"] ["https://www.youtube.com/watch?v=IIU6i3UXyi0", "https://www.youtube.com/watch?v=iIQU2sb8GZU", "https://www.youtube.com/watch?v=lAPl67ZbAnQ"]
        , Part "Costura entre parágrafos" ["Abrir o parágrafo retomando o anterior", "Trocar repetição por sinônimo ou pronome"] []
        ]
      )
    , ( "redacao-repertorio"
      , [ Part "História do Brasil" ["Escravidão e seus legados", "Ditadura e redemocratização", "Constituição de 1988"] ["https://www.youtube.com/watch?v=3ateJmPqh80", "https://www.youtube.com/watch?v=C69nh5k77oQ"]
        , Part "Ciência e tecnologia" ["Revoluções tecnológicas", "Algoritmos, dados e redes", "Ciência e negacionismo"] ["https://www.youtube.com/watch?v=C69nh5k77oQ", "https://www.youtube.com/watch?v=29l3rTMunHQ"]
        , Part "Filosofia e sociologia" ["Pensadores clássicos", "Pensadores contemporâneos", "Como encaixar o repertório no argumento"] ["https://www.youtube.com/watch?v=29l3rTMunHQ", "https://www.youtube.com/watch?v=3ateJmPqh80"]
        ]
      )
    , ( "redacao-intervencao"
      , [ Part "Os cinco elementos" ["Agente e ação", "Meio e finalidade", "Detalhamento", "Proposta articulada à tese"] ["https://www.youtube.com/watch?v=1mlMoLJpZmM", "https://www.youtube.com/watch?v=caiqJbCHni4", "https://www.youtube.com/watch?v=LcTBcoKjk7U"]
        , Part "Direitos humanos" ["O que fere os direitos humanos", "Ligar cada ação a um problema do texto"] []
        ]
      )
    , ( "redacao-completa"
      , [ Part "Antes de escrever" ["Ler a coletânea", "Escolher dois argumentos", "Fazer um esquema"] []
        , Part "Depois de escrever" ["Concordância e regência", "Pontuação", "Desvios mais comuns na sua redação"] ["https://www.youtube.com/watch?v=AMbFB_cFYek", "https://www.youtube.com/watch?v=X61lboe5_pM"]
        , Part "Dissertação da Fuvest" ["Ler a coletânea sem copiar", "Problematizar o tema", "Voz autoral e argumentação filosófica"] ["https://www.youtube.com/watch?v=jN1PzHGxom0", "https://www.youtube.com/watch?v=tDwcYr_-j0g", "https://www.youtube.com/watch?v=IGmZHrihXN8"]
        ]
      )
    , ( "interpretacao-textos"
      , [ Part "Ler o texto" ["Tema e tese do texto", "Informação explícita e implícita", "Inferência e pressuposto", "Ironia e ambiguidade", "Intertextualidade"] ["https://www.youtube.com/watch?v=alAXSk8ly-o", "https://www.youtube.com/watch?v=IRe1duamo0M", "https://www.youtube.com/watch?v=XsN0e_xPyNI"]
        , Part "Ler a pergunta" ["Achar o comando da questão", "Eliminar alternativa que extrapola"] []
        ]
      )
    , ( "generos-textuais"
      , [ Part "Gêneros" ["Notícia, artigo e editorial", "Crônica e conto", "Charge e tirinha", "Campanha publicitária"] []
        , Part "Mundo digital" ["Memes e hipertexto", "Desinformação e checagem"] []
        ]
      )
    , ( "funcoes-figuras"
      , [ Part "Funções da linguagem" ["Função emotiva e conativa", "Função referencial e fática", "Função poética e metalinguística"] ["https://www.youtube.com/watch?v=d6kS7zj8p2Q", "https://www.youtube.com/watch?v=iwyZbcC9pU0", "https://www.youtube.com/watch?v=Ucjv4LT8CSg", "https://www.youtube.com/watch?v=i5NSReCImb4"]
        , Part "Figuras" ["Metáfora, metonímia e comparação", "Antítese, paradoxo e ironia", "Hipérbole, eufemismo e prosopopeia", "Figuras sonoras e de sintaxe"] ["https://www.youtube.com/watch?v=n0e75nRstcU", "https://www.youtube.com/watch?v=Hi-2LNNg4SE", "https://www.youtube.com/watch?v=glPhVO3NbM4"]
        ]
      )
    , ( "variacao-linguistica"
      , [ Part "Variação" ["Variação regional", "Variação social", "Variação histórica", "Preconceito linguístico"] []
        , Part "Registro" ["Linguagem formal e informal", "Fala e escrita"] []
        ]
      )
    , ( "literatura-brasileira"
      , [ Part "Das origens ao Arcadismo" ["Cantigas trovadorescas", "Gil Vicente e Camões", "Barroco: Gregório de Matos e Vieira", "Arcadismo: Gonzaga e Cláudio"] ["https://www.youtube.com/watch?v=N8aCwmWgVyA", "https://www.youtube.com/watch?v=1FN2jCxgnt0", "https://www.youtube.com/watch?v=-ko2O_3gijM"]
        , Part "Romantismo" ["Gerações da poesia romântica", "Romance indianista e urbano: Alencar", "Castro Alves e a poesia social"] ["https://www.youtube.com/watch?v=PyUy_9mKGCk", "https://www.youtube.com/watch?v=M7okFxuX8fM", "https://www.youtube.com/watch?v=HoaCn9VnY2w"]
        , Part "Realismo e Naturalismo" ["Machado de Assis: narrador e ironia", "Memórias póstumas e Dom Casmurro", "Naturalismo: Aluísio Azevedo"] ["https://www.youtube.com/watch?v=iCXp_ic4p_E", "https://www.youtube.com/watch?v=0ca0bBqnxE4"]
        , Part "Parnasianismo e Simbolismo" ["Olavo Bilac e a forma", "Cruz e Sousa e Alphonsus de Guimaraens"] ["https://www.youtube.com/watch?v=JKmrUc1PhuE", "https://www.youtube.com/watch?v=rVjVUTXHocQ"]
        , Part "Modernismo" ["Euclides, Lima Barreto e Monteiro Lobato", "Semana de 22 e 1ª geração", "Romance de 30", "Geração de 45: Guimarães Rosa e Clarice"] ["https://www.youtube.com/watch?v=UBxq1C4jVLE", "https://www.youtube.com/watch?v=WmOICqpg4Rg", "https://www.youtube.com/watch?v=PyojY1qM9pU"]
        , Part "Contemporânea" ["Poesia concreta e marginal", "Prosa contemporânea brasileira", "Literatura africana de língua portuguesa"] ["https://www.youtube.com/watch?v=dWmGwQCl32s"]
        ]
      )
    , ( "artes-vanguardas"
      , [ Part "Vanguardas" ["Expressionismo", "Cubismo", "Dadaísmo", "Surrealismo"] []
        , Part "Brasil" ["Semana de Arte Moderna", "Tarsila, Anita e Di Cavalcanti", "Arte indígena e afro-brasileira"] []
        , Part "Hoje" ["Arte de rua e grafite", "Patrimônio material e imaterial"] []
        ]
      )
    , ( "praticas-corporais"
      , [ Part "Cultura do corpo" ["Dança e identidade", "Lutas e capoeira", "Jogos e brincadeiras"] []
        , Part "Saúde" ["Padrões de beleza", "Exercício e sedentarismo", "Doping"] []
        , Part "Esporte" ["Esporte de rendimento e de lazer", "Esporte e inclusão"] []
        ]
      )
    , ( "lingua-estrangeira"
      , [ Part "Estratégias de leitura" ["Skimming e scanning", "Cognatos", "Ideia principal"] ["https://www.youtube.com/watch?v=9CMcO-d54M8", "https://www.youtube.com/watch?v=ZwwLcjoMlhg"]
        , Part "Vocabulário" ["Falsos cognatos comuns", "Inferência pelo contexto", "Phrasal verbs frequentes"] ["https://www.youtube.com/watch?v=K8h7KVOKOPE", "https://www.youtube.com/watch?v=tm146KlVzJw", "https://www.youtube.com/watch?v=mlNIlqQUL3o"]
        , Part "Gramática para ler" ["Tempos verbais e voz passiva", "Modal verbs", "Linking words"] ["https://www.youtube.com/watch?v=eIANSjdB53k", "https://www.youtube.com/watch?v=KNKl_xfdyJg", "https://www.youtube.com/watch?v=VOMr4JRoJvc"]
        ]
      )
    , ( "matematica-basica"
      , [ Part "Conjuntos numéricos" ["Naturais, inteiros, racionais e reais", "Dízimas periódicas em fração", "Intervalos e operações com conjuntos", "MMC, MDC e divisibilidade"] ["https://www.youtube.com/watch?v=Y_mYgLkuEl4", "https://www.youtube.com/watch?v=A8rEk8cqsnM"]
        , Part "Frações, potências e raízes" ["Operações com frações", "Propriedades de potências", "Simplificação de radicais", "Racionalização de denominadores"] ["https://www.youtube.com/watch?v=SgJpB78R7x0", "https://www.youtube.com/watch?v=4Vfw1XiHTpM", "https://www.youtube.com/watch?v=QmIjZgKhAEo"]
        , Part "Produtos notáveis" ["Quadrado da soma e da diferença", "Produto da soma pela diferença", "Cubo da soma e da diferença", "Fator comum e agrupamento", "Simplificação de frações algébricas"] ["https://www.youtube.com/watch?v=_3YQvVKbqn0", "https://www.youtube.com/watch?v=3amBZupsIdc"]
        , Part "Primeiro grau" ["Equação do 1º grau", "Sistemas 2x2 por substituição e adição", "Inequação do 1º grau", "Problemas com equações"] ["https://www.youtube.com/watch?v=Tu08PYjt-2Q", "https://www.youtube.com/watch?v=LsX-0I5w9UE"]
        , Part "Segundo grau" ["Bhaskara e discriminante", "Soma e produto das raízes", "Equações biquadradas", "Equações irracionais"] ["https://www.youtube.com/watch?v=toAaUBwitFE", "https://www.youtube.com/watch?v=qYQllsg8ka8"]
        ]
      )
    , ( "razao-porcentagem"
      , [ Part "Razão e regra de três" ["Razão e escala", "Grandezas diretamente e inversamente proporcionais", "Regra de três simples", "Regra de três composta"] ["https://www.youtube.com/watch?v=uIulBEk8gcM", "https://www.youtube.com/watch?v=alLifth7gxE", "https://www.youtube.com/watch?v=buYey1YGJhA"]
        , Part "Porcentagem e juros" ["Porcentagem e fator de multiplicação", "Aumentos e descontos sucessivos", "Juros simples", "Juros compostos"] ["https://www.youtube.com/watch?v=CERiIwParX4", "https://www.youtube.com/watch?v=N27xZJj1m-4", "https://www.youtube.com/watch?v=790S9GR5bWU"]
        ]
      )
    , ( "funcoes-graficos"
      , [ Part "O que é função" ["Definição e notação", "Domínio de funções reais", "Leitura de gráficos", "Funções injetora, sobrejetora e bijetora", "Crescimento e paridade"] ["https://www.youtube.com/watch?v=SPZqQ5qn3P0"]
        , Part "Função afim" ["Coeficientes angular e linear", "Zero da função afim", "Sinal da função afim", "Problemas de taxa constante"] ["https://www.youtube.com/watch?v=hdMFlAv5GkU", "https://www.youtube.com/watch?v=hvuFvG24FdQ"]
        , Part "Função quadrática" ["Gráfico da parábola", "Vértice e eixo de simetria", "Máximo e mínimo em problemas", "Inequações do 2º grau"] ["https://www.youtube.com/watch?v=Z5aVW_Zgifk", "https://www.youtube.com/watch?v=LvuwG4kEMZQ"]
        , Part "Função modular" ["Definição de módulo", "Gráfico da função modular", "Equações modulares", "Inequações modulares"] ["https://www.youtube.com/watch?v=sXFdCZXzRT8"]
        , Part "Composta e inversa" ["Composição de funções", "Condição de inversibilidade", "Cálculo da inversa", "Gráfico da inversa (simetria com y = x)"] ["https://www.youtube.com/watch?v=V9yhPL87lGs", "https://www.youtube.com/watch?v=k-BPycvaZLA"]
        ]
      )
    , ( "exponencial-logaritmo"
      , [ Part "Exponencial" ["Gráfico da exponencial", "Equações exponenciais", "Inequações exponenciais", "Crescimento e decaimento"] ["https://www.youtube.com/watch?v=n5NRv2cWQIg", "https://www.youtube.com/watch?v=TTzCRMqadSk"]
        , Part "Logaritmo" ["Definição e condições de existência", "Propriedades operatórias", "Mudança de base", "Equações logarítmicas"] ["https://www.youtube.com/watch?v=esdFuyG7zGs", "https://www.youtube.com/watch?v=57GCmhQiriE"]
        , Part "Função logarítmica" ["Gráfico e inversa da exponencial", "Inequações logarítmicas", "Escalas: pH, decibéis, Richter", "Meia-vida e juros contínuos"] ["https://www.youtube.com/watch?v=MkgfW2MMnHc", "https://www.youtube.com/watch?v=Fdbc8x0bUT0"]
        ]
      )
    , ( "sequencias"
      , [ Part "Progressão aritmética" ["Termo geral da PA", "Soma dos termos da PA", "Interpolação aritmética"] ["https://www.youtube.com/watch?v=TC2HcZV3mGo", "https://www.youtube.com/watch?v=c6YDcILFFDM"]
        , Part "Progressão geométrica" ["Termo geral da PG", "Soma finita da PG", "Soma infinita da PG", "PA e PG juntas"] ["https://www.youtube.com/watch?v=Jad_XG9bDCE", "https://www.youtube.com/watch?v=N_EatIhGANo"]
        ]
      )
    , ( "geometria"
      , [ Part "Ângulos e polígonos" ["Ângulos entre paralelas", "Soma dos ângulos internos", "Diagonais de polígonos", "Ângulos de polígonos regulares"] ["https://www.youtube.com/watch?v=0CnUdzmpO8E", "https://www.youtube.com/watch?v=cooNCC78aBI"]
        , Part "Semelhança e Tales" ["Casos de semelhança", "Razão de semelhança e de áreas", "Teorema de Tales", "Teorema da bissetriz interna"] ["https://www.youtube.com/watch?v=LxFlnxS6iMg"]
        , Part "Triângulo retângulo" ["Teorema de Pitágoras", "Projeções e altura relativa à hipotenusa", "Triângulos pitagóricos"] ["https://www.youtube.com/watch?v=f4JBVvr72MQ"]
        , Part "Pontos notáveis" ["Baricentro e medianas", "Incentro e bissetrizes", "Circuncentro e mediatrizes", "Ortocentro e alturas"] ["https://www.youtube.com/watch?v=dAZ-mUZbA-A"]
        , Part "Circunferência" ["Ângulo central e inscrito", "Retas tangentes", "Quadriláteros inscritíveis", "Potência de ponto"] ["https://www.youtube.com/watch?v=NKEPE99XOkQ", "https://www.youtube.com/watch?v=JphuTOv_kE8", "https://www.youtube.com/watch?v=qKyE7Q8rr1I"]
        , Part "Áreas" ["Triângulos (incluindo Heron)", "Quadriláteros", "Círculo, setor e coroa", "Polígonos regulares", "Razão entre áreas"] ["https://www.youtube.com/watch?v=Xff30CYiCk4", "https://www.youtube.com/watch?v=obCjrsfuBJ0"]
        ]
      )
    , ( "geometria-espacial"
      , [ Part "Prismas e cilindros" ["Planificação de sólidos", "Área de prismas e cilindros", "Volume de prismas e cilindros", "Diagonais do cubo e do paralelepípedo"] ["https://www.youtube.com/watch?v=n_ahun94Wgw", "https://www.youtube.com/watch?v=0m9jKXagtD4", "https://www.youtube.com/watch?v=-aSbITXntMA"]
        , Part "Pirâmides e cones" ["Apótema e altura", "Área de pirâmides e cones", "Volume de pirâmides e cones", "Seções paralelas à base"] ["https://www.youtube.com/watch?v=U2Ip283DZiM", "https://www.youtube.com/watch?v=RJSBvqVWHJo"]
        , Part "Esfera" ["Área e volume da esfera", "Fuso e cunha", "Esfera inscrita e circunscrita", "Sólidos inscritos em cilindros"] ["https://www.youtube.com/watch?v=4mEqtfBXrl8"]
        , Part "Troncos" ["Tronco de pirâmide", "Tronco de cone", "Razão de volumes semelhantes"] ["https://www.youtube.com/watch?v=0LbsSk94y84"]
        ]
      )
    , ( "trigonometria"
      , [ Part "No triângulo retângulo" ["Seno, cosseno e tangente", "Ângulos notáveis", "Problemas de altura e distância"] ["https://www.youtube.com/watch?v=4iBoFDSyVaM"]
        , Part "Ciclo trigonométrico" ["Radianos e graus", "Arcos côngruos", "Sinais nos quadrantes", "Redução ao 1º quadrante"] ["https://www.youtube.com/watch?v=dId25BOgIjg", "https://www.youtube.com/watch?v=RJGs8uCj8XQ", "https://www.youtube.com/watch?v=8gwCPpp_Ujo"]
        , Part "Funções e gráficos" ["Gráficos de seno e cosseno", "Período, amplitude e imagem", "Função tangente", "Transformações de gráficos"] ["https://www.youtube.com/watch?v=n4g7t_znphc"]
        , Part "Identidades" ["Relação fundamental", "Secante, cossecante e cotangente", "Adição e subtração de arcos", "Arco duplo e arco metade"] ["https://www.youtube.com/watch?v=99J5IHR-Ld0", "https://www.youtube.com/watch?v=390o5Dzzy9E", "https://www.youtube.com/watch?v=gfwxZV5YdsI"]
        , Part "Equações" ["Equações elementares", "Equações com identidades", "Inequações no ciclo", "Soluções num intervalo"] ["https://www.youtube.com/watch?v=svXpzkht0bA"]
        , Part "Lei dos senos e dos cossenos" ["Lei dos senos", "Lei dos cossenos", "Área com seno do ângulo", "Resolução de triângulos quaisquer"] ["https://www.youtube.com/watch?v=qZtwJEhjg_4"]
        ]
      )
    , ( "geometria-analitica"
      , [ Part "Pontos" ["Plano cartesiano", "Distância entre pontos", "Ponto médio e baricentro", "Condição de alinhamento"] ["https://www.youtube.com/watch?v=OD60q9DcLy8"]
        , Part "Retas" ["Equações geral e reduzida", "Coeficiente angular", "Retas paralelas e perpendiculares", "Interseção de retas"] ["https://www.youtube.com/watch?v=XDS75rMyRTA", "https://www.youtube.com/watch?v=0P24QPOvEMA"]
        , Part "Distância e área" ["Distância de ponto a reta", "Distância entre paralelas", "Área pelo determinante"] ["https://www.youtube.com/watch?v=FSfwY1fM4EI"]
        , Part "Circunferência" ["Equações reduzida e geral", "Centro e raio", "Posição de ponto e reta", "Posição entre circunferências"] ["https://www.youtube.com/watch?v=p93CirSoL8A", "https://www.youtube.com/watch?v=tu81HCPl4mU"]
        , Part "Cônicas" ["Elipse: focos e excentricidade", "Hipérbole e assíntotas", "Parábola: foco e diretriz", "Reconhecer cônicas pela equação"] ["https://www.youtube.com/watch?v=AQV5O0Go_YE", "https://www.youtube.com/watch?v=9xoLazPxV6w", "https://www.youtube.com/watch?v=mCcmt5RyfNI"]
        ]
      )
    , ( "estatistica-probabilidade"
      , [ Part "Medidas" ["Média aritmética e ponderada", "Moda e mediana", "Variância e desvio padrão", "Leitura de gráficos e tabelas"] ["https://www.youtube.com/watch?v=Iq1TputJKnE", "https://www.youtube.com/watch?v=HnvMSaLpmIU"]
        , Part "Gráficos" ["Gráfico de barras, linhas e setores", "Histograma", "Gráfico que engana"] []
        ]
      )
    , ( "contagem-probabilidade"
      , [ Part "Princípio da contagem" ["Princípio multiplicativo", "Princípio aditivo", "Árvores de possibilidades"] ["https://www.youtube.com/watch?v=AytTPFOKXdg", "https://www.youtube.com/watch?v=9Vd9qUtYXCo"]
        , Part "Agrupamentos" ["Fatorial", "Permutação simples e com repetição", "Permutação circular", "Arranjos", "Combinações e quando usar cada uma"] ["https://www.youtube.com/watch?v=imVRJaTp4lg", "https://www.youtube.com/watch?v=8CMvYZad6i4", "https://www.youtube.com/watch?v=Xb5AL9fEW2Q"]
        , Part "Binômio de Newton" ["Números binomiais", "Triângulo de Pascal", "Termo geral do binômio"] ["https://www.youtube.com/watch?v=YPCemH1cCYw", "https://www.youtube.com/watch?v=wfEakEAizMA"]
        , Part "Probabilidade" ["Espaço amostral e eventos", "União e complementar", "Probabilidade condicional", "Eventos independentes", "Distribuição binomial"] ["https://www.youtube.com/watch?v=fuaiSkhTirc", "https://www.youtube.com/watch?v=Xz5RgidQ6Vw", "https://www.youtube.com/watch?v=3_0KcVbbaV8"]
        ]
      )
    , ( "matrizes-sistemas"
      , [ Part "Matrizes e determinantes" ["Tipos e operações com matrizes", "Matriz inversa", "Determinantes: Sarrus e Laplace", "Propriedades dos determinantes"] ["https://www.youtube.com/watch?v=lZ9onrdpusA", "https://www.youtube.com/watch?v=XaZZNxj26qU", "https://www.youtube.com/watch?v=726AOpEEXrw"]
        , Part "Sistemas lineares" ["Representação matricial", "Escalonamento", "Classificação (SPD, SPI, SI)", "Discussão com parâmetro"] ["https://www.youtube.com/watch?v=mw0mEZ4DBsk", "https://www.youtube.com/watch?v=40LjiTXFuyY", "https://www.youtube.com/watch?v=s958ELGm2ps"]
        ]
      )
    , ( "polinomios-complexos"
      , [ Part "Polinômios" ["Grau, valor numérico e identidade", "Divisão de polinômios", "Briot-Ruffini", "Teorema do resto"] ["https://www.youtube.com/watch?v=RevbMgyMQmg", "https://www.youtube.com/watch?v=WjmENMLiKbc", "https://www.youtube.com/watch?v=wd8i0cxmS2c"]
        , Part "Equações algébricas" ["Teorema fundamental da álgebra", "Multiplicidade de raízes", "Relações de Girard", "Raízes racionais e complexas conjugadas"] ["https://www.youtube.com/watch?v=4x44C0qbz0g", "https://www.youtube.com/watch?v=m2MSn45YCxY", "https://www.youtube.com/watch?v=pvEXTNnfDKo"]
        , Part "Números complexos" ["Unidade imaginária e potências de i", "Operações na forma algébrica", "Conjugado e divisão", "Plano de Argand-Gauss"] ["https://www.youtube.com/watch?v=SeJ0eNKfxRg", "https://www.youtube.com/watch?v=va4iINd_Uic", "https://www.youtube.com/watch?v=AxMz26UaQjU"]
        , Part "Forma trigonométrica" ["Módulo e argumento", "Forma trigonométrica", "Multiplicação e divisão", "Potenciação (De Moivre) e raízes"] ["https://www.youtube.com/watch?v=bLEe2FPQb-s", "https://www.youtube.com/watch?v=txFdo3x3vGs", "https://www.youtube.com/watch?v=A_fZaUU2qNo"]
        ]
      )
    , ( "mecanica"
      , [ Part "Grandezas e vetores" ["Sistema Internacional e conversões", "Notação científica e ordem de grandeza", "Análise dimensional", "Soma e decomposição de vetores"] ["https://www.youtube.com/watch?v=FtLtDqE-VX0", "https://www.youtube.com/watch?v=8BElAJMF2EQ"]
        , Part "Movimento em linha reta" ["Velocidade média", "Função horária do MU", "Funções do MUV", "Torricelli", "Gráficos s×t, v×t e a×t"] ["https://www.youtube.com/watch?v=WVRNcd3fNlk", "https://www.youtube.com/watch?v=U6RYlvMsiuY"]
        , Part "Queda livre" ["Aceleração da gravidade", "Tempo de queda", "Altura máxima no lançamento vertical"] ["https://www.youtube.com/watch?v=d8grSgBNMJw", "https://www.youtube.com/watch?v=ghv9Zj61AdM", "https://www.youtube.com/watch?v=aWu5EPIR6WI"]
        , Part "Lançamentos" ["Independência dos movimentos", "Lançamento horizontal", "Lançamento oblíquo: alcance e altura máxima"] ["https://www.youtube.com/watch?v=zAmUF3skHn4", "https://www.youtube.com/watch?v=ADi_LP4VWKw", "https://www.youtube.com/watch?v=mn8EyyR2mEk"]
        , Part "Movimento circular" ["Período e frequência", "Velocidade angular", "Aceleração centrípeta", "Transmissão por polias e engrenagens"] ["https://www.youtube.com/watch?v=iqV4TQ9UrWQ", "https://www.youtube.com/watch?v=4ZGJgTKyLs4", "https://www.youtube.com/watch?v=7KeFLT8k_w8"]
        ]
      )
    , ( "leis-newton"
      , [ Part "As três leis" ["Inércia", "Princípio fundamental (F = ma)", "Ação e reação", "Diagrama de forças", "Sistemas de blocos e polias"] ["https://www.youtube.com/watch?v=SYqZrICH2NE", "https://www.youtube.com/watch?v=rB3qCtLGxvo", "https://www.youtube.com/watch?v=Q22KQiqP8HA"]
        , Part "Atrito e plano inclinado" ["Atrito estático e cinético", "Decomposição no plano inclinado", "Plano inclinado com atrito"] ["https://www.youtube.com/watch?v=jggD82vw_7s", "https://www.youtube.com/watch?v=e-NOaJtqqV8", "https://www.youtube.com/watch?v=5EZxNxn49U8"]
        , Part "Forças na curva" ["Resultante centrípeta", "Curvas e lombadas", "Looping e pêndulo"] ["https://www.youtube.com/watch?v=fboSjfGB1So", "https://www.youtube.com/watch?v=G5An5LntO5o"]
        ]
      )
    , ( "energia-trabalho"
      , [ Part "Trabalho e potência" ["Trabalho de força constante", "Trabalho pela área do gráfico", "Potência e rendimento", "Teorema da energia cinética"] ["https://www.youtube.com/watch?v=bWMg439nUWY", "https://www.youtube.com/watch?v=PJSje1dMxTo", "https://www.youtube.com/watch?v=pLDA6ZguYbc"]
        , Part "Conservação da energia" ["Energia potencial gravitacional", "Energia potencial elástica", "Conservação da energia", "Sistemas dissipativos"] ["https://www.youtube.com/watch?v=yJWRdy7PSUY", "https://www.youtube.com/watch?v=eGXtvT81u0I", "https://www.youtube.com/watch?v=rft9bR66m4s"]
        , Part "Pêndulo e mola" ["Período do massa-mola", "Período do pêndulo simples", "Energia no MHS"] ["https://www.youtube.com/watch?v=nGG9L58X_eA", "https://www.youtube.com/watch?v=2o297quncOM"]
        ]
      )
    , ( "impulso-colisoes"
      , [ Part "Impulso e colisões" ["Impulso e teorema do impulso", "Conservação da quantidade de movimento", "Colisões elásticas e inelásticas", "Coeficiente de restituição"] ["https://www.youtube.com/watch?v=_iZm9QwTluc", "https://www.youtube.com/watch?v=mWG1L98Tugw", "https://www.youtube.com/watch?v=hlyV5D2s_mM"]
        ]
      )
    , ( "equilibrio-corpos"
      , [ Part "Equilíbrio" ["Equilíbrio do ponto material", "Momento de uma força", "Equilíbrio do corpo extenso", "Alavancas"] ["https://www.youtube.com/watch?v=jQ131Wc8E1I", "https://www.youtube.com/watch?v=ztlhTx3PzDY"]
        ]
      )
    , ( "hidrostatica"
      , [ Part "Pressão" ["Densidade e pressão", "Teorema de Stevin", "Pressão atmosférica e manômetros", "Princípio de Pascal e prensa hidráulica"] ["https://www.youtube.com/watch?v=EUEuBwxAFWE", "https://www.youtube.com/watch?v=Bfn2Bed6nxk", "https://www.youtube.com/watch?v=MgFKKbmkb3E"]
        , Part "Empuxo" ["Empuxo e Arquimedes", "Peso aparente", "Flutuação e fração submersa"] ["https://www.youtube.com/watch?v=N6y8pNbETpE", "https://www.youtube.com/watch?v=eW6g30FoQDk", "https://www.youtube.com/watch?v=pQlCv40jTCc"]
        ]
      )
    , ( "gravitacao"
      , [ Part "Kepler e Newton" ["Leis de Kepler", "Lei da gravitação universal", "Gravidade em altitude", "Satélites e velocidade orbital"] ["https://www.youtube.com/watch?v=-8140NsksEg"]
        ]
      )
    , ( "termologia"
      , [ Part "Temperatura e dilatação" ["Escalas termométricas", "Dilatação linear, superficial e volumétrica", "Dilatação dos líquidos e da água"] ["https://www.youtube.com/watch?v=oGgzaSG5wjI", "https://www.youtube.com/watch?v=sJpd0CDDrTU", "https://www.youtube.com/watch?v=ffpogGrWyFY"]
        , Part "Calor" ["Calor sensível", "Calor latente", "Trocas de calor", "Curvas de aquecimento", "Propagação do calor"] ["https://www.youtube.com/watch?v=vQ0Io2HKcbs", "https://www.youtube.com/watch?v=1KUznqAQGTQ", "https://www.youtube.com/watch?v=BW73XwY8_KA"]
        ]
      )
    , ( "gases-maquinas"
      , [ Part "Gases ideais" ["Clapeyron (PV = nRT)", "Transformações isotérmica, isobárica e isocórica", "Lei geral dos gases"] ["https://www.youtube.com/watch?v=Oi_DxGuFLvM", "https://www.youtube.com/watch?v=nKA-AlxBmZ0", "https://www.youtube.com/watch?v=ZTCarNFMrHo"]
        , Part "Termodinâmica" ["Trabalho de um gás", "1ª lei da termodinâmica", "Transformação adiabática", "Ciclos e máquinas térmicas", "Ciclo de Carnot e rendimento"] ["https://www.youtube.com/watch?v=5SWMTWvzYA8", "https://www.youtube.com/watch?v=kNzjPoNwU20", "https://www.youtube.com/watch?v=jOnrnbOCdss"]
        ]
      )
    , ( "eletricidade"
      , [ Part "Carga e força elétrica" ["Carga elementar e quantização", "Processos de eletrização", "Lei de Coulomb", "Força resultante entre cargas"] ["https://www.youtube.com/watch?v=bglmaanxQ_U", "https://www.youtube.com/watch?v=ktatkm5Wzmg"]
        , Part "Campo e potencial" ["Campo de carga puntiforme", "Linhas de campo e campo uniforme", "Potencial e energia potencial", "Trabalho da força elétrica", "Condutores em equilíbrio"] ["https://www.youtube.com/watch?v=wr1mlhcugV8", "https://www.youtube.com/watch?v=bgN6AtasL68", "https://www.youtube.com/watch?v=Vw5CSzdd2kQ"]
        , Part "Corrente e resistência" ["Corrente elétrica", "1ª lei de Ohm", "2ª lei de Ohm e resistividade", "Gráficos U×i"] ["https://www.youtube.com/watch?v=sfcRdXncCqM", "https://www.youtube.com/watch?v=LC0nL4cjxYg", "https://www.youtube.com/watch?v=T6awG0Xrmss"]
        , Part "Associação de resistores" ["Associação em série", "Associação em paralelo", "Associação mista", "Curto-circuito e ponte de Wheatstone"] ["https://www.youtube.com/watch?v=igikE8euUmk", "https://www.youtube.com/watch?v=7DwvrdegXP4", "https://www.youtube.com/watch?v=HN35JN31ges"]
        , Part "Geradores e Kirchhoff" ["Gerador real e curva característica", "Receptores", "Lei de Pouillet", "Leis de Kirchhoff", "Amperímetro e voltímetro"] ["https://www.youtube.com/watch?v=ci_RBRQL98I", "https://www.youtube.com/watch?v=JiLybWxuVpk", "https://www.youtube.com/watch?v=5q0ss9G8Xlc"]
        , Part "Capacitores" ["Capacitância", "Energia armazenada", "Associação de capacitores"] ["https://www.youtube.com/watch?v=wG0sQz91MKc", "https://www.youtube.com/watch?v=314hWpdLT8o", "https://www.youtube.com/watch?v=gBbzzq5TV9U"]
        , Part "Consumo de energia" ["Potência dissipada", "Consumo em kWh", "Efeito Joule"] ["https://www.youtube.com/watch?v=fwMDK4h3Bbg", "https://www.youtube.com/watch?v=I95-8V6nz_A", "https://www.youtube.com/watch?v=B_VQwbU2ckM"]
        ]
      )
    , ( "magnetismo"
      , [ Part "Campo magnético" ["Ímãs e linhas de campo", "Campo de fio retilíneo", "Campo de espira e solenoide"] ["https://www.youtube.com/watch?v=AFACIE-UH6A", "https://www.youtube.com/watch?v=aG8Hv6nXEBo", "https://www.youtube.com/watch?v=JnvcANPacBg"]
        , Part "Força magnética" ["Força sobre carga em movimento", "Trajetórias no campo uniforme", "Força sobre condutor", "Força entre fios paralelos"] ["https://www.youtube.com/watch?v=N0Hhmj4s5-k", "https://www.youtube.com/watch?v=qWi11HXP9ow", "https://www.youtube.com/watch?v=EXgpvnJjUaI"]
        , Part "Indução" ["Fluxo magnético", "Lei de Faraday", "Lei de Lenz", "Transformadores"] ["https://www.youtube.com/watch?v=PlD0OTDrc8c", "https://www.youtube.com/watch?v=VKayc7OGKhU", "https://www.youtube.com/watch?v=dv3Ili8mBvs"]
        ]
      )
    , ( "ondas-optica"
      , [ Part "O que é onda" ["Tipos de ondas", "v = λf", "Reflexão e refração de ondas", "Ondas em cordas"] ["https://www.youtube.com/watch?v=nl7lKCY5Ed4", "https://www.youtube.com/watch?v=YOP1E9kL6sI", "https://www.youtube.com/watch?v=rO9fl6kMzJY"]
        , Part "Interferência e ressonância" ["Interferência construtiva e destrutiva", "Ondas estacionárias", "Difração", "Ressonância em exemplos"] ["https://www.youtube.com/watch?v=30T0C11fCKw", "https://www.youtube.com/watch?v=ijUp4RQXvhQ", "https://www.youtube.com/watch?v=QhXWKQ_wN_g"]
        , Part "Som" ["Qualidades do som", "Intensidade e nível sonoro", "Tubos sonoros", "Efeito Doppler"] ["https://www.youtube.com/watch?v=Nlxs8r4xvpk", "https://www.youtube.com/watch?v=TMDHjcSNpcU", "https://www.youtube.com/watch?v=U6pEarIMtIk"]
        ]
      )
    , ( "optica"
      , [ Part "Reflexão e espelho plano" ["Propagação retilínea e sombras", "Leis da reflexão", "Imagem em espelho plano", "Associação e rotação de espelhos"] ["https://www.youtube.com/watch?v=G_-E_E9i6Ms", "https://www.youtube.com/watch?v=wsg053y7rpQ", "https://www.youtube.com/watch?v=0-TbKgjAGig"]
        , Part "Espelhos esféricos" ["Raios notáveis", "Construir a imagem no espelho", "Equação de Gauss", "Aumento linear"] ["https://www.youtube.com/watch?v=q3bgLFmW4Rs", "https://www.youtube.com/watch?v=csItKb-LdGw", "https://www.youtube.com/watch?v=dzOy3ypU6K0"]
        , Part "Refração" ["Índice de refração", "Lei de Snell", "Ângulo limite e reflexão total", "Dioptro plano e profundidade aparente"] ["https://www.youtube.com/watch?v=A2-h8I87RQs", "https://www.youtube.com/watch?v=gvUfJXHybIY"]
        , Part "Lentes e o olho" ["Lentes convergentes e divergentes", "Construir a imagem na lente", "Vergência e grau da lente", "Olho humano e defeitos da visão"] ["https://www.youtube.com/watch?v=sJTrdArAeKY", "https://www.youtube.com/watch?v=8i_GgkLJ2IQ", "https://www.youtube.com/watch?v=_O7mg70DWHU"]
        ]
      )
    , ( "fisica-moderna"
      , [ Part "Luz e tempo" ["Energia do fóton (E = hf)", "Efeito fotoelétrico", "Dualidade onda-partícula", "Relatividade restrita: dilatação do tempo"] ["https://www.youtube.com/watch?v=iSD_m4sXrf4", "https://www.youtube.com/watch?v=8LN0aBHC5ic", "https://www.youtube.com/watch?v=WEplnNdpoec"]
        ]
      )
    , ( "misturas"
      , [ Part "Matéria e separação" ["Substâncias simples e compostas", "Misturas homogêneas e heterogêneas", "Separação de misturas", "Estados físicos e gráficos de mudança"] ["https://www.youtube.com/watch?v=fWPCiELhQuw", "https://www.youtube.com/watch?v=B7z6vU8qYtA"]
        ]
      )
    , ( "atomos-ligacoes"
      , [ Part "Modelos atômicos" ["Dalton, Thomson, Rutherford e Bohr", "Número atômico, massa, isótopos", "Distribuição de Linus Pauling", "Íons e números quânticos"] ["https://www.youtube.com/watch?v=Xms9TlrWOaQ", "https://www.youtube.com/watch?v=Cdd3IfQtz-Q", "https://www.youtube.com/watch?v=k71R4QYXXIY"]
        , Part "Tabela periódica" ["Organização em famílias e períodos", "Raio atômico", "Energia de ionização", "Eletronegatividade e afinidade"] ["https://www.youtube.com/watch?v=OMOmYEhRsj8", "https://www.youtube.com/watch?v=4jH71CJy9ok", "https://www.youtube.com/watch?v=0LCDNInYLOw"]
        , Part "Ligações" ["Ligação iônica", "Ligação covalente e fórmulas de Lewis", "Ligação metálica", "Geometria pela VSEPR"] ["https://www.youtube.com/watch?v=-VeUJFAxvzw", "https://www.youtube.com/watch?v=P6dO7DtnPeI"]
        , Part "Forças entre moléculas" ["Polaridade de ligações e moléculas", "Dipolo induzido, dipolo-dipolo e ligação de hidrogênio", "Ponto de ebulição e solubilidade"] ["https://www.youtube.com/watch?v=b2mFXl6ZKbw", "https://www.youtube.com/watch?v=51MC34eXJDY"]
        ]
      )
    , ( "acidos-bases"
      , [ Part "Funções inorgânicas" ["Ácidos: nomenclatura e força", "Bases: nomenclatura e força", "Sais e neutralização", "Óxidos e chuva ácida"] ["https://www.youtube.com/watch?v=OabkT7irjEc", "https://www.youtube.com/watch?v=_cc4pXGgQlY"]
        , Part "Reações" ["Síntese, decomposição, simples e dupla troca", "Condições de ocorrência", "Balanceamento por tentativas"] ["https://www.youtube.com/watch?v=l_Wk4TfXh_w", "https://www.youtube.com/watch?v=3ZpPHliB43s", "https://www.youtube.com/watch?v=z959zZSDb6Q"]
        ]
      )
    , ( "estequiometria"
      , [ Part "Mol e fórmulas" ["Massa atômica e molecular", "Mol e constante de Avogadro", "Fórmulas mínima, molecular e centesimal"] ["https://www.youtube.com/watch?v=ItlufQkF8t4"]
        , Part "Cálculo da reação" ["Proporção pela equação", "Reagente limitante e em excesso", "Pureza", "Rendimento", "Reações sucessivas"] ["https://www.youtube.com/watch?v=cQUfUtHpuos", "https://www.youtube.com/watch?v=W6_yFulL4cs", "https://www.youtube.com/watch?v=DaERYSAAxY4"]
        , Part "Gases" ["Volume molar", "Misturas gasosas e pressão parcial", "Densidade de gases", "Difusão e efusão"] ["https://www.youtube.com/watch?v=Q0ngvab3Mns", "https://www.youtube.com/watch?v=yovEdhfhUBM", "https://www.youtube.com/watch?v=weOsXGQ4Mew"]
        ]
      )
    , ( "solucoes-equilibrio"
      , [ Part "Concentração e diluição" ["Solubilidade e curvas", "Concentração comum e molaridade", "Título e ppm", "Diluição e mistura de soluções", "Titulação"] ["https://www.youtube.com/watch?v=KtiEiMBpso8", "https://www.youtube.com/watch?v=cca8T6ynRfo"]
        , Part "Propriedades coligativas" ["Pressão de vapor e tonoscopia", "Ebulioscopia", "Crioscopia", "Osmose e pressão osmótica"] ["https://www.youtube.com/watch?v=kV8rOKjkN68"]
        ]
      )
    , ( "termoquimica"
      , [ Part "Calor das reações" ["Reações endo e exotérmicas", "Entalpia de formação e combustão", "Lei de Hess", "Energia de ligação"] ["https://www.youtube.com/watch?v=WKnT2xCb5E0"]
        ]
      )
    , ( "cinetica-equilibrio"
      , [ Part "Velocidade" ["Velocidade média de reação", "Teoria das colisões e energia de ativação", "Fatores que alteram a velocidade", "Lei de velocidade e ordem"] ["https://www.youtube.com/watch?v=rRew5773YBQ", "https://www.youtube.com/watch?v=Bwp0tSkMTGU"]
        , Part "Equilíbrio" ["Kc e Kp", "Grau de equilíbrio", "Princípio de Le Chatelier", "Equilíbrios heterogêneos"] ["https://www.youtube.com/watch?v=GXZJYiSyGVs"]
        , Part "pH" ["Ka, Kb e grau de ionização", "Produto iônico da água", "pH e pOH", "Hidrólise salina", "Solução tampão"] ["https://www.youtube.com/watch?v=G1HiaOENiwU", "https://www.youtube.com/watch?v=b2yj2Dsg9oc"]
        , Part "Produto de solubilidade" ["Kps", "Previsão de precipitação", "Efeito do íon comum"] ["https://www.youtube.com/watch?v=yCzJ1Vyy4Ho"]
        ]
      )
    , ( "eletroquimica"
      , [ Part "Oxirredução" ["Número de oxidação", "Agente oxidante e redutor", "Balanceamento redox"] ["https://www.youtube.com/watch?v=CHFwnaBHt04", "https://www.youtube.com/watch?v=1G1tt4ku50I", "https://www.youtube.com/watch?v=RCBBXuCh72c"]
        , Part "Pilhas" ["Potenciais de redução", "Montagem da pilha e ddp", "Pilhas comerciais", "Corrosão e metal de sacrifício"] ["https://www.youtube.com/watch?v=NWNGffHc_XU", "https://www.youtube.com/watch?v=z5GziuQoUxk"]
        , Part "Eletrólise" ["Eletrólise ígnea", "Eletrólise aquosa e prioridade de descarga", "Leis de Faraday", "Galvanoplastia"] ["https://www.youtube.com/watch?v=vMKDG8yZ9HM", "https://www.youtube.com/watch?v=DAXJR5HuCyQ"]
        ]
      )
    , ( "radioatividade"
      , [ Part "Núcleo e radiação" ["Emissões alfa, beta e gama", "Leis da desintegração", "Meia-vida", "Fissão e fusão"] ["https://www.youtube.com/watch?v=Qru1Cy8y23U", "https://www.youtube.com/watch?v=0lZtt0D-UNs", "https://www.youtube.com/watch?v=Z87ehtkggq4"]
        ]
      )
    , ( "quimica-organica"
      , [ Part "Cadeias de carbono" ["Postulados de Kekulé", "Classificação de carbonos", "Classificação de cadeias", "Hibridização sp, sp² e sp³"] []
        , Part "Funções orgânicas" ["Hidrocarbonetos", "Álcoois, fenóis e éteres", "Aldeídos e cetonas", "Ácidos carboxílicos e ésteres", "Aminas e amidas"] ["https://www.youtube.com/watch?v=97H9LuCX-pQ", "https://www.youtube.com/watch?v=udm_Lf3z6L0"]
        , Part "Isomeria plana" ["Isomeria de cadeia e posição", "Isomeria de função", "Metameria e tautomeria"] ["https://www.youtube.com/watch?v=Cgj7cu0zevo", "https://www.youtube.com/watch?v=ayx-BhFZY0g", "https://www.youtube.com/watch?v=sCYZPJIWmUI"]
        , Part "Isomeria espacial" ["Isomeria cis-trans", "Carbono quiral", "Atividade óptica e mistura racêmica", "Número de isômeros ópticos"] ["https://www.youtube.com/watch?v=Vr6SPlO6mxA", "https://www.youtube.com/watch?v=sCYZPJIWmUI"]
        , Part "Reações orgânicas" ["Substituição em alcanos e aromáticos", "Adição e regra de Markovnikov", "Eliminação", "Dirigência orto, meta e para"] ["https://www.youtube.com/watch?v=HQYL2wQFj7Y"]
        , Part "Oxidação e polímeros" ["Oxidação de álcoois", "Esterificação e saponificação", "Polímeros de adição", "Polímeros de condensação"] ["https://www.youtube.com/watch?v=OxQ32K84jEM", "https://www.youtube.com/watch?v=Z3YrQ9v9sjg"]
        ]
      )
    , ( "quimica-ambiental"
      , [ Part "Ar e combustíveis" ["Efeito estufa e camada de ozônio", "Combustíveis e biocombustíveis", "Chuva ácida"] ["https://www.youtube.com/watch?v=3JkA6sDBXo0", "https://www.youtube.com/watch?v=X-XSPkx_kKM"]
        , Part "Água e lixo" ["Tratamento de água", "Tratamento de esgoto", "Reciclagem e plástico"] []
        ]
      )
    , ( "celulas"
      , [ Part "A célula" ["Membrana plasmática e transportes", "Organelas e funções", "Célula animal e vegetal", "Procariontes e eucariontes"] ["https://www.youtube.com/watch?v=stbfESp7_vA", "https://www.youtube.com/watch?v=ZBlgi1hHO0E"]
        , Part "Energia da célula" ["Glicólise, Krebs e cadeia respiratória", "Fermentação", "Fase clara e fase escura", "Fatores limitantes"] ["https://www.youtube.com/watch?v=eIE8qLt5wMA", "https://www.youtube.com/watch?v=YU6J44Gxbc0", "https://www.youtube.com/watch?v=SnvqbElStTA"]
        , Part "Divisão celular" ["Ciclo celular", "Fases da mitose", "Fases da meiose e variabilidade"] ["https://www.youtube.com/watch?v=zvr7O5tqNiY", "https://www.youtube.com/watch?v=duMNwv1atjk", "https://www.youtube.com/watch?v=oFdqrPcGx9Y"]
        ]
      )
    , ( "dna-biotecnologia"
      , [ Part "DNA e proteína" ["Estrutura do DNA e duplicação", "Transcrição", "Tradução e código genético", "Mutações"] ["https://www.youtube.com/watch?v=zI0eppS8QH0", "https://www.youtube.com/watch?v=gY5_EWmrYGU", "https://www.youtube.com/watch?v=SH45DG5jfu0"]
        , Part "Biotecnologia" ["Transgênicos", "Clonagem e células-tronco", "Teste de DNA", "Edição genética"] []
        ]
      )
    , ( "genetica"
      , [ Part "Primeira lei de Mendel" ["Dominância e recessividade", "Cruzamentos monoíbridos", "Heredogramas", "Probabilidade em genética"] ["https://www.youtube.com/watch?v=2rqEmRrtkYc", "https://www.youtube.com/watch?v=4c3bEWWvA9c", "https://www.youtube.com/watch?v=RAoelAQZgaw"]
        , Part "Segunda lei e grupos sanguíneos" ["Segregação independente", "Ligação gênica e permutação", "Sistemas ABO e Rh", "Herança ligada ao sexo"] ["https://www.youtube.com/watch?v=Uxhn0R3IRNg", "https://www.youtube.com/watch?v=CWmKujLaNKo"]
        ]
      )
    , ( "evolucao"
      , [ Part "Como as espécies mudam" ["Lamarck e Darwin", "Teoria sintética", "Especiação", "Evidências da evolução"] ["https://www.youtube.com/watch?v=QtHHQNeYU10", "https://www.youtube.com/watch?v=Uodc0C4jFQs", "https://www.youtube.com/watch?v=tShgMaX2W1U"]
        ]
      )
    , ( "seres-vivos"
      , [ Part "Classificação" ["Nome científico", "Cinco reinos e três domínios", "Árvore filogenética"] []
        , Part "Animais" ["Invertebrados", "Vertebrados", "Características evolutivas dos grupos"] ["https://www.youtube.com/watch?v=rLRAZ1Mzqsg", "https://www.youtube.com/watch?v=cpk10WH36O4", "https://www.youtube.com/watch?v=Sut_AEzvT40"]
        ]
      )
    , ( "plantas"
      , [ Part "Do musgo à flor" ["Grupos vegetais", "Tecidos e órgãos", "Fisiologia vegetal e hormônios"] ["https://www.youtube.com/watch?v=nLRy7t8T0W4"]
        ]
      )
    , ( "corpo-saude"
      , [ Part "Sistemas do corpo" ["Digestão", "Respiração e circulação", "Excreção", "Sistema nervoso e hormônios", "Imunidade"] ["https://www.youtube.com/watch?v=c7sAhT9oSis", "https://www.youtube.com/watch?v=0fPazt-B994", "https://www.youtube.com/watch?v=_prsDDg_cJM"]
        ]
      )
    , ( "doencas"
      , [ Part "Causadores" ["Vírus e ciclos", "Bactérias e antibióticos", "Protozooses e verminoses", "Vacinas e saneamento"] ["https://www.youtube.com/watch?v=55BCWNAVuFw", "https://www.youtube.com/watch?v=FjqksBI0Ic0", "https://www.youtube.com/watch?v=WBeFrlvRVYU"]
        , Part "Prevenção" ["Soro e vacina", "Infecções sexualmente transmissíveis", "Dengue, zika e chikungunya"] []
        ]
      )
    , ( "ecologia"
      , [ Part "Cadeias e ciclos" ["Cadeias, teias e pirâmides", "Ciclos biogeoquímicos", "Relações ecológicas", "Sucessão e impactos ambientais"] ["https://www.youtube.com/watch?v=XvdePktAui8", "https://www.youtube.com/watch?v=9cOQZGRbJYI", "https://www.youtube.com/watch?v=RPvTbMyfpok"]
        , Part "Populações" ["Crescimento de populações", "Espécies invasoras"] []
        ]
      )
    , ( "impactos-ambientais"
      , [ Part "Poluição" ["Eutrofização", "Bioacumulação", "Ilha de calor"] []
        , Part "Clima" ["Efeito estufa natural e intensificado", "Acordos do clima"] []
        , Part "Conservação" ["Desmatamento e queimadas", "Unidades de conservação"] []
        ]
      )
    , ( "antiguidade-media"
      , [ Part "Grécia e Roma" ["Grécia: pólis e democracia ateniense", "Roma: república e império"] ["https://www.youtube.com/watch?v=kknzRZXCAh0", "https://www.youtube.com/watch?v=bpArabQHqA4"]
        , Part "Idade Média" ["Feudalismo", "Igreja e cruzadas", "Crise do século XIV"] ["https://www.youtube.com/watch?v=CTIs_RSPr84", "https://www.youtube.com/watch?v=CXDcbhOUorU", "https://www.youtube.com/watch?v=6dqmWqmdqJk"]
        , Part "Começo da Idade Moderna" ["Renascimento cultural", "Reformas protestante e católica", "Estados absolutistas e mercantilismo"] ["https://www.youtube.com/watch?v=fxqxH5A3Ok8", "https://www.youtube.com/watch?v=4eHP0WBvU_4", "https://www.youtube.com/watch?v=w-2ajbUaaeA"]
        ]
      )
    , ( "revolucoes"
      , [ Part "Iluminismo e revoluções" ["Ideias iluministas", "Fases da Revolução Francesa", "Era napoleônica", "Revolução Industrial e movimento operário"] ["https://www.youtube.com/watch?v=1IChUwbKsOg", "https://www.youtube.com/watch?v=ppInSLfkRWo", "https://www.youtube.com/watch?v=t6nJNv-pNr8"]
        , Part "Independências na América" ["Independência dos Estados Unidos", "Revolução Haitiana", "Independências na América espanhola"] []
        ]
      )
    , ( "africa-indigenas"
      , [ Part "Antes da colonização" ["Reinos do Mali e do Congo", "Povos tupis e jês"] []
        , Part "Resistência" ["Quilombo dos Palmares", "Religiões de matriz africana", "Resistência indígena"] []
        , Part "Hoje" ["Demarcação de terras indígenas", "Lei 10.639 e cultura afro-brasileira"] []
        ]
      )
    , ( "brasil-colonia"
      , [ Part "Açúcar e escravidão" ["Capitanias e governo-geral", "Economia açucareira", "Escravidão e resistência", "Invasões holandesas"] ["https://www.youtube.com/watch?v=I8sRO8QlN4c", "https://www.youtube.com/watch?v=tHFfCDiV6Zg", "https://www.youtube.com/watch?v=ZP0koDY51hk"]
        , Part "Ouro e independência" ["Ciclo do ouro", "Inconfidência e Conjuração Baiana", "Vinda da família real e independência"] ["https://www.youtube.com/watch?v=V7QXlsZs1Po", "https://www.youtube.com/watch?v=SHl__q3qGIU", "https://www.youtube.com/watch?v=3zj6BDybg1I"]
        ]
      )
    , ( "brasil-imperio"
      , [ Part "Do Primeiro ao Segundo Reinado" ["Primeiro Reinado e regências", "Segundo Reinado e café", "Abolição e imigração"] ["https://www.youtube.com/watch?v=TzwFrYCd-6M", "https://www.youtube.com/watch?v=Nir4-ql0U6s", "https://www.youtube.com/watch?v=qqSRyVsbjXE"]
        , Part "Fim do Império" ["Guerra do Paraguai", "Lei de Terras", "Proclamação da República"] []
        ]
      )
    , ( "brasil-republica"
      , [ Part "Primeira República" ["Coronelismo e café com leite", "Canudos e Contestado", "Revolta da Vacina e da Chibata", "Tenentismo"] ["https://www.youtube.com/watch?v=FmGVa7W--mg", "https://www.youtube.com/watch?v=jQU6Ojetq8M", "https://www.youtube.com/watch?v=1olQ37UbFW4"]
        , Part "República de 1946 a 1964" ["Juscelino e Brasília", "Jango e as reformas de base"] []
        , Part "Nova República" ["Constituição de 1988 em vigor", "Plano Real"] []
        ]
      )
    , ( "era-vargas"
      , [ Part "O governo" ["Revolução de 1930", "Constituição de 1934", "Estado Novo", "CLT", "Segundo governo Vargas"] []
        ]
      )
    , ( "ditadura-militar"
      , [ Part "Do golpe à abertura" ["Golpe de 1964 e AI-5", "Milagre econômico", "Diretas Já e Constituição de 1988"] ["https://www.youtube.com/watch?v=0A8fvJKzhcc", "https://www.youtube.com/watch?v=0zgUvhGq7ZM", "https://www.youtube.com/watch?v=aUUXlXCTUvw"]
        , Part "Resistência" ["Movimento estudantil", "Música e censura", "Anistia"] []
        ]
      )
    , ( "mundo-contemporaneo"
      , [ Part "Imperialismo e Primeira Guerra" ["Neocolonialismo na África e na Ásia", "Causas e fases da Primeira Guerra", "Revolução Russa"] ["https://www.youtube.com/watch?v=hApq0SEfJOE", "https://www.youtube.com/watch?v=Xi8Vj7aDcvg"]
        , Part "Entre as guerras e a Segunda" ["Crise de 1929", "Fascismo e nazismo", "Segunda Guerra e Holocausto"] ["https://www.youtube.com/watch?v=q8Kg1exQzIU", "https://www.youtube.com/watch?v=Mzb-TIfKeW0", "https://www.youtube.com/watch?v=75eeykQFbdU"]
        , Part "Guerra Fria" ["Bipolaridade e corrida armamentista", "Descolonização da África e da Ásia", "Fim da URSS"] ["https://www.youtube.com/watch?v=eQ08AS5ZHQQ", "https://www.youtube.com/watch?v=qHYOoGNAQpo", "https://www.youtube.com/watch?v=Eq8snF_OMlY"]
        ]
      )
    , ( "cartografia-clima"
      , [ Part "Mapas e fusos" ["Coordenadas geográficas", "Escalas", "Projeções cartográficas", "Fusos horários"] ["https://www.youtube.com/watch?v=tR_rXa4BdpE", "https://www.youtube.com/watch?v=tEm3J3Ex1Kw"]
        ]
      )
    , ( "relevo-solo"
      , [ Part "Terra em movimento" ["Placas tectônicas", "Agentes do relevo", "Relevo brasileiro", "Solos e erosão"] ["https://www.youtube.com/watch?v=_iF37ZBwaOc", "https://www.youtube.com/watch?v=CYyB9PGgyIc", "https://www.youtube.com/watch?v=E9oeChbKvwI"]
        ]
      )
    , ( "clima-vegetacao"
      , [ Part "Clima e biomas" ["Fatores e elementos do clima", "Climas do Brasil", "Biomas brasileiros"] ["https://www.youtube.com/watch?v=D3YQ6zl3-2M", "https://www.youtube.com/watch?v=WYkUVasw-DY", "https://www.youtube.com/watch?v=c5a8yPpmyVA"]
        ]
      )
    , ( "agua-energia"
      , [ Part "Rios e água" ["Bacias hidrográficas brasileiras", "Crise hídrica", "Desmatamento e conferências ambientais"] ["https://www.youtube.com/watch?v=yOmrH7fswdc", "https://www.youtube.com/watch?v=dXTo4rw-oro"]
        , Part "Energia e transporte" ["Matriz energética", "Fontes renováveis", "Modais de transporte no Brasil"] ["https://www.youtube.com/watch?v=bdgYTLW4ec4", "https://www.youtube.com/watch?v=GR1yxFP2c-w"]
        ]
      )
    , ( "populacao"
      , [ Part "População" ["Natalidade e mortalidade", "Transição demográfica", "Envelhecimento da população"] []
        , Part "Migrações" ["Migração interna no Brasil", "Refugiados", "Xenofobia"] ["https://www.youtube.com/watch?v=XfjPDQRZ8v4", "https://www.youtube.com/watch?v=vDcdpifQf2o", "https://www.youtube.com/watch?v=nMi6d5Uu6Fs"]
        ]
      )
    , ( "urbanizacao"
      , [ Part "Cidades" ["Êxodo rural", "Metrópoles e rede urbana", "Segregação e moradia", "Mobilidade urbana"] []
        ]
      )
    , ( "campo-ambiente"
      , [ Part "Campo e indústria" ["Industrialização brasileira", "Agronegócio e questão agrária"] ["https://www.youtube.com/watch?v=PYywveYf3DI", "https://www.youtube.com/watch?v=5BDDygVfc98", "https://www.youtube.com/watch?v=e4ABcrUWy3E"]
        , Part "Terra" ["Estrutura fundiária", "Agricultura familiar", "Uso de agrotóxicos"] []
        ]
      )
    , ( "globalizacao"
      , [ Part "Mundo ligado" ["Globalização e blocos econômicos", "Conflitos atuais", "Brasil no mundo"] ["https://www.youtube.com/watch?v=h5WjNMGztvE", "https://www.youtube.com/watch?v=Uhgh6cAOhCg", "https://www.youtube.com/watch?v=tFGlxXZSTqY"]
        ]
      )
    , ( "filosofia-antiga"
      , [ Part "Gregos" ["Pré-socráticos", "Sócrates e os sofistas", "Platão e o mundo das ideias", "Aristóteles e a lógica"] ["https://www.youtube.com/watch?v=i3zVNLz3rFE", "https://www.youtube.com/watch?v=-R2nayquhJo", "https://www.youtube.com/watch?v=MgGz6YCc72U"]
        ]
      )
    , ( "filosofia-moderna"
      , [ Part "Conhecimento" ["Descartes e o racionalismo", "Locke, Hume e o empirismo", "Kant e o conhecimento"] []
        , Part "Contra a tradição" ["Nietzsche", "Existencialismo de Sartre", "Escola de Frankfurt"] []
        ]
      )
    , ( "filosofia-etica-politica"
      , [ Part "Ética e poder" ["Ética de Aristóteles e Kant", "Contratualistas: Hobbes, Locke e Rousseau", "Maquiavel"] ["https://www.youtube.com/watch?v=0F8H9QgrYcI", "https://www.youtube.com/watch?v=Q7r97TvjW-I", "https://www.youtube.com/watch?v=_Rk7yRwrpQA"]
        ]
      )
    , ( "sociologia-classica"
      , [ Part "Os três clássicos" ["Fato social", "Ação social e tipos de dominação", "Classes e mais-valia"] ["https://www.youtube.com/watch?v=2zwXhDCuJgs", "https://www.youtube.com/watch?v=rIDG6g1spSE", "https://www.youtube.com/watch?v=o4WmwI8QkU4"]
        ]
      )
    , ( "sociologia-cultura-trabalho"
      , [ Part "Cultura" ["Etnocentrismo e relativismo", "Indústria cultural", "Cultura popular e erudita"] []
        , Part "Identidade" ["Gênero", "Raça e etnia"] []
        ]
      )
    , ( "trabalho-desigualdade"
      , [ Part "Trabalho" ["Taylorismo e fordismo", "Toyotismo", "Trabalho por aplicativo"] []
        , Part "Desigualdade" ["Estratificação social", "Índice de Gini e renda"] []
        ]
      )
    , ( "cidadania-direitos"
      , [ Part "Direitos e movimentos" ["Direitos civis, políticos e sociais", "Movimentos sociais", "Desigualdade e racismo estrutural"] ["https://www.youtube.com/watch?v=KMaT5UY3qC4", "https://www.youtube.com/watch?v=nu505BvywsU", "https://www.youtube.com/watch?v=j4P8NyPRuQ4"]
        , Part "Estado" ["Três poderes", "Democracia representativa e direta"] []
        ]
      )
    , ( "gramatica"
      , [ Part "Classes de palavras" ["Substantivo, adjetivo e advérbio", "Pronomes", "Verbos: tempos e modos", "Preposição e conjunção"] ["https://www.youtube.com/watch?v=2tMS1O3xn24", "https://www.youtube.com/watch?v=rLDssOIZyMQ"]
        , Part "Termos da oração" ["Sujeito e predicado", "Objetos e complementos", "Adjunto adnominal e complemento nominal", "Aposto e vocativo"] ["https://www.youtube.com/watch?v=mzp3GMvN3I8", "https://www.youtube.com/watch?v=3uH39VAnAv8", "https://www.youtube.com/watch?v=Bx-cL6hkO9U"]
        , Part "Período composto" ["Orações coordenadas", "Orações subordinadas substantivas", "Orações subordinadas adjetivas", "Orações subordinadas adverbiais", "Valor semântico dos conectivos"] ["https://www.youtube.com/watch?v=QYP0G1sBOz8", "https://www.youtube.com/watch?v=UbrR7An5ZfY", "https://www.youtube.com/watch?v=tCoaqWAaOKk"]
        , Part "Concordância" ["Sujeito composto e coletivo", "Verbos impessoais", "Concordância com \"se\"", "Concordância nominal"] ["https://www.youtube.com/watch?v=4ZJnTqTk4_Y", "https://www.youtube.com/watch?v=iZ7Ryffdoc0"]
        , Part "Regência e crase" ["Regência verbal", "Regência nominal", "Crase obrigatória", "Crase facultativa e proibida"] ["https://www.youtube.com/watch?v=yUpRa62vcSI", "https://www.youtube.com/watch?v=aS-ZDEQTK5M"]
        , Part "Pontuação" ["Vírgula entre termos", "Vírgula entre orações", "Ponto e vírgula, dois-pontos e travessão"] ["https://www.youtube.com/watch?v=ODkVN0kRciE", "https://www.youtube.com/watch?v=9tdpcfdr244", "https://www.youtube.com/watch?v=HwMYC5pFJGo"]
        , Part "Pronomes" ["Próclise, mesóclise e ênclise", "Atrações para próclise", "Registro formal e informal"] ["https://www.youtube.com/watch?v=l_WxqVvmyGo", "https://www.youtube.com/watch?v=9zZI2oNZvv4"]
        ]
      )
    , ( "primeiro-programa"
      , [ Part "Algoritmos" ["Noção de algoritmo", "Fluxogramas", "A linguagem Python"] ["https://www.youtube.com/watch?v=MQMm7JuCJCc", "https://www.youtube.com/watch?v=d54piSlu4zs", "https://www.youtube.com/watch?v=sBZUFk243n4"]
        , Part "Expressões e variáveis" ["Operadores aritméticos", "Expressões lógicas", "Variáveis e atribuição"] ["https://www.youtube.com/watch?v=ecE0tLSDFQY", "https://www.youtube.com/watch?v=qRXno770Mfs", "https://www.youtube.com/watch?v=dFYaWTAemck"]
        , Part "Tipos de dados" ["Strings", "Listas e tuplas", "Tipos básicos do Python", "Biblioteca padrão"] ["https://www.youtube.com/watch?v=0u27gmeqJZU", "https://www.youtube.com/watch?v=jIvDyTz5xDk", "https://www.youtube.com/watch?v=M8B_fvO6SaA", "https://www.youtube.com/watch?v=7zZR8z3CcR4"]
        , Part "Programas e funções" ["Entrada e saída com print e input", "Definição de funções", "Documentação de código"] ["https://www.youtube.com/watch?v=BZ3O39957Oc", "https://www.youtube.com/watch?v=Dow-n6hqX-0", "https://www.youtube.com/watch?v=qCabcDN0LYI", "https://www.youtube.com/watch?v=Kn-ekrQxvb8"]
        , Part "Decisões" ["If e else", "If, elif e else encadeados"] ["https://www.youtube.com/watch?v=shoFjracm08", "https://www.youtube.com/watch?v=KsVwmmb_Dv8"]
        , Part "Repetições" ["Laço for", "Laço while", "Break, continue e pass"] ["https://www.youtube.com/watch?v=lBeAoYop1JE", "https://www.youtube.com/watch?v=1YaGMruipOk", "https://www.youtube.com/watch?v=UrPTIgsBiCU"]
        , Part "Listas e depuração" ["Listas multidimensionais", "Depuração de programas"] ["https://www.youtube.com/watch?v=KeefJErKf9I", "https://www.youtube.com/watch?v=RDC5Eu2PKU0"]
        ]
      )
    , ( "terminal-git"
      , [ Part "Primeiros passos" ["O que é o terminal", "Por que usar a linha de comando"] ["https://www.youtube.com/watch?v=VRR3V42EdSg", "https://www.youtube.com/watch?v=BKRi5K4Ouuo"]
        , Part "Arquivos e manual" ["Navegação no sistema de arquivos", "Leitura do manual com man", "Argumentos de comandos"] ["https://www.youtube.com/watch?v=uNcSM7-45fY", "https://www.youtube.com/watch?v=a6FwSg0hVnM"]
        , Part "Programas e editores" ["Instalação com APT, DPKG e Snap", "Edição com Vim e Nano"] ["https://www.youtube.com/watch?v=pV8Yeg9S44I", "https://www.youtube.com/watch?v=Oqui8e0OJ2w"]
        , Part "Permissões e fluxos" ["Usuários, grupos e permissões", "Redirecionamento de entrada e saída", "Pipes entre comandos"] ["https://www.youtube.com/watch?v=fs49n76pWv8", "https://www.youtube.com/watch?v=Ofg2WlrSLfs"]
        ]
      )
    , ( "matematica-de-base"
      , [ Part "Lógica e números" ["Noções de lógica", "Conjuntos numéricos", "Proporções, frações e porcentagem"] ["https://www.youtube.com/watch?v=kRbtTfM79Ls", "https://www.youtube.com/watch?v=ImCatYKG8UI", "https://www.youtube.com/watch?v=-AheSXxm_bE", "https://www.youtube.com/watch?v=qGdxJyaudHA", "https://www.youtube.com/watch?v=MYJS5dJR73s"]
        , Part "Potências e raízes" ["Potenciação", "Notação científica", "Radiciação"] ["https://www.youtube.com/watch?v=mKi8HsOyPbg", "https://www.youtube.com/watch?v=qS-Krjqmods", "https://www.youtube.com/watch?v=LOLTsguKiok"]
        , Part "Logaritmos" ["Propriedades dos logaritmos", "Gráficos de exponencial e logaritmo"] ["https://www.youtube.com/watch?v=EU6fKjdm-5E", "https://www.youtube.com/watch?v=kGvtBDCBwxY", "https://www.youtube.com/watch?v=5Ze5c0NBVLs"]
        , Part "Polinômios" ["Operações com polinômios", "Produtos notáveis e fatoração"] ["https://www.youtube.com/watch?v=7fjeWSdyi24", "https://www.youtube.com/watch?v=W_zgoj2redw", "https://www.youtube.com/watch?v=NJa8HzoJCWg"]
        , Part "Matrizes" ["Operações com matrizes", "Multiplicação de matrizes"] ["https://www.youtube.com/watch?v=Mtz6Cthhhoc", "https://www.youtube.com/watch?v=ypwf0woDlec"]
        , Part "Funções e inequações" ["Função do 1º grau", "Função do 2º grau", "Inequações produto e quociente"] ["https://www.youtube.com/watch?v=Vkxrhm_UcJU", "https://www.youtube.com/watch?v=s5NXtCqH_ds", "https://www.youtube.com/watch?v=2JyOb30cPvQ", "https://www.youtube.com/watch?v=xUjNbDSA1NE", "https://www.youtube.com/watch?v=MW7A08TirRY"]
        , Part "Trigonometria" ["Razões trigonométricas", "Ciclo trigonométrico", "Números complexos"] ["https://www.youtube.com/watch?v=mmh3MYmRAqc", "https://www.youtube.com/watch?v=igFX-ymOF3E", "https://www.youtube.com/watch?v=ZKP8evESWcM"]
        ]
      )
    , ( "como-computador-funciona"
      , [ Part "Bits e portas" ["Sistemas de numeração", "Portas lógicas"] ["https://www.youtube.com/watch?v=zqqYV3MUO2A", "https://www.youtube.com/watch?v=af5vKBsOAos", "https://www.youtube.com/watch?v=AKcVR09WhaA"]
        , Part "Álgebra booleana" ["Álgebra booleana", "Mapa de Karnaugh", "Simulação de circuitos"] ["https://www.youtube.com/watch?v=IUuPUhvCJHA", "https://www.youtube.com/watch?v=zSZryTGc6Fs", "https://www.youtube.com/watch?v=hyCTj4WxkFY"]
        , Part "Combinacionais" ["Circuitos combinacionais", "Multiplexadores e decodificadores"] ["https://www.youtube.com/watch?v=HFXlJJsAWWI", "https://www.youtube.com/watch?v=FQul0mts6QM"]
        , Part "Aritmética binária" ["Números com sinal", "Somadores e circuitos aritméticos"] ["https://www.youtube.com/watch?v=MyD2-GWd6kM", "https://www.youtube.com/watch?v=kPD7Aw1SrdY", "https://www.youtube.com/watch?v=42cCI3pQClM"]
        , Part "Armazenamento" ["Latches e flip-flops", "Registradores"] ["https://www.youtube.com/watch?v=EgfLscElTS8", "https://www.youtube.com/watch?v=qUTuU9c-ovg", "https://www.youtube.com/watch?v=NMHWe-7hbic"]
        , Part "Sequenciais" ["Máquinas de estado", "Contadores", "Memórias"] ["https://www.youtube.com/watch?v=uGRKEoTOinI", "https://www.youtube.com/watch?v=StJ6GImXPDQ", "https://www.youtube.com/watch?v=vptxbsQtCmU", "https://www.youtube.com/watch?v=-h5VpPw71PE", "https://www.youtube.com/watch?v=5uAfTCp5vjs"]
        ]
      )
    , ( "desenho-de-programas"
      , [ Part "Tuplas e listas" ["Tuplas", "Listas e seus métodos", "Listas compostas"] ["https://www.youtube.com/watch?v=0LB3FSfjvao", "https://www.youtube.com/watch?v=N1hTsbW50eM", "https://www.youtube.com/watch?v=YV_JQmZNFsk"]
        , Part "Dicionários" ["Dicionários", "Listas de dicionários"] ["https://www.youtube.com/watch?v=ZWj8o692qGY"]
        , Part "Funções" ["Parâmetros e retorno", "Escopo de variáveis", "Docstrings"] ["https://www.youtube.com/watch?v=ezfr9d7wd_k", "https://www.youtube.com/watch?v=etjJ_4Eqrk8"]
        , Part "Módulos e erros" ["Módulos e pacotes", "Tratamento de exceções"] ["https://www.youtube.com/watch?v=s3r8_Aug4y8", "https://www.youtube.com/watch?v=xz2B3bfNjEk"]
        ]
      )
    , ( "matematica-discreta"
      , [ Part "Lógica" ["Lógica proposicional", "Equivalências lógicas", "Lógica de predicados"] ["https://www.youtube.com/watch?v=ib3F1c2oKpA", "https://www.youtube.com/watch?v=THieoMyTrLs", "https://www.youtube.com/watch?v=a_PDPUmCZSI", "https://www.youtube.com/watch?v=JVdRaJ5__tc"]
        , Part "Provas e indução" ["Técnicas de prova", "Prova por contradição", "Indução matemática"] ["https://www.youtube.com/watch?v=1jAOBgL6lbg", "https://www.youtube.com/watch?v=47txTvB4x9o", "https://www.youtube.com/watch?v=C3Qyl25a1h8"]
        , Part "Relações e funções" ["Conjuntos e relações", "Fecho de relações", "Funções e permutações"] ["https://www.youtube.com/watch?v=gcgyBrlH2Cc", "https://www.youtube.com/watch?v=vWskxT8JcQ8", "https://www.youtube.com/watch?v=W5zo2DM8XGs"]
        , Part "Contagem" ["Sequências", "Princípios de contagem"] ["https://www.youtube.com/watch?v=0YemTlFxvsU"]
        , Part "Grafos" ["Vértices e arestas", "Caminhos e circuitos", "Isomorfismo de grafos"] ["https://www.youtube.com/watch?v=Uu6zgVOAPuM", "https://www.youtube.com/watch?v=n9GvKxn45gU", "https://www.youtube.com/watch?v=QWZqVfHxgO0"]
        ]
      )
    , ( "calculo"
      , [ Part "Funções e limites" ["Funções e gráficos", "Conceito de limite", "Cálculo de limites"] ["https://www.youtube.com/watch?v=Utj5xUmUEvk", "https://www.youtube.com/watch?v=msu-IxpSZG0", "https://www.youtube.com/watch?v=h8mn9FJUrZg", "https://www.youtube.com/watch?v=v8cG4IgCOMI"]
        , Part "Derivada" ["Definição de derivada", "Reta tangente", "Regras de derivação"] ["https://www.youtube.com/watch?v=qTc8dgd0Otk", "https://www.youtube.com/watch?v=SUUBdMvkei0", "https://www.youtube.com/watch?v=6LRuQCqIYls", "https://www.youtube.com/watch?v=4bP2E-4X6z8"]
        , Part "Mais derivadas" ["Taxa de variação", "Derivadas de ordem superior", "Regra da cadeia", "Regra de L'Hôpital"] ["https://www.youtube.com/watch?v=I_QQTHgddYc", "https://www.youtube.com/watch?v=In865MbZw-0", "https://www.youtube.com/watch?v=QKofygxAZuk", "https://www.youtube.com/watch?v=HM-2zOZJZYM"]
        , Part "Gráficos e otimização" ["Crescimento de funções", "Máximos e mínimos", "Concavidade", "Polinômio de Taylor"] ["https://www.youtube.com/watch?v=w0kBLUcjg-M", "https://www.youtube.com/watch?v=57KmW0Gne9s", "https://www.youtube.com/watch?v=-ETX6lmX7E4", "https://www.youtube.com/watch?v=qMFd7lT00Ko", "https://www.youtube.com/watch?v=rYLIouXKYZk"]
        , Part "Integral" ["Primitivas", "Teorema Fundamental do Cálculo", "Área sob a curva"] ["https://www.youtube.com/watch?v=5QdPUXwKbLo", "https://www.youtube.com/watch?v=pJpUMUJlLpk", "https://www.youtube.com/watch?v=xfVyZXD_hyg"]
        , Part "Técnicas de integração" ["Substituição e integração por partes", "Aplicações da integral definida", "Integrais impróprias"] ["https://www.youtube.com/watch?v=gwd8FmP2gOc", "https://www.youtube.com/watch?v=y5Lmgs9_H4A", "https://www.youtube.com/watch?v=_C9H1Y8y_UY", "https://www.youtube.com/watch?v=v9ypbwVMt-k"]
        ]
      )
    , ( "paginas-web"
      , [ Part "Internet e HTML" ["Como a internet funciona", "Domínio e hospedagem", "Primeiro documento HTML"] ["https://www.youtube.com/watch?v=nlO5hySqJFA", "https://www.youtube.com/watch?v=RFHSt1PCy0k", "https://www.youtube.com/watch?v=B4FU3NFRTDw", "https://www.youtube.com/watch?v=UForX7ehChM", "https://www.youtube.com/watch?v=E6CdIawPTh0", "https://www.youtube.com/watch?v=f6NTJdtEFOc"]
        , Part "Conteúdo semântico" ["Imagens com texto alternativo", "Títulos e semântica", "Listas e links"] ["https://www.youtube.com/watch?v=CwOmEetWMnU", "https://www.youtube.com/watch?v=aiOEBhozEOg", "https://www.youtube.com/watch?v=HaSgt1hK2Fs", "https://www.youtube.com/watch?v=T-d_hsO3hUI", "https://www.youtube.com/watch?v=JlE0pzESf5g", "https://www.youtube.com/watch?v=LeOVXQDsAIY", "https://www.youtube.com/watch?v=LeLnlT-ZKw8", "https://www.youtube.com/watch?v=cAgkwPWE4hU"]
        , Part "Primeiros estilos" ["Formas de aplicar CSS", "Cores no CSS", "Tipografia e Google Fonts"] ["https://www.youtube.com/watch?v=byqhpuVpvEI", "https://www.youtube.com/watch?v=fzyab4P2pn8", "https://www.youtube.com/watch?v=-i1JVMspDJQ", "https://www.youtube.com/watch?v=uKjKnztS3cY", "https://www.youtube.com/watch?v=dMp1UFD8_lE", "https://www.youtube.com/watch?v=NGfPXJGiNH8", "https://www.youtube.com/watch?v=FLuQonci9wU"]
        , Part "Modelo de caixas" ["Seletores id e class", "Pseudo-classes", "Modelo de caixas", "Tags de agrupamento"] ["https://www.youtube.com/watch?v=zXfTjPrMC_0", "https://www.youtube.com/watch?v=WPtRX4n0UJs", "https://www.youtube.com/watch?v=3ZFYXkzXhqE", "https://www.youtube.com/watch?v=rXF1okX0v9E", "https://www.youtube.com/watch?v=-CPoDvZLQ6k", "https://www.youtube.com/watch?v=JPMm-jyKOaM"]
        , Part "Primeiro site" ["Variáveis CSS", "Primeiro layout responsivo", "Publicação no GitHub Pages"] ["https://www.youtube.com/watch?v=3S5ts5bzvzM", "https://www.youtube.com/watch?v=WcGPSeuJDJ0", "https://www.youtube.com/watch?v=rAdHLNBTCgs", "https://www.youtube.com/watch?v=P0Hvrf8T3zo", "https://www.youtube.com/watch?v=_jI3782DGDc"]
        , Part "Tabelas e formulários" ["Tabelas de dados", "Formulários acessíveis com label", "Campos de texto e de escolha"] ["https://www.youtube.com/watch?v=lIiZu-94PBk", "https://www.youtube.com/watch?v=Wa1Ji2t2gmc", "https://www.youtube.com/watch?v=MqdSffM1HZc", "https://www.youtube.com/watch?v=SinNyasc-zU", "https://www.youtube.com/watch?v=iGDHFa4znHE"]
        , Part "Mobile first" ["Media queries", "Mobile first e breakpoints", "Menu responsivo"] ["https://www.youtube.com/watch?v=9rY8V2rvP2o", "https://www.youtube.com/watch?v=q6SZKTHUQiw", "https://www.youtube.com/watch?v=wU80w4xbNxQ", "https://www.youtube.com/watch?v=S8YXMqDsbhA", "https://www.youtube.com/watch?v=Zp3fnf99kTg"]
        , Part "Flexbox" ["Eixos do Flexbox", "Alinhamento com Flexbox"] ["https://www.youtube.com/watch?v=YeGn9nGies0", "https://www.youtube.com/watch?v=qtGI16QcV1U", "https://www.youtube.com/watch?v=KKdr1KZeFqk"]
        ]
      )
    , ( "estruturas-dados"
      , [ Part "Listas" ["Lista linear sequencial", "Lista ligada estática e dinâmica", "Lista circular com nó cabeça"] ["https://www.youtube.com/watch?v=y0B-vQI6Tiw", "https://www.youtube.com/watch?v=x2DwllnUZDg", "https://www.youtube.com/watch?v=g_nbG7L5ou0", "https://www.youtube.com/watch?v=iBoWPFDQC_I", "https://www.youtube.com/watch?v=bUAPkUGEPSE", "https://www.youtube.com/watch?v=C6WOW0L1XO4", "https://www.youtube.com/watch?v=bxwIm3F6aaQ"]
        , Part "Pilhas e filas" ["Pilha estática e dinâmica", "Fila e deque", "Duas pilhas num vetor", "Matriz esparsa"] ["https://www.youtube.com/watch?v=ruOzUIA4rbs", "https://www.youtube.com/watch?v=iphqkUNXxek", "https://www.youtube.com/watch?v=LawD4fYlEVo", "https://www.youtube.com/watch?v=rIzGHX6ai70", "https://www.youtube.com/watch?v=tdRx2UeXBK4", "https://www.youtube.com/watch?v=YVvSYat-eqE", "https://www.youtube.com/watch?v=C_ePgrEbLs0"]
        , Part "Árvores de busca" ["Conceitos de árvores", "Árvore binária de pesquisa", "Busca, inserção e remoção em árvores"] ["https://www.youtube.com/watch?v=eiMMtyRBYCE", "https://www.youtube.com/watch?v=7IKXYhqipK8", "https://www.youtube.com/watch?v=O4AqgoO42pc", "https://www.youtube.com/watch?v=3koM42vL6js"]
        , Part "Árvores avançadas" ["Árvores N-árias", "Tries", "Árvores AVL e balanceamento"] ["https://www.youtube.com/watch?v=cbOtqNKNZHw", "https://www.youtube.com/watch?v=zNNKeMHIq14", "https://www.youtube.com/watch?v=YkF76cOgtMQ", "https://www.youtube.com/watch?v=2tXA9-0z4iI"]
        , Part "Grafos" ["Representação de grafos", "Busca em profundidade e em largura", "Algoritmo de Dijkstra"] ["https://www.youtube.com/watch?v=MC0u4f334mI", "https://www.youtube.com/watch?v=9m8wDGYWlXA", "https://www.youtube.com/watch?v=1bNHNG0s7ug", "https://www.youtube.com/watch?v=doH9o1sO-Cw", "https://www.youtube.com/watch?v=RNJxSV3BmcI", "https://www.youtube.com/watch?v=ovkITlgyJ2s"]
        ]
      )
    , ( "orientacao-a-objetos"
      , [ Part "Paradigma OO" ["Paradigmas de programação", "Java e ferramentas de desenvolvimento"] ["https://www.youtube.com/watch?v=IldU6EJ-CVk", "https://www.youtube.com/watch?v=9czhqT7OyUs", "https://www.youtube.com/watch?v=Cd7yxV_wqHs"]
        , Part "Classes e objetos" ["Classes, atributos e métodos", "Encapsulamento e ocultação de informação"] ["https://www.youtube.com/watch?v=GHLFEhdk7Ys", "https://www.youtube.com/watch?v=fzdLzuD7RAg"]
        , Part "Herança e interfaces" ["Herança e polimorfismo", "Interfaces e classes abstratas", "Classes e métodos genéricos"] ["https://www.youtube.com/watch?v=cmxIBX44Uws", "https://www.youtube.com/watch?v=07SgD8JMHnY", "https://www.youtube.com/watch?v=bOZQ9q7WhaY", "https://www.youtube.com/watch?v=ufJkkwdw1C4"]
        , Part "Coleções" ["Listas da API de coleções", "Conjuntos", "Mapas"] ["https://www.youtube.com/watch?v=vr581qxQ4SE", "https://www.youtube.com/watch?v=WIUq0-JRM8A", "https://www.youtube.com/watch?v=TZm-hxppNhM", "https://www.youtube.com/watch?v=m-Vfco5-MXc"]
        , Part "Exceções e arquivos" ["Tratamento de exceções", "Streams e serialização de objetos"] ["https://www.youtube.com/watch?v=dicmUJ5A6NY", "https://www.youtube.com/watch?v=M4l_6bV_Wgw", "https://www.youtube.com/watch?v=vtL2r-WrPd8", "https://www.youtube.com/watch?v=1L8pBIFlxYs"]
        , Part "Threads e redes" ["Threads em Java", "Programação para redes em Java"] ["https://www.youtube.com/watch?v=EEkwS9NB8UE", "https://www.youtube.com/watch?v=56GZv0RA5hI", "https://www.youtube.com/watch?v=GTrpqriUxQI"]
        ]
      )
    , ( "algebra-linear"
      , [ Part "Matrizes" ["Operações com matrizes", "Determinantes"] ["https://www.youtube.com/watch?v=WsLmdMPU3Rc", "https://www.youtube.com/watch?v=r1o7RryS8WM", "https://www.youtube.com/watch?v=u4xKswRO4bQ"]
        , Part "Sistemas lineares" ["Equações lineares", "Resolução de sistemas lineares"] ["https://www.youtube.com/watch?v=nPds6INVaEo", "https://www.youtube.com/watch?v=oGYDPxcNMmw"]
        , Part "Espaços vetoriais" ["Vetores e espaço vetorial", "Base e mudança de base"] ["https://www.youtube.com/watch?v=FAJ5DFY6d0k", "https://www.youtube.com/watch?v=lQT17sdopbA"]
        , Part "Transformações" ["Transformações lineares", "Transformações no plano e no espaço", "Operadores lineares"] ["https://www.youtube.com/watch?v=FcNZNzdOugY", "https://www.youtube.com/watch?v=NrzNe_AJeCs", "https://www.youtube.com/watch?v=FW7VQEubh3w", "https://www.youtube.com/watch?v=wm4Vlu9LFCg"]
        , Part "Autovalores" ["Autovalores e autovetores", "Aplicações de autovetores"] ["https://www.youtube.com/watch?v=SazzwSJPd_g", "https://www.youtube.com/watch?v=h_cKoTIEgHg"]
        , Part "Produto interno" ["Espaços com produto interno", "Aplicações do produto interno"] ["https://www.youtube.com/watch?v=0D-8NoSYPPk", "https://www.youtube.com/watch?v=ngQp4Uh84Pk"]
        ]
      )
    , ( "arquitetura-de-computadores"
      , [ Part "Fundamentos" ["Abstrações do computador", "Medidas de desempenho", "Barreira de potência e multicore", "Programa armazenado"] ["https://www.youtube.com/watch?v=HgA-oXOV7kI", "https://www.youtube.com/watch?v=HJirZ2sHWgM", "https://www.youtube.com/watch?v=0FK13IR3P9M", "https://www.youtube.com/watch?v=Y8Rqq6f_Shs"]
        , Part "Instruções MIPS" ["Arquitetura do conjunto de instruções", "Assembly do MIPS", "Compilação e tradução"] ["https://www.youtube.com/watch?v=i01yuM5KyNg", "https://www.youtube.com/watch?v=VYSy21RwNIc", "https://www.youtube.com/watch?v=i_NeQ2hblX0", "https://www.youtube.com/watch?v=UnBiGE_8zaM"]
        , Part "Processador" ["Caminho de dados do processador", "Pipeline"] ["https://www.youtube.com/watch?v=x2UsuPvRD5k", "https://www.youtube.com/watch?v=tiVY7TAIiSI"]
        , Part "Memória" ["Hierarquia de memória", "Memória cache"] ["https://www.youtube.com/watch?v=w3V4_x15cbU", "https://www.youtube.com/watch?v=7j7A88izk8E"]
        , Part "Entrada e saída" ["Armazenamento", "Dispositivos de entrada e saída"] ["https://www.youtube.com/watch?v=xwj1sOe_11w", "https://www.youtube.com/watch?v=O2YILF5BfIE"]
        ]
      )
    , ( "javascript-no-navegador"
      , [ Part "Conhecendo o JavaScript" ["História do JavaScript", "Primeiro script no navegador"] ["https://www.youtube.com/watch?v=Ptbk2af68e8", "https://www.youtube.com/watch?v=rUTKomc2gG8", "https://www.youtube.com/watch?v=FdePtO5JSd0", "https://www.youtube.com/watch?v=OmmJBfcMJA8"]
        , Part "Comandos básicos" ["Variáveis e tipos primitivos", "Conversão de dados", "Operadores"] ["https://www.youtube.com/watch?v=Vbabsye7mWo", "https://www.youtube.com/watch?v=OJgu_KCCUSY", "https://www.youtube.com/watch?v=hZG9ODUdxHo", "https://www.youtube.com/watch?v=BP63NhITvao"]
        , Part "DOM" ["Árvore DOM", "Eventos do DOM"] ["https://www.youtube.com/watch?v=WWZX8RWLxIk", "https://www.youtube.com/watch?v=wWnBB-mZIvY"]
        , Part "Condições" ["Condições simples e compostas", "Condições múltiplas"] ["https://www.youtube.com/watch?v=cOdG4eACN2A", "https://www.youtube.com/watch?v=EEStcIe8rAM"]
        , Part "Repetições" ["Laços while e do while", "Laço for"] ["https://www.youtube.com/watch?v=5rZqYPKIwkY", "https://www.youtube.com/watch?v=eX-lkN_Zahc"]
        , Part "Avançando" ["Vetores", "Funções", "Objetos e próximos passos"] ["https://www.youtube.com/watch?v=XdkW62tkAgU", "https://www.youtube.com/watch?v=mc3TKp2XzhI", "https://www.youtube.com/watch?v=roP93FA-NgU"]
        ]
      )
    , ( "algoritmos"
      , [ Part "Fundamentos" ["Modelos computacionais", "Notação assintótica", "Indução matemática"] ["https://www.youtube.com/watch?v=1IdzuBjQojI", "https://www.youtube.com/watch?v=jf3UeWVb2AI", "https://www.youtube.com/watch?v=WXI3xX90k0U", "https://www.youtube.com/watch?v=_rf2e-UMyco"]
        , Part "Ordenação" ["Algoritmos de ordenação", "Relações de recorrência"] ["https://www.youtube.com/watch?v=xG-yi7wzaCI", "https://www.youtube.com/watch?v=CEg7Tl5Er30"]
        , Part "Divisão e conquista" ["Estratégia de divisão e conquista", "Método da substituição", "Árvore de recursão e método mestre"] ["https://www.youtube.com/watch?v=OCFyu4q1YOw", "https://www.youtube.com/watch?v=-bsUqYj_fnU", "https://www.youtube.com/watch?v=op_5UakucUo"]
        , Part "Grafos" ["Grafos e suas representações", "Busca em largura", "Busca em profundidade"] ["https://www.youtube.com/watch?v=wm_l4BMp2ko", "https://www.youtube.com/watch?v=u-ragWef0ng", "https://www.youtube.com/watch?v=_RGVxu-A8IE"]
        , Part "Algoritmos gulosos" ["Estratégia gulosa", "Algoritmo de Dijkstra", "Codificação de Huffman"] ["https://www.youtube.com/watch?v=f59qUePBc7s", "https://www.youtube.com/watch?v=bP0X4Akx3OE", "https://www.youtube.com/watch?v=aXgRrGew3pI"]
        , Part "Programação dinâmica" ["Ideia da programação dinâmica", "Problemas de otimização"] ["https://www.youtube.com/watch?v=G3pJMPqWeVw", "https://www.youtube.com/watch?v=PXapliCklS4", "https://www.youtube.com/watch?v=Fta5Wy8DB7k"]
        , Part "Complexidade" ["Redução entre problemas", "Classes P e NP", "NP-completude"] ["https://www.youtube.com/watch?v=gKLgLgAfbEE", "https://www.youtube.com/watch?v=7yAMl1ltKEs", "https://www.youtube.com/watch?v=uSgUqx49r4c"]
        ]
      )
    , ( "probabilidade"
      , [ Part "Probabilidade" ["Espaço amostral e eventos", "Técnicas de contagem", "Teoremas da probabilidade"] ["https://www.youtube.com/watch?v=FDN6lXBj5Oo", "https://www.youtube.com/watch?v=yWJB3nMHRYE", "https://www.youtube.com/watch?v=qPUjLQStxzc", "https://www.youtube.com/watch?v=U-x0-WCHFRo", "https://www.youtube.com/watch?v=Q6PQkFYiCRs", "https://www.youtube.com/watch?v=WEUzStGJIiQ"]
        , Part "Variáveis aleatórias" ["Variáveis aleatórias discretas e contínuas", "Distribuições binomial e normal"] ["https://www.youtube.com/watch?v=K1MXYc_89D8", "https://www.youtube.com/watch?v=rsbhyTtwHfg", "https://www.youtube.com/watch?v=ZAIBVL4koGQ", "https://www.youtube.com/watch?v=s28ss1X8W6Q"]
        , Part "Dados e amostras" ["Técnicas de amostragem", "Distribuição de frequências", "Média, variância e desvio padrão"] ["https://www.youtube.com/watch?v=Vq1HiVbq7Sc", "https://www.youtube.com/watch?v=8ORL744-mog", "https://www.youtube.com/watch?v=JI7Qg6-vkKM", "https://www.youtube.com/watch?v=Ol6NpWnsU-c", "https://www.youtube.com/watch?v=UYxzHu6UHA8", "https://www.youtube.com/watch?v=0YG-J_7c13w"]
        , Part "Intervalos de confiança" ["Intervalo de confiança para a média", "Intervalo de confiança para proporção"] ["https://www.youtube.com/watch?v=cDriIcDVeL4", "https://www.youtube.com/watch?v=aCu4Ibc5dWU", "https://www.youtube.com/watch?v=RgurwuK_UZY"]
        , Part "Testes de hipóteses" ["Teste de hipóteses para a média", "Teste de hipóteses para proporção", "Variância desconhecida e distribuição t"] ["https://www.youtube.com/watch?v=9zMREPL93WA", "https://www.youtube.com/watch?v=XFlQjItLTZs", "https://www.youtube.com/watch?v=1N4-Su2XDgU", "https://www.youtube.com/watch?v=T9EMGDIBX8E"]
        , Part "Correlação e regressão" ["Coeficiente de correlação", "Regressão linear simples"] ["https://www.youtube.com/watch?v=v6kI-9s2Qhk", "https://www.youtube.com/watch?v=sKchGCUYJ5A", "https://www.youtube.com/watch?v=5WTiDaJg62k", "https://www.youtube.com/watch?v=15nIzjMjjEQ"]
        ]
      )
    , ( "programar-em-c"
      , [ Part "Primeiros passos" ["Estrutura de um programa em C", "Variáveis, printf e scanf"] ["https://www.youtube.com/watch?v=GiCt0Cwcp-U", "https://www.youtube.com/watch?v=q51cHsgRHU4", "https://www.youtube.com/watch?v=07YPObbEpU8", "https://www.youtube.com/watch?v=yQx8sD6vK6M"]
        , Part "Arrays e strings" ["Vetores e matrizes", "Strings e a biblioteca string.h"] ["https://www.youtube.com/watch?v=CtM7o2rsTic", "https://www.youtube.com/watch?v=3TP0e-bfdfw", "https://www.youtube.com/watch?v=5mJZh_ikDaQ", "https://www.youtube.com/watch?v=MEkrf1O_CIU"]
        , Part "Structs" ["Declaração e uso de structs", "Enum e typedef"] ["https://www.youtube.com/watch?v=MatsUCe5uZw", "https://www.youtube.com/watch?v=CAnQ6i8OwJA", "https://www.youtube.com/watch?v=tbvo4QFyzqQ", "https://www.youtube.com/watch?v=34_5n_NkDYU", "https://www.youtube.com/watch?v=53onugS0M0A", "https://www.youtube.com/watch?v=JmarMwaT_KQ"]
        , Part "Funções" ["Passagem por valor e por referência", "Arrays e structs como parâmetros"] ["https://www.youtube.com/watch?v=OrF2ydZIELk", "https://www.youtube.com/watch?v=5BBD_IfFUtk", "https://www.youtube.com/watch?v=E3zGQKc0BX4", "https://www.youtube.com/watch?v=4Astcs8IW3s", "https://www.youtube.com/watch?v=E-r4WkkwbVI", "https://www.youtube.com/watch?v=SAhR1h3LpDY", "https://www.youtube.com/watch?v=QuSHZ2IOYB4"]
        , Part "Ponteiros" ["Aritmética de ponteiros", "Ponteiros e arrays", "Ponteiro para ponteiro"] ["https://www.youtube.com/watch?v=SJzd9x2S2yg", "https://www.youtube.com/watch?v=cg1mnWupbTE", "https://www.youtube.com/watch?v=bqw-GebrvEU", "https://www.youtube.com/watch?v=w_BBUJWS-50", "https://www.youtube.com/watch?v=2-GllOuAYFE"]
        , Part "Memória dinâmica" ["Malloc, calloc e realloc", "Alocação de matrizes"] ["https://www.youtube.com/watch?v=ErOmueylikM", "https://www.youtube.com/watch?v=p2ihD9uDZs4", "https://www.youtube.com/watch?v=iU9CL5d-P5U", "https://www.youtube.com/watch?v=34uZMXVQd08", "https://www.youtube.com/watch?v=vEMTGkANXM4", "https://www.youtube.com/watch?v=W4vbwEJn11U"]
        , Part "Arquivos" ["Arquivos texto e binários", "Leitura e escrita com fgets, fputs, fread e fwrite", "Navegação com fseek"] ["https://www.youtube.com/watch?v=LNu-0bzxpos", "https://www.youtube.com/watch?v=ueg-IE8cZH4", "https://www.youtube.com/watch?v=uYymG_oUPeY", "https://www.youtube.com/watch?v=X6BcBhRCR8M", "https://www.youtube.com/watch?v=FwW2T3jGvdg", "https://www.youtube.com/watch?v=ODjgyg6WbPk", "https://www.youtube.com/watch?v=GDVPYnD-T_w", "https://www.youtube.com/watch?v=rBnZTxbWqZQ", "https://www.youtube.com/watch?v=ZxuacsaCdaI", "https://www.youtube.com/watch?v=cdXGEy-6jMU"]
        , Part "Tópicos avançados" ["Parâmetros da função main", "Ponteiro para função", "Funções de manipulação de memória"] ["https://www.youtube.com/watch?v=QsDFm8mtyJg", "https://www.youtube.com/watch?v=naNqY-3Tha4", "https://www.youtube.com/watch?v=TQYYLTCoOTY"]
        ]
      )
    , ( "modelagem-e-sql"
      , [ Part "Modelo ER" ["Visão geral de bancos de dados", "Entidades, atributos e relacionamentos", "Modelo ER estendido"] ["https://www.youtube.com/watch?v=pmAxIs5U1KI", "https://www.youtube.com/watch?v=oPlXecD-gZM", "https://www.youtube.com/watch?v=KFIATc9nTrQ", "https://www.youtube.com/watch?v=39058AQgBuA"]
        , Part "Modelo relacional" ["Restrições do modelo relacional", "Mapeamento do MER para tabelas", "Ferramentas CASE"] ["https://www.youtube.com/watch?v=yLuJbXcAvoc", "https://www.youtube.com/watch?v=cQP-k9farRk", "https://www.youtube.com/watch?v=HXNQEfG4-mA", "https://www.youtube.com/watch?v=JKOGucl3KF0", "https://www.youtube.com/watch?v=sau3lHggfwE"]
        , Part "Álgebra relacional" ["Operações da álgebra relacional", "Cálculo relacional"] ["https://www.youtube.com/watch?v=jhD9WYNWorA", "https://www.youtube.com/watch?v=mjjjwrh6_6Q", "https://www.youtube.com/watch?v=doJ1dI00Xbg"]
        , Part "SQL" ["Criação de tabelas com SQL", "Consultas com junções e agregações"] ["https://www.youtube.com/watch?v=-HSyOYvksVw", "https://www.youtube.com/watch?v=XnS8XCXPkuk", "https://www.youtube.com/watch?v=oFti3s_Lc_o", "https://www.youtube.com/watch?v=qxoBxi7LpXk"]
        , Part "Normalização" ["Dependências funcionais", "Formas normais"] ["https://www.youtube.com/watch?v=1Pcgwf5q9d4", "https://www.youtube.com/watch?v=KuakqxxghF8", "https://www.youtube.com/watch?v=Bt4UzD6yjF4", "https://www.youtube.com/watch?v=pIvuT6YMtDI"]
        , Part "Funcionamento interno" ["Segurança em bancos de dados", "Processamento de consultas", "Arquiteturas de SGBD"] ["https://www.youtube.com/watch?v=tvEpRQinYk4", "https://www.youtube.com/watch?v=pKlSEKNhYfc", "https://www.youtube.com/watch?v=FgxWsxXXYD8"]
        , Part "Transações" ["Propriedades das transações", "Controle de concorrência", "Recuperação de falhas"] ["https://www.youtube.com/watch?v=3FgsyHRG4SQ", "https://www.youtube.com/watch?v=zhL3pp4NdDY", "https://www.youtube.com/watch?v=5IlGUIvRu3k", "https://www.youtube.com/watch?v=YgaOjbVeza0", "https://www.youtube.com/watch?v=r0wbNxHhAW8"]
        ]
      )
    , ( "engenharia-de-software"
      , [ Part "Processos" ["Modelos de processo de software", "Processo unificado", "Métodos ágeis e programação extrema"] ["https://www.youtube.com/watch?v=kO1PSkzTsYc", "https://www.youtube.com/watch?v=o-09AFlJZTo", "https://www.youtube.com/watch?v=3vwne84TMgI", "https://www.youtube.com/watch?v=hF50lDTLYpo"]
        , Part "Requisitos" ["Requisitos funcionais e não funcionais", "Elicitação e validação de requisitos"] ["https://www.youtube.com/watch?v=Pn93e2fgIro", "https://www.youtube.com/watch?v=KT8HIqryUV8", "https://www.youtube.com/watch?v=ME0LrcqbeO0", "https://www.youtube.com/watch?v=WOyF1_dEiTA"]
        , Part "Modelagem UML" ["Diagramas de contexto e de interação", "Diagramas de classes e de estados"] ["https://www.youtube.com/watch?v=KFTkzZ0Vfw0", "https://www.youtube.com/watch?v=0uhwR0ieLaM", "https://www.youtube.com/watch?v=i6iCstibmtI"]
        , Part "Projeto e arquitetura" ["Padrões de projeto", "Arquitetura de software", "Arquitetura orientada a serviços"] ["https://www.youtube.com/watch?v=Zywc5kZyscg", "https://www.youtube.com/watch?v=2R4l995J2Jw", "https://www.youtube.com/watch?v=PwRvSNgbibU", "https://www.youtube.com/watch?v=jjv3Cati4NY"]
        , Part "Configuração" ["Controle de versões e builds"] ["https://www.youtube.com/watch?v=eNYNv156YlY", "https://www.youtube.com/watch?v=Rflg8-dBd_c"]
        , Part "Testes" ["Níveis de teste", "Desenvolvimento dirigido a testes"] ["https://www.youtube.com/watch?v=rYBiuN02hls", "https://www.youtube.com/watch?v=KzVyzmpRBBM", "https://www.youtube.com/watch?v=3NjdV_-UTWo"]
        , Part "Reúso" ["Linhas de produto de software", "Desenvolvimento baseado em componentes"] ["https://www.youtube.com/watch?v=vSXV5egMeU8", "https://www.youtube.com/watch?v=hv0IHmQ1CzU", "https://www.youtube.com/watch?v=_lBEYvZMJfI"]
        ]
      )
    , ( "sistemas-operacionais"
      , [ Part "Fundamentos" ["Conceito e histórico de SO", "Chamadas de sistema e interrupções"] ["https://www.youtube.com/watch?v=CCHZ_06DoEA", "https://www.youtube.com/watch?v=_J4CVHgXQ1c", "https://www.youtube.com/watch?v=IE9EVxy8Ups"]
        , Part "Processos e threads" ["Estados de um processo", "Algoritmos de escalonamento", "Threads"] ["https://www.youtube.com/watch?v=Yb0rViAwVQ0", "https://www.youtube.com/watch?v=mVz3s_03GkA", "https://www.youtube.com/watch?v=MWbPgxOCrFk", "https://www.youtube.com/watch?v=Tbwu55Iov5s"]
        , Part "Sincronização" ["Condições de corrida e regiões críticas", "Semáforos e monitores", "Passagem de mensagens"] ["https://www.youtube.com/watch?v=uPMaNFlBXzI", "https://www.youtube.com/watch?v=6wFCoa7x9BY", "https://www.youtube.com/watch?v=LZM-9A8jWeg", "https://www.youtube.com/watch?v=JaXr15a5cPA", "https://www.youtube.com/watch?v=zhBJEtT9SCE", "https://www.youtube.com/watch?v=Bh3erX2Lfzk"]
        , Part "Deadlocks" ["Condições para deadlock", "Prevenção e detecção de deadlocks"] ["https://www.youtube.com/watch?v=V8969_UJA8U", "https://www.youtube.com/watch?v=o9wbX9vAlfA", "https://www.youtube.com/watch?v=nsAVa0cMgAc"]
        , Part "Memória" ["Memória virtual", "Paginação", "Substituição de páginas"] ["https://www.youtube.com/watch?v=Q8ZqjEafmNc", "https://www.youtube.com/watch?v=QjieJPckuDI", "https://www.youtube.com/watch?v=4EaBN98dk40", "https://www.youtube.com/watch?v=j6RMVMUxYmc"]
        , Part "Entrada e saída" ["Técnicas de E/S", "Discos e relógios"] ["https://www.youtube.com/watch?v=E0HHKJPIwmg", "https://www.youtube.com/watch?v=z-LNdajnk3E", "https://www.youtube.com/watch?v=emkHtHpz6HQ", "https://www.youtube.com/watch?v=jq-1WHsvd6I"]
        , Part "Sistemas de arquivos" ["Arquivos e diretórios", "Implementação de sistemas de arquivos"] ["https://www.youtube.com/watch?v=PKox6AlVTT8", "https://www.youtube.com/watch?v=iO_zTC2f0kA", "https://www.youtube.com/watch?v=Jz7pt74tVuQ", "https://www.youtube.com/watch?v=pXuk4Lot-TE"]
        ]
      )
    , ( "redes"
      , [ Part "Introdução" ["Estrutura da internet", "Protocolos e modelo em camadas"] ["https://www.youtube.com/watch?v=1csTmCZj-io", "https://www.youtube.com/watch?v=6-RzPthCSns"]
        , Part "Aplicação" ["HTTP, DNS e e-mail", "Arquitetura cliente-servidor"] ["https://www.youtube.com/watch?v=dngOrvAD0gY", "https://www.youtube.com/watch?v=0x4nEYyFjV8"]
        , Part "Transporte" ["TCP e UDP", "Controle de fluxo", "Controle de congestionamento"] ["https://www.youtube.com/watch?v=yMyKt68c_1E", "https://www.youtube.com/watch?v=3MvynTbLPIw", "https://www.youtube.com/watch?v=SMLSB28RJ1c", "https://www.youtube.com/watch?v=O7npnZXvTKw"]
        , Part "Rede" ["Endereçamento IP", "Algoritmos de roteamento", "Roteamento na internet"] ["https://www.youtube.com/watch?v=GuIxQmw75a4", "https://www.youtube.com/watch?v=yKxGZoYMxAo", "https://www.youtube.com/watch?v=hZF0Xco3144", "https://www.youtube.com/watch?v=Bb9U_e1Al7A"]
        , Part "Enlace" ["Detecção de erros e acesso ao meio", "Ethernet e switches"] ["https://www.youtube.com/watch?v=zp9mQbGvndw", "https://www.youtube.com/watch?v=l93e4P4d9mk"]
        ]
      )
    , ( "automatos-computabilidade"
      , [ Part "Fundamentos" ["Alfabetos, palavras e linguagens", "Autômatos, computabilidade e complexidade"] ["https://www.youtube.com/watch?v=fM3YNiEoQds", "https://www.youtube.com/watch?v=WeRREvG6UfE", "https://www.youtube.com/watch?v=vPsn8FYmTKA"]
        , Part "Autômatos finitos" ["Autômatos finitos determinísticos", "Autômatos não determinísticos", "Expressões regulares"] ["https://www.youtube.com/watch?v=0jC59NBgyxU", "https://www.youtube.com/watch?v=X54H61tIATw", "https://www.youtube.com/watch?v=rWwajoDjPa0", "https://www.youtube.com/watch?v=69pu-0Nr6RE", "https://www.youtube.com/watch?v=2lok-m5ogKc", "https://www.youtube.com/watch?v=koC9UzULrtg", "https://www.youtube.com/watch?v=dDKpUkovwEU", "https://www.youtube.com/watch?v=XLgXzfCE88Q", "https://www.youtube.com/watch?v=b3_ahe49pas"]
        , Part "Limites regulares" ["Lema do bombeamento", "Operações regulares"] ["https://www.youtube.com/watch?v=n0ZCdLZsSHs", "https://www.youtube.com/watch?v=DesSk8lDFQs", "https://www.youtube.com/watch?v=B78qlHymW-0", "https://www.youtube.com/watch?v=wlRFlqgTWKs"]
        , Part "Gramáticas" ["Hierarquia de Chomsky", "Gramáticas livres de contexto", "Árvores de derivação e ambiguidade"] ["https://www.youtube.com/watch?v=CMVkufkjSko", "https://www.youtube.com/watch?v=NvL3qRQLMVI", "https://www.youtube.com/watch?v=ATq4ut2bO9Y", "https://www.youtube.com/watch?v=rUcpMRQar_c", "https://www.youtube.com/watch?v=_KKTzrwsgxk", "https://www.youtube.com/watch?v=F31f2D6HlTE", "https://www.youtube.com/watch?v=5y03GaQpiAg", "https://www.youtube.com/watch?v=gM6_X-zedyQ"]
        , Part "Autômatos de pilha" ["Definição e aceitação de autômatos de pilha", "Equivalência entre GLC e autômato de pilha"] ["https://www.youtube.com/watch?v=Y6A-Q15ge6Q", "https://www.youtube.com/watch?v=wkpK4oxElsg", "https://www.youtube.com/watch?v=O8YFw0PfiSQ", "https://www.youtube.com/watch?v=IgL-1oPX2Mw", "https://www.youtube.com/watch?v=wjSwFbGnmHM", "https://www.youtube.com/watch?v=dgY9dufVUgM"]
        , Part "Máquinas de Turing" ["Máquinas de Turing e suas variações", "Tese de Church-Turing"] ["https://www.youtube.com/watch?v=jaygKjE4dZc", "https://www.youtube.com/watch?v=6a1mUjBYbiU", "https://www.youtube.com/watch?v=2pk1esl1G2I", "https://www.youtube.com/watch?v=fZLvEDODwOw", "https://www.youtube.com/watch?v=knKY-a7EbzQ", "https://www.youtube.com/watch?v=-6zyI9WNM70", "https://www.youtube.com/watch?v=3KzeEazHeF4"]
        , Part "Computabilidade" ["Diagonalização", "Problema da parada e redutibilidade"] ["https://www.youtube.com/watch?v=Xj5On32iNl0", "https://www.youtube.com/watch?v=i2PA-vQLL58", "https://www.youtube.com/watch?v=i4oJe0PAVxk"]
        , Part "Complexidade" ["Classes P e NP", "NP-completude e SAT"] ["https://www.youtube.com/watch?v=LtPQgRxgyE4", "https://www.youtube.com/watch?v=FjjTnXOyY_E", "https://www.youtube.com/watch?v=6s2uDRyh7bM", "https://www.youtube.com/watch?v=3dYYaRDCQYw", "https://www.youtube.com/watch?v=lG6dcDy66gM"]
        ]
      )
    , ( "servicos-web"
      , [ Part "Primeiros passos" ["Visão geral do projeto da API", "Setup de Node com TypeScript", "ESLint no projeto"] ["https://www.youtube.com/watch?v=SVepTuBK4V0", "https://www.youtube.com/watch?v=DiwCBNiSLrk", "https://www.youtube.com/watch?v=LtFGFhzh11s", "https://www.youtube.com/watch?v=IplYklyQPAo"]
        , Part "HTTP e rotas" ["Métodos HTTP", "Endpoints e status codes", "Variáveis de ambiente e build"] ["https://www.youtube.com/watch?v=vznHPfLma6U", "https://www.youtube.com/watch?v=ZGzyIN474vI", "https://www.youtube.com/watch?v=W4SlAHajAeA", "https://www.youtube.com/watch?v=0NCnwiXCks4"]
        , Part "Validação" ["Controllers no Express", "Validação de body, query e params com Yup", "Middlewares de validação"] ["https://www.youtube.com/watch?v=xyjvNhoyVkI", "https://www.youtube.com/watch?v=W-k7h_Ypk6o", "https://www.youtube.com/watch?v=BpdwZNIyt4o", "https://www.youtube.com/watch?v=0qLDbXV7Y1w", "https://www.youtube.com/watch?v=dC3ID_Zu2nI", "https://www.youtube.com/watch?v=QAXwzIfW6Rk", "https://www.youtube.com/watch?v=Hkt_5QGnMw0"]
        , Part "Testes e deploy" ["Setup do Jest", "Testes de controllers", "Deploy do servidor"] ["https://www.youtube.com/watch?v=G6Lo8wk4Y5w", "https://www.youtube.com/watch?v=rNhK8hZncGw", "https://www.youtube.com/watch?v=fsAR3dPBOg0", "https://www.youtube.com/watch?v=nR1h_G0HzOk"]
        , Part "Banco de dados" ["Knex e migrations", "Models e providers", "Seeds e relacionamentos"] ["https://www.youtube.com/watch?v=5O76dkLXR14", "https://www.youtube.com/watch?v=STy5rhev-6U", "https://www.youtube.com/watch?v=7_14b9ABFDk", "https://www.youtube.com/watch?v=m3O3VF_VVpw", "https://www.youtube.com/watch?v=-BM826QDIXE", "https://www.youtube.com/watch?v=9eothz8c9N8", "https://www.youtube.com/watch?v=YQvsI9xJEO8", "https://www.youtube.com/watch?v=lPsQc5ZioZc", "https://www.youtube.com/watch?v=zR8KkhfROqk", "https://www.youtube.com/watch?v=EGx-WQ_n6jU", "https://www.youtube.com/watch?v=E5D9f-3WSxo", "https://www.youtube.com/watch?v=zO-O7V2RFYQ", "https://www.youtube.com/watch?v=C62gHKtBNsM"]
        , Part "Autenticação" ["Cadastro de usuários", "Criptografia de senhas", "Autenticação com JWT"] ["https://www.youtube.com/watch?v=M-V5Ht-GeFo", "https://www.youtube.com/watch?v=-nP9rclMUxM", "https://www.youtube.com/watch?v=1DzA0_HVIlg", "https://www.youtube.com/watch?v=ZyklT3szO2U", "https://www.youtube.com/watch?v=rTGgrRqfjN4", "https://www.youtube.com/watch?v=Hyua4gGlaKk", "https://www.youtube.com/watch?v=JDUhym0iEkY", "https://www.youtube.com/watch?v=-dQjGp553qw"]
        , Part "Produção" ["PostgreSQL em produção", "Configuração de CORS", "Integração com o front-end"] ["https://www.youtube.com/watch?v=BHkcXQti8TI", "https://www.youtube.com/watch?v=drRnlp3sKBw", "https://www.youtube.com/watch?v=tGMJCnv8hls", "https://www.youtube.com/watch?v=avfnIOtV5tA", "https://www.youtube.com/watch?v=cbmy2eFd3W4"]
        ]
      )
    , ( "interacao-humano-computador"
      , [ Part "Fundamentos" ["Conceitos básicos de IHC", "História da IHC", "Exemplos de boas e más interfaces"] ["https://www.youtube.com/watch?v=cMdbD7PKCqc", "https://www.youtube.com/watch?v=FQymNVFnx6w", "https://www.youtube.com/watch?v=OdhH0jW-_VI"]
        , Part "Fatores humanos" ["Percepção, memória e atenção", "Informações sobre usuários"] ["https://www.youtube.com/watch?v=TjHbnkA7_oA", "https://www.youtube.com/watch?v=uFp2hkiFA-E", "https://www.youtube.com/watch?v=EHm_C-zZo_M"]
        , Part "Design e protótipos" ["Processos de design de sistemas interativos", "Design centrado no humano", "Prototipagem"] ["https://www.youtube.com/watch?v=Rzlx9WQ98c8", "https://www.youtube.com/watch?v=Go7-wtGCFbE", "https://www.youtube.com/watch?v=MBIm1UNFVwc"]
        , Part "Qualidade e acesso" ["Qualidade de sistemas interativos", "Acessibilidade", "Aceitabilidade e usabilidade"] ["https://www.youtube.com/watch?v=no5v7odffic", "https://www.youtube.com/watch?v=dYym2_dPgUg", "https://www.youtube.com/watch?v=3VDx5UBQoQA"]
        , Part "Regras de design" ["Modelos e paradigmas de design", "Regras e princípios de design", "Design para celular"] ["https://www.youtube.com/watch?v=CtsXslWEyB0", "https://www.youtube.com/watch?v=n06vdWNHWgI", "https://www.youtube.com/watch?v=sJ7CFmcc9m0"]
        , Part "Aplicações web" ["Aplicações ricas para a internet", "Projeto de interação na web"] ["https://www.youtube.com/watch?v=yc_xPsViBYE", "https://www.youtube.com/watch?v=ni3GBruiI1U", "https://www.youtube.com/watch?v=eOq8OYPreps"]
        , Part "Avaliação" ["Métodos de avaliação em IHC", "Avaliação heurística", "Teste de usabilidade"] ["https://www.youtube.com/watch?v=06zOoBS3HLY", "https://www.youtube.com/watch?v=I2qzdRpBEc4", "https://www.youtube.com/watch?v=Gx7bmh6OIE4"]
        ]
      )
    , ( "paradigmas-de-programacao"
      , [ Part "Introdução" ["O que é um paradigma", "Critérios para avaliar linguagens"] ["https://www.youtube.com/watch?v=LsOZixsZ0ZM", "https://www.youtube.com/watch?v=3HCZCP-HY1c"]
        , Part "Imperativo" ["Estado, atribuição e controle de fluxo", "Python imperativo"] ["https://www.youtube.com/watch?v=gRYNq5E8g5E", "https://www.youtube.com/watch?v=l4OzEX6vNdA"]
        , Part "Orientação a objetos" ["Classes, objetos e herança", "Objetos em Python"] ["https://www.youtube.com/watch?v=sCOkwTdM1Wk", "https://www.youtube.com/watch?v=BxsiWwbzbnY"]
        , Part "Funcional" ["Funções puras e imutabilidade", "Funções de ordem superior"] ["https://www.youtube.com/watch?v=uoDKPw9MV0c", "https://www.youtube.com/watch?v=UaGUfG2UHnY"]
        , Part "Lógico e eventos" ["Fatos, regras e consultas", "Programação orientada a eventos"] ["https://www.youtube.com/watch?v=l-sgCBjuuxI", "https://www.youtube.com/watch?v=hkVF-t50oi0"]
        ]
      )
    , ( "compiladores"
      , [ Part "Introdução" ["O que um compilador faz", "Etapas da compilação"] ["https://www.youtube.com/watch?v=D60k4gxc9oI", "https://www.youtube.com/watch?v=IJIhExim8JQ"]
        , Part "Análise léxica" ["Tokens e tabela de símbolos", "Especificação de tokens", "Implementação de analisadores léxicos"] ["https://www.youtube.com/watch?v=QMCNsBCgvWw", "https://www.youtube.com/watch?v=jQBQDhnT4XM", "https://www.youtube.com/watch?v=ljTZprGdkVo", "https://www.youtube.com/watch?v=u6MenCD2P0Y", "https://www.youtube.com/watch?v=wePpRg2B86Y"]
        , Part "Gramáticas" ["Papel do analisador sintático", "Gramáticas livres de contexto", "Classes de gramáticas"] ["https://www.youtube.com/watch?v=PUHu9hX3o0g", "https://www.youtube.com/watch?v=xY6woD0pk2E", "https://www.youtube.com/watch?v=87aWmBC9cww"]
        , Part "Análise descendente" ["Análise preditiva", "Conjuntos First e Follow", "Tabela de análise LL"] ["https://www.youtube.com/watch?v=pYb6lIO4p8o", "https://www.youtube.com/watch?v=iTILle-nMzY", "https://www.youtube.com/watch?v=9y95etb7_e0"]
        , Part "Análise ascendente" ["Shift e reduce", "Análise LR e SLR", "Tratamento de erros sintáticos"] ["https://www.youtube.com/watch?v=U5TlpXnwCgA", "https://www.youtube.com/watch?v=ZPRQS9-DVLM", "https://www.youtube.com/watch?v=4AvPjsVXGdc", "https://www.youtube.com/watch?v=gXiElYuCeAM", "https://www.youtube.com/watch?v=z_28lcS2RWw", "https://www.youtube.com/watch?v=o2W9pHO_9FI"]
        , Part "Semântica" ["Tradução dirigida pela sintaxe", "Atributos sintetizados e herdados", "Verificação de tipos"] ["https://www.youtube.com/watch?v=XbqDehOADZ8", "https://www.youtube.com/watch?v=yE6I_5B1u18", "https://www.youtube.com/watch?v=KJYAQ5ie8rI", "https://www.youtube.com/watch?v=V1ywblw97Do"]
        , Part "Código intermediário" ["Código de três endereços", "Tradução de expressões e comandos"] ["https://www.youtube.com/watch?v=gtpkCNBZfZk", "https://www.youtube.com/watch?v=l78ytODoI8Y", "https://www.youtube.com/watch?v=ll634qbCwpo", "https://www.youtube.com/watch?v=9FNCafxiHrI"]
        , Part "Otimização e geração" ["Otimização de código", "Ambientes de execução", "Geração de código final"] ["https://www.youtube.com/watch?v=0jX0Ahojo1Y", "https://www.youtube.com/watch?v=VBwc28pd4Z0", "https://www.youtube.com/watch?v=TSzoELWXUns"]
        ]
      )
    , ( "seguranca"
      , [ Part "Fundamentos" ["Confidencialidade, integridade e disponibilidade", "Visões da segurança"] ["https://www.youtube.com/watch?v=cVb-3WnZo0k", "https://www.youtube.com/watch?v=y8bdRXbXE00", "https://www.youtube.com/watch?v=S8AnhPzkqgQ"]
        , Part "Criptografia" ["Cifras simétricas", "Funções de hash", "Códigos de autenticação de mensagens"] ["https://www.youtube.com/watch?v=hKlNCWDUaZ0", "https://www.youtube.com/watch?v=dM77yjDLGzk", "https://www.youtube.com/watch?v=3WDK9HGUr7s"]
        , Part "Chave pública" ["Criptografia assimétrica", "Certificados e assinaturas digitais"] ["https://www.youtube.com/watch?v=cArwsknvFgM", "https://www.youtube.com/watch?v=HmacIyU6Wmg"]
        , Part "Ataques e autenticação" ["Senhas, tokens e biometria", "Tipos de malware"] ["https://www.youtube.com/watch?v=oflB6OqccbY", "https://www.youtube.com/watch?v=SdxQ3txtHnQ"]
        , Part "Defesa de redes" ["Firewalls", "IDS e honeypots"] ["https://www.youtube.com/watch?v=TbjhWIhLQDU", "https://www.youtube.com/watch?v=U6O5nuWkIkk"]
        , Part "Nuvem e IoT" ["Segurança em nuvem", "Segurança em IoT"] ["https://www.youtube.com/watch?v=3sVoaU03ANI", "https://www.youtube.com/watch?v=8oFcjJi7mp8"]
        ]
      )
    , ( "inteligencia-artificial"
      , [ Part "Agentes" ["Agentes racionais", "Ambientes de tarefa e PEAS", "Tipos de agentes"] ["https://www.youtube.com/watch?v=ucoFLlasfIo", "https://www.youtube.com/watch?v=z173gTz8GWI", "https://www.youtube.com/watch?v=VTvwxylnOPo", "https://www.youtube.com/watch?v=Ia4vG61TDOI", "https://www.youtube.com/watch?v=HLiUGes6_gw"]
        , Part "Busca cega" ["Formulação de problemas de busca", "Busca em largura e em profundidade", "Busca de custo uniforme"] ["https://www.youtube.com/watch?v=v_BsEpQ46do", "https://www.youtube.com/watch?v=flvL6LS1wK0", "https://www.youtube.com/watch?v=t6H3Djp2c2k", "https://www.youtube.com/watch?v=zbwWd_gfRiE", "https://www.youtube.com/watch?v=UItr20UWd48", "https://www.youtube.com/watch?v=AkdCKN2YAPU", "https://www.youtube.com/watch?v=KgHq64w0jVI"]
        , Part "Busca informada" ["Heurísticas", "Busca gulosa e A*", "Subida de encosta e têmpera simulada"] ["https://www.youtube.com/watch?v=yq8Itg-dFhU", "https://www.youtube.com/watch?v=BYKgG_5-aJ0", "https://www.youtube.com/watch?v=Wg-8mG6q9gE", "https://www.youtube.com/watch?v=esimOd-lKN4", "https://www.youtube.com/watch?v=ieILSPm1MSo"]
        , Part "Jogos" ["Busca competitiva", "Minimax e poda alfa-beta"] ["https://www.youtube.com/watch?v=_zvWrOaxC8Q", "https://www.youtube.com/watch?v=s4bMDrH_zKU", "https://www.youtube.com/watch?v=yki9DpPCXCQ"]
        , Part "Lógica" ["Agentes baseados em conhecimento", "O mundo do Wumpus", "Lógica proposicional e inferência"] ["https://www.youtube.com/watch?v=4RJGzTrGj80", "https://www.youtube.com/watch?v=ycJoMXXtsRo", "https://www.youtube.com/watch?v=GXpuasDo8mo", "https://www.youtube.com/watch?v=t_bTU7OqmnA", "https://www.youtube.com/watch?v=R3t-8ZG6Ubs", "https://www.youtube.com/watch?v=PjM4aPmOaUo", "https://www.youtube.com/watch?v=JuFlUOUSv9s", "https://www.youtube.com/watch?v=0LyUnu-_3qQ"]
        , Part "Incerteza" ["Probabilidade e inferência", "Redes bayesianas", "Classificador Naive Bayes"] ["https://www.youtube.com/watch?v=v016hvX8DHw", "https://www.youtube.com/watch?v=AH5S4YASeh0", "https://www.youtube.com/watch?v=wZhz1xSsRCw", "https://www.youtube.com/watch?v=aDlp4JloXbM", "https://www.youtube.com/watch?v=BjzX5LZCBmg"]
        , Part "Redes neurais" ["Neurônio artificial e topologias", "Perceptron multicamadas"] ["https://www.youtube.com/watch?v=q06j-AQVfBU", "https://www.youtube.com/watch?v=ix36Pr0yqaM", "https://www.youtube.com/watch?v=qHb6OujugkE", "https://www.youtube.com/watch?v=YNaAKmUy9FI"]
        , Part "Mais práticas" ["Lógica fuzzy", "Regressão com redes neurais", "Algoritmos genéticos"] ["https://www.youtube.com/watch?v=EnfSJZU4MCU", "https://www.youtube.com/watch?v=buUX9xyQdGY", "https://www.youtube.com/watch?v=Trbjlxma_PE"]
        ]
      )
    , ( "machine-learning"
      , [ Part "Predição" ["Elementos de um problema de predição", "Risco e overfitting"] ["https://www.youtube.com/watch?v=DayjLIje9to", "https://www.youtube.com/watch?v=q2wb4tvEwpw", "https://www.youtube.com/watch?v=QfpW4ZEiGLg"]
        , Part "Seleção de modelos" ["Validação cruzada e data-splitting", "Lasso e seleção de variáveis"] ["https://www.youtube.com/watch?v=_UaAxnzkRkA", "https://www.youtube.com/watch?v=J6J2eQWIYYI", "https://www.youtube.com/watch?v=NP9mVewUVSw"]
        , Part "Regressão" ["KNN e regressão polinomial", "Árvores e florestas aleatórias", "Redes neurais e deep learning", "Interpretabilidade"] ["https://www.youtube.com/watch?v=p7tQ_cqfLBk", "https://www.youtube.com/watch?v=80hT0_8LTGU", "https://www.youtube.com/watch?v=b73pxvFvTV0", "https://www.youtube.com/watch?v=12OkqR9FdA8"]
        , Part "Classificação" ["Métricas de classificação", "Dados desbalanceados", "Naive Bayes e análise discriminante"] ["https://www.youtube.com/watch?v=8Gz7Bz_Cs5E", "https://www.youtube.com/watch?v=hIrJAG9hp0g", "https://www.youtube.com/watch?v=LUtkIamL6sw", "https://www.youtube.com/watch?v=1UQ6jhH10Iw"]
        , Part "Textos e kernels" ["Representação de textos e imagens", "Truque do kernel"] ["https://www.youtube.com/watch?v=hS8yMYS36ko", "https://www.youtube.com/watch?v=97b3vLMBcuc"]
        , Part "Não supervisionado" ["Regras de associação", "Redução de dimensionalidade", "K-médias e agrupamento hierárquico"] ["https://www.youtube.com/watch?v=S1Jey3_SmfU", "https://www.youtube.com/watch?v=X3qpViqVs6I", "https://www.youtube.com/watch?v=1PFlutsdjGM"]
        , Part "Tópicos extras" ["Penalização", "Espaços RKHS"] ["https://www.youtube.com/watch?v=CVwVTJ3JW7c", "https://www.youtube.com/watch?v=vhXfUj0Wy3k"]
        ]
      )
    , ( "sistemas-distribuidos"
      , [ Part "Introdução" ["O que é um sistema distribuído", "Objetivos de projeto", "Desafios de escalabilidade e falhas"] ["https://www.youtube.com/watch?v=hE9ksH4kOlQ", "https://www.youtube.com/watch?v=7_xbEjy7p7k", "https://www.youtube.com/watch?v=I1ASeoh3TeU", "https://www.youtube.com/watch?v=Hmj7cIu63p4"]
        , Part "Arquitetura" ["Tipos de sistemas distribuídos", "Estilos de arquitetura", "Cliente-servidor e peer-to-peer"] ["https://www.youtube.com/watch?v=ObauyAwmz4I", "https://www.youtube.com/watch?v=s-KtV8WsxDE", "https://www.youtube.com/watch?v=jebtzqza-oM"]
        , Part "Comunicação" ["Comunicação entre processos", "Chamada remota de procedimentos (RPC)"] ["https://www.youtube.com/watch?v=ZPuvCrSL4_E", "https://www.youtube.com/watch?v=ud34nSwkXaw"]
        , Part "Nomeação" ["Sistemas de nomes", "Tabelas hash distribuídas (DHT)", "Funcionamento do DNS"] ["https://www.youtube.com/watch?v=WG054hAjMsU", "https://www.youtube.com/watch?v=GQFRJdruWQ0", "https://www.youtube.com/watch?v=-ZkdcdrrSh8"]
        , Part "Tempo" ["Sincronização de relógios físicos", "Relógios lógicos de Lamport e vetoriais"] ["https://www.youtube.com/watch?v=PvHdCDzr-LA", "https://www.youtube.com/watch?v=xK0K3RY5xco"]
        , Part "Coordenação" ["Exclusão mútua distribuída", "Algoritmos de eleição de líder"] ["https://www.youtube.com/watch?v=d8a7852TUsw", "https://www.youtube.com/watch?v=hVdBOhJtEzI"]
        , Part "Replicação" ["Modelos de consistência", "Protocolos de replicação"] ["https://www.youtube.com/watch?v=totXTVGvlzM"]
        ]
      )
    , ( "metodos-numericos"
      , [ Part "Ponto flutuante" ["Representação de números no computador", "Erros de arredondamento e truncamento"] ["https://www.youtube.com/watch?v=OXPKrTqAXuw", "https://www.youtube.com/watch?v=FeTKNRqsPbc", "https://www.youtube.com/watch?v=ZKc78kanK40", "https://www.youtube.com/watch?v=lqcJtfXK62o"]
        , Part "Zeros de funções" ["Método da bisseção", "Método de Newton", "Critérios de parada"] ["https://www.youtube.com/watch?v=8al9UeWF8j4", "https://www.youtube.com/watch?v=sGXFOT1S3eo", "https://www.youtube.com/watch?v=Lgmul9a5AMI", "https://www.youtube.com/watch?v=TvQJFWf0Qww", "https://www.youtube.com/watch?v=CqcxBdBBujQ"]
        , Part "Sistemas lineares" ["Eliminação de Gauss", "Decomposição LU", "Métodos iterativos"] ["https://www.youtube.com/watch?v=vRJayykAagY", "https://www.youtube.com/watch?v=23bb6z0HvT4", "https://www.youtube.com/watch?v=dK83KQ3rtFY", "https://www.youtube.com/watch?v=MV7aJ6o5M_M", "https://www.youtube.com/watch?v=VaesZaja8JM", "https://www.youtube.com/watch?v=Hq98guOul60"]
        , Part "Interpolação" ["Polinômio de Lagrange", "Diferenças divididas de Newton", "Erro de interpolação"] ["https://www.youtube.com/watch?v=jER8-xIKdfQ", "https://www.youtube.com/watch?v=QJOqYGBSniM", "https://www.youtube.com/watch?v=sod4AcGrMN0", "https://www.youtube.com/watch?v=OJnHtKFjZcw", "https://www.youtube.com/watch?v=7OYA1bTlpxI", "https://www.youtube.com/watch?v=v5XnTUSBmBs"]
        , Part "Quadrados mínimos" ["Ajuste de curvas", "Equações normais"] ["https://www.youtube.com/watch?v=zcfurWjNnWI", "https://www.youtube.com/watch?v=ts3PhGfLTXA", "https://www.youtube.com/watch?v=p27B2fszXIk"]
        , Part "Integração numérica" ["Regra dos trapézios", "Regra de Simpson", "Revisão dos métodos"] ["https://www.youtube.com/watch?v=DJjr6t8nKaE", "https://www.youtube.com/watch?v=oCoRt4p717M", "https://www.youtube.com/watch?v=la-F_w5v2t0", "https://www.youtube.com/watch?v=xZ9KmTdUQhk"]
        ]
      )
    , ( "etica-e-privacidade"
      , [ Part "Profissão" ["Formação em computação", "Regulamentação da profissão", "Ética profissional"] ["https://www.youtube.com/watch?v=p0vktBZdzao", "https://www.youtube.com/watch?v=NF1rFr1gpd0", "https://www.youtube.com/watch?v=gtO20bGQgbY"]
        , Part "Diversidade" ["Gênero e tecnologia", "Mulheres na computação"] ["https://www.youtube.com/watch?v=YiOpkj_pMws", "https://www.youtube.com/watch?v=zbMXPXeCPG8"]
        , Part "Tecnologia e sociedade" ["Impactos sociais das novas tecnologias", "Cidades inteligentes"] ["https://www.youtube.com/watch?v=wWslvRe-mR0", "https://www.youtube.com/watch?v=tYCJwMB5dHk"]
        , Part "Sustentabilidade" ["Computação sustentável", "Lixo eletrônico"] ["https://www.youtube.com/watch?v=qnlEBlXi1v0", "https://www.youtube.com/watch?v=TwnbBJPce5g", "https://www.youtube.com/watch?v=hAhFaKvw4e4"]
        , Part "Acessibilidade" ["Acessibilidade digital", "Tecnologias assistivas"] ["https://www.youtube.com/watch?v=Av71Ixmk_KI", "https://www.youtube.com/watch?v=Wn961Gr0deY"]
        , Part "Propriedade intelectual" ["Direitos autorais e patentes", "Licenças de software", "Software livre no Brasil"] ["https://www.youtube.com/watch?v=NmUEXqVEZDs", "https://www.youtube.com/watch?v=CMWMtD8JV4E", "https://www.youtube.com/watch?v=ys0bTJFrccI", "https://www.youtube.com/watch?v=E8a6avKhZgA"]
        , Part "Ética e IA" ["Vieses em algoritmos", "Responsabilidade em inteligência artificial"] ["https://www.youtube.com/watch?v=p4QwU2Y5JGE", "https://www.youtube.com/watch?v=Y-Dz8z3CgEQ"]
        ]
      )
    , ( "projeto-final"
      , [ Part "Pesquisa científica" ["O que é pesquisa científica", "Princípios do método científico"] ["https://www.youtube.com/watch?v=7uFgLMqYMj0", "https://www.youtube.com/watch?v=ddgIon2LEVQ"]
        , Part "Problema e plano" ["Definição do problema de pesquisa", "Planejamento do projeto"] ["https://www.youtube.com/watch?v=qb-GWBrZ0XA"]
        , Part "Teoria" ["Revisão bibliográfica", "Uso de referências"] ["https://www.youtube.com/watch?v=_Y6orSalq80"]
        , Part "Dados" ["Coleta de dados e informações", "Análise e interpretação de resultados"] ["https://www.youtube.com/watch?v=IuRvyMKwR9w", "https://www.youtube.com/watch?v=6ieulJ6V4xQ"]
        , Part "Conclusão" ["Conclusão do projeto de pesquisa", "Apresentação dos resultados"] ["https://www.youtube.com/watch?v=ypEOLAGsqs0"]
        ]
      )
    , ( "carreira-e-entrevistas"
      , [ Part "Plano de carreira" ["Plano para a primeira vaga", "Passos para entrar na área"] ["https://www.youtube.com/watch?v=tgunKT1M3sI", "https://www.youtube.com/watch?v=PaNoWNgwnd0", "https://www.youtube.com/watch?v=SV7hAHihfEM"]
        , Part "Diferencial" ["Projetos que mostram experiência", "Como se destacar como iniciante"] ["https://www.youtube.com/watch?v=StrqrGbMVGk", "https://www.youtube.com/watch?v=5XG4fiV2Aq0", "https://www.youtube.com/watch?v=yVk4pLC4V5Q"]
        , Part "Currículo e LinkedIn" ["Currículo de TI", "Perfil no LinkedIn", "Busca de vagas"] ["https://www.youtube.com/watch?v=ZoX1b6FoOLQ", "https://www.youtube.com/watch?v=Swxq_vQ27rQ", "https://www.youtube.com/watch?v=rYav_NmD7zc"]
        , Part "Estágio" ["Processos seletivos de estágio", "Primeiro estágio em empresa grande"] ["https://www.youtube.com/watch?v=EPyL87qLh60", "https://www.youtube.com/watch?v=yb8ZBxfOrzg"]
        , Part "Entrevistas" ["Entrevista com RH", "Entrevista técnica", "O que as empresas avaliam"] ["https://www.youtube.com/watch?v=AeXPEwszHEo", "https://www.youtube.com/watch?v=RPdia_6mM1c", "https://www.youtube.com/watch?v=TVhUVT5iSFA"]
        ]
      )
    , ( "haskell-basico"
      , [ Part "Paradigmas" ["Paradigmas de programação", "Paradigma funcional"] ["https://www.youtube.com/watch?v=CzGSaXbPFRA", "https://www.youtube.com/watch?v=T980iXAlWAY"]
        , Part "Cálculo lambda" ["Cálculo lambda", "Programação com lambdas", "Combinador Y"] ["https://www.youtube.com/watch?v=AG0LtzDQrZ0", "https://www.youtube.com/watch?v=a32y4ma10x4", "https://www.youtube.com/watch?v=yHDdRy2bWZE"]
        , Part "Haskell básico" ["Tipos básicos e assinaturas", "Guards e pattern matching", "Listas e recursão", "Testes com QuickCheck"] ["https://www.youtube.com/watch?v=rrBMYho3frs", "https://www.youtube.com/watch?v=WUGlBL9Fagw", "https://www.youtube.com/watch?v=dS5qmvxI7Us", "https://www.youtube.com/watch?v=u5b75ENDpdY", "https://www.youtube.com/watch?v=SNgTSnYjQHo", "https://www.youtube.com/watch?v=B7OcmmL4ous", "https://www.youtube.com/watch?v=bJg0fkvGdNQ", "https://www.youtube.com/watch?v=w1N9ecrABBA"]
        , Part "Alta ordem" ["Funções de alta ordem", "Foldr e foldl", "Composição de funções"] ["https://www.youtube.com/watch?v=TqLtexmxdko", "https://www.youtube.com/watch?v=tO-F4hYX7lg", "https://www.youtube.com/watch?v=nQoEbUpXIG4"]
        , Part "Tipos de dados" ["Tipos de dados algébricos", "Tipos recursivos", "Zippers", "Introdução a classes de tipos"] ["https://www.youtube.com/watch?v=Ii5uQ74daQI", "https://www.youtube.com/watch?v=u3TRRMQKnf8", "https://www.youtube.com/watch?v=xADDRW7LPgY", "https://www.youtube.com/watch?v=uAaIoauk7Jk", "https://www.youtube.com/watch?v=ir_qrcjVXEU", "https://www.youtube.com/watch?v=7HosJvLdeY0"]
        , Part "Classes de tipos" ["Monoid e Foldable", "Functor", "Applicative e Traversable"] ["https://www.youtube.com/watch?v=E_ng7pVl3SE", "https://www.youtube.com/watch?v=6e-C6ESOgg8", "https://www.youtube.com/watch?v=7SuH3ymEG9M", "https://www.youtube.com/watch?v=HgQ8p4V-53U", "https://www.youtube.com/watch?v=nowE1MWZcu8", "https://www.youtube.com/watch?v=DUmGOabTgnc", "https://www.youtube.com/watch?v=Rq1TOaROXnA", "https://www.youtube.com/watch?v=lqyaWEHBmiw", "https://www.youtube.com/watch?v=H7CatTDfyO0", "https://www.youtube.com/watch?v=3EneadBLko8"]
        , Part "Mônadas" ["Classe Monad", "Mônadas Maybe, Either e lista", "Reader, Writer e State", "Entrada e saída com IO"] ["https://www.youtube.com/watch?v=GTWZbeuOwb8", "https://www.youtube.com/watch?v=DTj0bFdo7Us", "https://www.youtube.com/watch?v=LUOvVPXvA9k", "https://www.youtube.com/watch?v=3CRqf13q7p4", "https://www.youtube.com/watch?v=JGPz38LoOwQ", "https://www.youtube.com/watch?v=rLkYB8Y2f-E", "https://www.youtube.com/watch?v=_yKJ2ft9Lg4", "https://www.youtube.com/watch?v=zsOFMbNPryM", "https://www.youtube.com/watch?v=1KKehjj4D1w"]
        , Part "Avaliação preguiçosa" ["Avaliação preguiçosa", "Listas infinitas"] ["https://www.youtube.com/watch?v=YjeLCT9h4Rk", "https://www.youtube.com/watch?v=YS1VH4fB2lY", "https://www.youtube.com/watch?v=A_x_gtdS6f0"]
        ]
      )
    , ( "redes-neurais"
      , [ Part "Fundamentos" ["Inteligência artificial e aprendizado de máquina", "Ideia do deep learning", "Regressões no Google Colab"] ["https://www.youtube.com/watch?v=bFKf3t15pJs", "https://www.youtube.com/watch?v=kjjwbYCjkpQ", "https://www.youtube.com/watch?v=CDpHsSa3L8o", "https://www.youtube.com/watch?v=vkkBINLcVhw", "https://www.youtube.com/watch?v=SMm76L7TfKk"]
        , Part "Redes neurais" ["Perceptron multicamadas", "Treinamento por gradiente", "Grafos computacionais e backpropagation"] ["https://www.youtube.com/watch?v=Q0A0d4Gx7QM", "https://www.youtube.com/watch?v=10jgK7IY_xM", "https://www.youtube.com/watch?v=TnYtcfKi7cg", "https://www.youtube.com/watch?v=KjPs2CsgVuc"]
        , Part "Convolucionais" ["Convolução e pooling", "Arquiteturas famosas de CNN", "Visualização de filtros"] ["https://www.youtube.com/watch?v=ozx5JcUFGTE", "https://www.youtube.com/watch?v=w0yPt2cxN0s", "https://www.youtube.com/watch?v=Rv0QY_Vlxjg", "https://www.youtube.com/watch?v=DY8dSO1NUvU"]
        , Part "Treinamento" ["Otimizadores", "Regularização", "Normalização e transferência de aprendizado"] ["https://www.youtube.com/watch?v=7hBYv8jcees", "https://www.youtube.com/watch?v=xnStaZlRvIo", "https://www.youtube.com/watch?v=krlRNK7PQYE", "https://www.youtube.com/watch?v=ZkH6xpQy_Ro"]
        , Part "Recorrentes" ["Redes neurais recorrentes", "LSTMs e GRUs", "Modelos seq2seq"] ["https://www.youtube.com/watch?v=RD35po6Ph1c", "https://www.youtube.com/watch?v=i2GGEt8tt7k", "https://www.youtube.com/watch?v=8M6Qnjyb3AY", "https://www.youtube.com/watch?v=wK8eSa091oA"]
        , Part "Transformers" ["Mecanismo de atenção", "Arquitetura transformer", "Aplicações de atenção"] ["https://www.youtube.com/watch?v=M6EUq9kxEBM", "https://www.youtube.com/watch?v=WEGbtANJF4Q", "https://www.youtube.com/watch?v=MkvYK9mq_2s"]
        ]
      )
    , ( "computacao-grafica"
      , [ Part "Fundamentos" ["Vetores, matrizes e produto escalar", "Pipeline gráfico de renderização", "Malhas de triângulos e modelagem 3D"] ["https://www.youtube.com/watch?v=AVSAesOiKYY", "https://www.youtube.com/watch?v=bC4vTYlxxpY", "https://www.youtube.com/watch?v=wH9qoJ5iRzg", "https://www.youtube.com/watch?v=pfuGQBVkb3M"]
        , Part "Transformações" ["Translação, rotação e escala em 2D e 3D", "Coordenadas homogêneas", "Sistemas de coordenadas de modelo, mundo e câmera"] ["https://www.youtube.com/watch?v=h_8jQjdlQQE", "https://www.youtube.com/watch?v=jdnPOs0ztyM", "https://www.youtube.com/watch?v=6_AQD8fwN-o"]
        , Part "Projeções" ["Projeção perspectiva e ortográfica", "Divisão por w com a biblioteca GLM"] ["https://www.youtube.com/watch?v=Cd-jmrEKW4k", "https://www.youtube.com/watch?v=uyYLdDXoVCI"]
        , Part "Rasterização" ["Rasterização de linhas", "Rasterização de triângulos", "Clipping e descarte de faces"] ["https://www.youtube.com/watch?v=NuKhTpC3rLQ", "https://www.youtube.com/watch?v=0NOFJnn3IMk", "https://www.youtube.com/watch?v=Wdm47oB0UKw"]
        , Part "Curvas e iluminação" ["Curvas e superfícies paramétricas", "Modelos de cor", "Modelos de iluminação local"] ["https://www.youtube.com/watch?v=e1g_z696aG8", "https://www.youtube.com/watch?v=g7Byl6pWlzE", "https://www.youtube.com/watch?v=44cTddXlc2s"]
        , Part "Texturas e animação" ["Mapeamento de texturas", "Aplicações de texturas em cenas", "Noções de animação"] ["https://www.youtube.com/watch?v=89TyBovmIZU", "https://www.youtube.com/watch?v=BsAOnFGJ2OA", "https://www.youtube.com/watch?v=GdbzqEFF3G4"]
        , Part "Iluminação global" ["Iluminação global e traçado de raios"] ["https://www.youtube.com/watch?v=4vhUoQs9Cwg", "https://www.youtube.com/watch?v=82P0sHxxIrI"]
        ]
      )
    , ( "jogos-digitais"
      , [ Part "Primeiros passos" ["Instalação da Godot e estrutura do projeto", "Movimento do jogador com física de pulo", "Animações com AnimatedSprite2D", "Câmera seguindo o jogador"] ["https://www.youtube.com/watch?v=O7R87B_xCs8", "https://www.youtube.com/watch?v=S_SygFSQRE8", "https://www.youtube.com/watch?v=Tk-pI6yO1Fw", "https://www.youtube.com/watch?v=IftDRm7PiYY", "https://www.youtube.com/watch?v=EUvb_WsarDY", "https://www.youtube.com/watch?v=HOpf2jmSHYc"]
        , Part "Cenário" ["Tile maps com colisão", "Fundo com efeito de paralaxe", "Tiles animados"] ["https://www.youtube.com/watch?v=cdLzd30vXmA", "https://www.youtube.com/watch?v=C_inHtA5P_U", "https://www.youtube.com/watch?v=UY-S2_wEVvY", "https://www.youtube.com/watch?v=RquxWcmRPg8", "https://www.youtube.com/watch?v=Q-4Y1EaAlp8", "https://www.youtube.com/watch?v=yrIgnn89bhU", "https://www.youtube.com/watch?v=xrUNAy-EEP0", "https://www.youtube.com/watch?v=rQZE9GYvklI"]
        , Part "Fases" ["Câmera com script e grupos", "Detecção do fim da fase", "Troca de cena entre fases"] ["https://www.youtube.com/watch?v=pJguv5-fCWc", "https://www.youtube.com/watch?v=3zlAFfaw0KM", "https://www.youtube.com/watch?v=hrB6jLU14cc", "https://www.youtube.com/watch?v=2iP-SJ8bh4o", "https://www.youtube.com/watch?v=TrO8LbGT_jA"]
        , Part "Máquina de estados" ["Máquina de estados do jogador", "Pulo duplo, queda e deslize", "Aceleração e desaceleração suaves"] ["https://www.youtube.com/watch?v=CU-0wcJpuxA", "https://www.youtube.com/watch?v=5t4LwaE5q6o", "https://www.youtube.com/watch?v=RnOuFTQBrQY", "https://www.youtube.com/watch?v=R8F9iIipI3I", "https://www.youtube.com/watch?v=BX3JpVAADvk", "https://www.youtube.com/watch?v=xtkLuvVqQRc", "https://www.youtube.com/watch?v=kKH2LRUKcXo"]
        , Part "Inimigos" ["Colisão entre jogador e inimigo", "Inteligência simples com RayCast2D", "Projéteis e uso correto do delta", "Hitbox e dano"] ["https://www.youtube.com/watch?v=Hkg5-y0AOiY", "https://www.youtube.com/watch?v=cwTIynVpKzA", "https://www.youtube.com/watch?v=sHpY8OPdndE", "https://www.youtube.com/watch?v=2eAQsPM_GsY", "https://www.youtube.com/watch?v=FzCXKg-pXAM", "https://www.youtube.com/watch?v=pJoPh9DWZSs", "https://www.youtube.com/watch?v=Ysi9BxRsQNc", "https://www.youtube.com/watch?v=N-fVOegoTVo"]
        , Part "Mecânicas avançadas" ["Wall jump e limites da fase", "Física de nado debaixo da água", "Plataformas móveis e que quebram"] ["https://www.youtube.com/watch?v=ajOXlGimU3A", "https://www.youtube.com/watch?v=m1jf80ez24s", "https://www.youtube.com/watch?v=dbcszxhurPk", "https://www.youtube.com/watch?v=ZWQ0w47demA", "https://www.youtube.com/watch?v=_k7trVZRsBw", "https://www.youtube.com/watch?v=Ea6ezXauloU", "https://www.youtube.com/watch?v=3kgZoJWs32Q", "https://www.youtube.com/watch?v=1f1lULBF2e4", "https://www.youtube.com/watch?v=WRsu17Yeet4", "https://www.youtube.com/watch?v=vrS1drLwXRU"]
        ]
      )
    , ( "aplicacoes-front-end"
      , [ Part "Fundamentos" ["JSX e criação de componentes", "Props entre componentes", "Estilos com CSS Modules"] ["https://www.youtube.com/watch?v=FXqX7oof0I4", "https://www.youtube.com/watch?v=Jg6JaEjovJk", "https://www.youtube.com/watch?v=9iKNxnFJY_Q", "https://www.youtube.com/watch?v=-wrsG0IGc-M", "https://www.youtube.com/watch?v=ZLtBdpwg8tI", "https://www.youtube.com/watch?v=20hlPRPVMoU", "https://www.youtube.com/watch?v=2cNLJlbudPU", "https://www.youtube.com/watch?v=hcp1LqP2OCE"]
        , Part "Estado e eventos" ["Eventos e useState", "Renderização condicional e de listas", "Elevação de estado", "Rotas com React Router"] ["https://www.youtube.com/watch?v=uqmRi4JXk3s", "https://www.youtube.com/watch?v=keEUn64Ceig", "https://www.youtube.com/watch?v=obUEByaiwtY", "https://www.youtube.com/watch?v=7ewepbLCvHc", "https://www.youtube.com/watch?v=yEhuRXccoGE", "https://www.youtube.com/watch?v=01Gj6i2wlS4", "https://www.youtube.com/watch?v=eJ8W3l371Jg", "https://www.youtube.com/watch?v=ZC8Bqa2AKyY"]
        , Part "Estrutura do projeto" ["Organização de pastas e layout", "Navbar, footer e páginas", "Formulários componentizados"] ["https://www.youtube.com/watch?v=OinwLJg8k88", "https://www.youtube.com/watch?v=QGoAigY0y54", "https://www.youtube.com/watch?v=yBWOIq_1i_Y", "https://www.youtube.com/watch?v=WzLEISV2wa0", "https://www.youtube.com/watch?v=IO5cQagjhYk", "https://www.youtube.com/watch?v=jMmnXL64kqs", "https://www.youtube.com/watch?v=dZtuJ2Ns7q8"]
        , Part "API e dados" ["Requisições a uma API com fetch", "Efeitos com useEffect", "Mensagens e loader de carregamento"] ["https://www.youtube.com/watch?v=KCcSzv1RmuI", "https://www.youtube.com/watch?v=gIWmB3EV4Bo", "https://www.youtube.com/watch?v=UihbmA0pTCE", "https://www.youtube.com/watch?v=p9sXaDSOJ5k", "https://www.youtube.com/watch?v=bTIncEaBvEY", "https://www.youtube.com/watch?v=CG_rFXX1o98", "https://www.youtube.com/watch?v=614dYjgtjMM"]
        , Part "Edição e serviços" ["Página de edição com parâmetros de rota", "CRUD completo de projetos e serviços"] ["https://www.youtube.com/watch?v=fKJlHy81JCE", "https://www.youtube.com/watch?v=aeXMIq8t4AM", "https://www.youtube.com/watch?v=SqdiaUamYX8", "https://www.youtube.com/watch?v=M18rC4ceYsM", "https://www.youtube.com/watch?v=2HN9n8lrfQk", "https://www.youtube.com/watch?v=B9fGJ8EY-Ow", "https://www.youtube.com/watch?v=tiQ1hH8i6OQ", "https://www.youtube.com/watch?v=fg_RYCSi288"]
        , Part "React Router 6" ["Migração para o React Router 6", "Novos recursos de navegação"] ["https://www.youtube.com/watch?v=q-xNgSgIoFA", "https://www.youtube.com/watch?v=IC71Y214Xcc"]
        ]
      )
    , ( "apps-para-celular"
      , [ Part "Fundamentos" ["Expo ou React Native puro", "Apps nativos e híbridos", "Estrutura de um projeto Expo"] ["https://www.youtube.com/watch?v=6hEX0VUtslk", "https://www.youtube.com/watch?v=VWPsC-JgKVM", "https://www.youtube.com/watch?v=xNJ__Y32ZOk", "https://www.youtube.com/watch?v=ZIqWv146MBM", "https://www.youtube.com/watch?v=ngPsgNmYi1I", "https://www.youtube.com/watch?v=z-UsP24WZ1E", "https://www.youtube.com/watch?v=3iXMMCEKGKY"]
        , Part "Componentes" ["Componentes, props e eventos", "Estado com useState", "Listas com ScrollView e FlatList", "Estilização com StyleSheet e NativeWind"] ["https://www.youtube.com/watch?v=n2oEfYm09mc", "https://www.youtube.com/watch?v=KCKV7oDazJ0", "https://www.youtube.com/watch?v=XVAM7kL0Cz4", "https://www.youtube.com/watch?v=W_J_koT32Z8", "https://www.youtube.com/watch?v=mPqf_pDcaK4", "https://www.youtube.com/watch?v=WtnfJq3MjT0", "https://www.youtube.com/watch?v=052p4J0EnXw", "https://www.youtube.com/watch?v=IUsM7nl89Bo"]
        , Part "Navegação" ["React Navigation entre telas", "Parâmetros tipados entre telas"] ["https://www.youtube.com/watch?v=537gG65zVus", "https://www.youtube.com/watch?v=6fwBdwm27ls", "https://www.youtube.com/watch?v=6cO-7bBTYiE", "https://www.youtube.com/watch?v=0DPP8qfZf4o"]
        , Part "Interface" ["Tokens de cores e fontes customizadas", "Componentes de header, input e botão"] ["https://www.youtube.com/watch?v=qVwX1y62NG0", "https://www.youtube.com/watch?v=cUEIm-yKUUw", "https://www.youtube.com/watch?v=1fxL6lhxz1Y", "https://www.youtube.com/watch?v=YEQLvAo86P0", "https://www.youtube.com/watch?v=TvsfX1rRsxA", "https://www.youtube.com/watch?v=APBMUTQC_4o", "https://www.youtube.com/watch?v=yDTEEe1FdoQ"]
        , Part "Dados e formulários" ["Async Storage para salvar dados", "Formulários e seletor de data"] ["https://www.youtube.com/watch?v=z7dOojTckYY", "https://www.youtube.com/watch?v=2lD2Vef4aOE", "https://www.youtube.com/watch?v=KtWaatX-OxQ", "https://www.youtube.com/watch?v=GPlSSSpxy3c", "https://www.youtube.com/watch?v=F4Gkg4-jPzA", "https://www.youtube.com/watch?v=tRdtmUZO9_A", "https://www.youtube.com/watch?v=I3EufflAVxU"]
        , Part "Lista completa" ["Listagem dinâmica de registros", "Edição e exclusão de itens", "Formatação de datas"] ["https://www.youtube.com/watch?v=JLJNbE3oOg4", "https://www.youtube.com/watch?v=0U76_CfSTEI", "https://www.youtube.com/watch?v=1HHQ4ly8BFk", "https://www.youtube.com/watch?v=86R7cswQy_k", "https://www.youtube.com/watch?v=18JPM_hTIJI", "https://www.youtube.com/watch?v=M6-eDFOsAyQ"]
        ]
      )
    , ( "nuvem-e-conteineres"
      , [ Part "Contêineres" ["Contêineres e Docker", "Imagens interativas e com Dockerfile", "Registries como Docker Hub e ACR"] ["https://www.youtube.com/watch?v=jTHQPdUkG8g", "https://www.youtube.com/watch?v=YAFtP3I2BTE", "https://www.youtube.com/watch?v=q3i-BTz45qs", "https://www.youtube.com/watch?v=1gUqvN-POlU", "https://www.youtube.com/watch?v=YsVzeGZLXn8", "https://www.youtube.com/watch?v=T8_dWFxXJKA", "https://www.youtube.com/watch?v=fXNuf1s9rTQ", "https://www.youtube.com/watch?v=q7Zgw8V181Q", "https://www.youtube.com/watch?v=YqpLNSLJDyE", "https://www.youtube.com/watch?v=hZJjTsjBSQs", "https://www.youtube.com/watch?v=Y4ycVGlVusE"]
        , Part "Primeiro deploy" ["Cluster gerenciado no AKS", "Workloads e manifestos YAML", "Publicação da aplicação no cluster"] ["https://www.youtube.com/watch?v=ODgkqYy0UK0", "https://www.youtube.com/watch?v=lXwlYr5PfDk", "https://www.youtube.com/watch?v=uxDThDcrciA", "https://www.youtube.com/watch?v=etitTcondhg", "https://www.youtube.com/watch?v=nwoLxty6HYc", "https://www.youtube.com/watch?v=2i0W1mb_B1U"]
        , Part "Rede" ["Services e Ingress", "Ingress controllers e domínios", "Port forward para testes locais"] ["https://www.youtube.com/watch?v=yRt_PwsakgY", "https://www.youtube.com/watch?v=_3xanq7DJ68", "https://www.youtube.com/watch?v=N2mNmBbSVjE", "https://www.youtube.com/watch?v=mhvXo8P-oh4", "https://www.youtube.com/watch?v=jD4kVTD-bus", "https://www.youtube.com/watch?v=wIBBmBDXQHg", "https://www.youtube.com/watch?v=mKYpENhmQm4"]
        , Part "Configuração" ["Namespaces e RBAC", "Secrets e ConfigMaps"] ["https://www.youtube.com/watch?v=uFuWAD-pAj0", "https://www.youtube.com/watch?v=VoGUBm02W5s", "https://www.youtube.com/watch?v=2Z2o_v2t_iQ", "https://www.youtube.com/watch?v=E3UtndXcdGI", "https://www.youtube.com/watch?v=Dq-Ea4hdGvk", "https://www.youtube.com/watch?v=qp8rIqL1tMg"]
        , Part "Helm" ["Charts e releases do Helm", "Templates e repositório de charts"] ["https://www.youtube.com/watch?v=HdY-4usu1GE", "https://www.youtube.com/watch?v=cICoBOtVZ_E", "https://www.youtube.com/watch?v=ZVW8ItlhbAg", "https://www.youtube.com/watch?v=xWA8AXQdCcQ", "https://www.youtube.com/watch?v=TCv-bCpHvZY", "https://www.youtube.com/watch?v=l2Z1Qt2cnv0", "https://www.youtube.com/watch?v=Mo_l6iuHQeg", "https://www.youtube.com/watch?v=TyJtaf2mx8M"]
        , Part "Escalabilidade" ["Escala manual e autoscaling de pods", "Autoscaling do cluster"] ["https://www.youtube.com/watch?v=bRT6Obpx818", "https://www.youtube.com/watch?v=_pA3A1dTGIw", "https://www.youtube.com/watch?v=RYmNuQskFOs", "https://www.youtube.com/watch?v=A9C1cTd0Jxg", "https://www.youtube.com/watch?v=cmHjhIYHl74", "https://www.youtube.com/watch?v=AnOZLFLqViA"]
        ]
      )
    , ( "criptografia"
      , [ Part "Fundamentos" ["Objetivos da segurança da informação", "Sistemas criptográficos e definições", "Criptoanálise e força bruta"] ["https://www.youtube.com/watch?v=KZC7vQOTuEw", "https://www.youtube.com/watch?v=WQs6Ik-vZCU", "https://www.youtube.com/watch?v=G--UzTMvtzw"]
        , Part "Cifras clássicas" ["Substituição, transposição e rotores", "Cifras de bloco e rede de Feistel"] ["https://www.youtube.com/watch?v=w69FbXiiA-c", "https://www.youtube.com/watch?v=CPJCP8L-oNo"]
        , Part "DES e AES" ["Estrutura e função F do DES", "Rodadas e subchaves do AES", "Modos de operação ECB, CBC e CFB"] ["https://www.youtube.com/watch?v=vG0K2j9eZRU", "https://www.youtube.com/watch?v=B7jTXVCtX08", "https://www.youtube.com/watch?v=BxNBHs0mxns", "https://www.youtube.com/watch?v=4eXqr-w0PbU", "https://www.youtube.com/watch?v=B2iZRg33jcA"]
        , Part "Chave pública" ["Princípios da criptografia assimétrica", "Algoritmo RSA e sua matemática"] ["https://www.youtube.com/watch?v=MsoqnWQHtiM", "https://www.youtube.com/watch?v=T6f1QH5lh6A"]
        , Part "Hash e MAC" ["Propriedades das funções de hash", "Integridade e autenticação com MAC"] ["https://www.youtube.com/watch?v=nUAWSGy4_2E", "https://www.youtube.com/watch?v=2bdzy5M9H4Q"]
        , Part "Protocolos" ["Assinaturas digitais e certificados", "Infraestrutura de chaves públicas", "Funcionamento do SSL/TLS"] ["https://www.youtube.com/watch?v=lOnqq-H9VYI", "https://www.youtube.com/watch?v=BFRLrfej9T0"]
        ]
      )
    , ( "calculo-varias-variaveis"
      , [ Part "Curvas" ["Funções com valores vetoriais", "Comprimento de arco e curvatura"] ["https://www.youtube.com/watch?v=BGRQtzMd0CY", "https://www.youtube.com/watch?v=JXN9hLF1W3A", "https://www.youtube.com/watch?v=NcpjX0PIm7c"]
        , Part "Derivadas parciais" ["Limites e continuidade em várias variáveis", "Derivadas parciais e plano tangente", "Regra da cadeia", "Derivada direcional e gradiente"] ["https://www.youtube.com/watch?v=mcPWBJt08XM", "https://www.youtube.com/watch?v=m3DYHcwn9-4", "https://www.youtube.com/watch?v=6_A6VNV-GiA", "https://www.youtube.com/watch?v=RRdNroVGdGU", "https://www.youtube.com/watch?v=qILe9VGy0Fw", "https://www.youtube.com/watch?v=WxDPItNIxdE"]
        , Part "Otimização" ["Máximos e mínimos", "Multiplicadores de Lagrange"] ["https://www.youtube.com/watch?v=wZsR9L9Enkg", "https://www.youtube.com/watch?v=RuJHsfYPIg4"]
        , Part "Integrais duplas" ["Teorema de Fubini", "Integrais duplas em coordenadas polares", "Aplicações de integrais duplas"] ["https://www.youtube.com/watch?v=72EPlBkWs1s", "https://www.youtube.com/watch?v=y7meUg_p_WY", "https://www.youtube.com/watch?v=-U6sepMMWZw", "https://www.youtube.com/watch?v=pinYTq14afw", "https://www.youtube.com/watch?v=MEkKuM0ZsVA"]
        , Part "Integrais triplas" ["Integrais triplas", "Coordenadas cilíndricas e esféricas", "Mudança de variáveis e jacobiano"] ["https://www.youtube.com/watch?v=NDUD3a0T1dg", "https://www.youtube.com/watch?v=gmqsGla37z0", "https://www.youtube.com/watch?v=kbLDuhvGmzk"]
        , Part "Campos vetoriais" ["Integrais de linha", "Teorema fundamental das integrais de linha", "Teorema de Green", "Rotacional e divergência"] ["https://www.youtube.com/watch?v=1s7Fh86dOM0", "https://www.youtube.com/watch?v=WAgNalGNoc8", "https://www.youtube.com/watch?v=iRhuT1YflI0", "https://www.youtube.com/watch?v=_OC_yjX2MpM", "https://www.youtube.com/watch?v=yAEf3QQQ6bw"]
        , Part "Superfícies" ["Superfícies paramétricas e integrais de superfície", "Teoremas de Stokes e da divergência"] ["https://www.youtube.com/watch?v=kJWZvWogVns", "https://www.youtube.com/watch?v=Oq7xjvXc7sY", "https://www.youtube.com/watch?v=dkZ9UntbdL8", "https://www.youtube.com/watch?v=FbaHinL0oHQ"]
        ]
      )
    , ( "ciencia-de-dados"
      , [ Part "Panorama" ["O que faz um cientista de dados", "Ciência de dados na Indústria 4.0", "Mercado profissional"] ["https://www.youtube.com/watch?v=z6jbqkmshig", "https://www.youtube.com/watch?v=mHKgXOJZgAw", "https://www.youtube.com/watch?v=NT8Ygf_Q1KQ"]
        , Part "Ferramentas" ["Jupyter Notebook e Google Colab", "Arrays com NumPy", "DataFrames com Pandas", "Gráficos com Matplotlib e Seaborn"] ["https://www.youtube.com/watch?v=ZC8bfSZLl80", "https://www.youtube.com/watch?v=N0J4Cqn43t8", "https://www.youtube.com/watch?v=zHlJY0xuu8M", "https://www.youtube.com/watch?v=J4iwm0r2iwo"]
        , Part "Coleta de dados" ["Web scraping", "Leitura e escrita de arquivos"] ["https://www.youtube.com/watch?v=WUOgfssS1cg", "https://www.youtube.com/watch?v=a8naV01S8ho"]
        , Part "Preparação" ["Processo KDD e análise exploratória", "Limpeza e pré-processamento de dados"] ["https://www.youtube.com/watch?v=pNT304aI4uU", "https://www.youtube.com/watch?v=pbksL5cpeSk", "https://www.youtube.com/watch?v=8VwLb7M-5-g"]
        , Part "Machine learning" ["Conceitos de aprendizado de máquina", "Ética e privacidade", "KNN e avaliação de modelos"] ["https://www.youtube.com/watch?v=tKx8E8pW0P0", "https://www.youtube.com/watch?v=LkaAk5z12fU", "https://www.youtube.com/watch?v=wZ4XDI4PQ2E", "https://www.youtube.com/watch?v=4Dpf76AB9Js"]
        , Part "Projeto prático" ["Projeto de predição do início ao fim"] ["https://www.youtube.com/watch?v=KNs2FHvqjHc", "https://www.youtube.com/watch?v=DRFQYeyFu3c", "https://www.youtube.com/watch?v=o_DYoaC-wxA"]
        ]
      )
    ]
