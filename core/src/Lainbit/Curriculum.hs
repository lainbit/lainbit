module Lainbit.Curriculum
  ( curriculum
  , stages
  , essentials
  , stepOf
  , stageOf
  ) where

import Lainbit.CivilService (civilService)
import Lainbit.Enem (enem)
import Lainbit.Parts qualified as Parts
import Lainbit.Roadmap (Resource (..), Slug, Stage (..), Topic (..), Track (..))

curriculum :: [Topic]
curriculum =
  map
    detailed
    ( concat
        [ programming
        , mathematics
        , algorithms
        , systems
        , networks
        , databases
        , intelligence
        , software
        , interfaces
        , languages
        , theory
        , functional
        , career
        , enem
        , civilService
        ]
    )

stages :: [Stage]
stages =
  [ Stage
      { name = "Começar a programar"
      , summary =
          "Python do zero, as ferramentas do dia a dia, a matemática de base e os circuitos que fazem o computador."
      , slugs =
          [ "primeiro-programa"
          , "terminal-git"
          , "matematica-de-base"
          , "como-computador-funciona"
          ]
      }
  , Stage
      { name = "Programar com método"
      , summary =
          "Programas maiores e bem organizados, a lógica das provas, o cálculo e as primeiras páginas web."
      , slugs =
          [ "desenho-de-programas"
          , "matematica-discreta"
          , "calculo"
          , "paginas-web"
          ]
      }
  , Stage
      { name = "Estruturas e máquinas"
      , summary =
          "Como guardar dados, como o processador trabalha, objetos, vetores e páginas que respondem."
      , slugs =
          [ "estruturas-dados"
          , "orientacao-a-objetos"
          , "algebra-linear"
          , "arquitetura-de-computadores"
          , "javascript-no-navegador"
          ]
      }
  , Stage
      { name = "Algoritmos e dados"
      , summary =
          "Resolver problemas com custo conhecido, descer até o C, modelar bancos de dados e trabalhar em equipe."
      , slugs =
          [ "algoritmos"
          , "probabilidade"
          , "programar-em-c"
          , "modelagem-e-sql"
          , "engenharia-de-software"
          ]
      }
  , Stage
      { name = "Sistemas e teoria"
      , summary =
          "O sistema operacional, a internet, os limites do que dá para computar e o lado servidor da web."
      , slugs =
          [ "sistemas-operacionais"
          , "redes"
          , "automatos-computabilidade"
          , "servicos-web"
          , "interacao-humano-computador"
          ]
      }
  , Stage
      { name = "Linguagens e inteligência"
      , summary =
          "Como as linguagens são feitas, como proteger sistemas e os fundamentos da inteligência artificial."
      , slugs =
          [ "paradigmas-de-programacao"
          , "compiladores"
          , "seguranca"
          , "inteligencia-artificial"
          ]
      }
  , Stage
      { name = "Escala e números"
      , summary =
          "Aprendizado de máquina, sistemas distribuídos, cálculo no computador e o impacto do que você constrói."
      , slugs =
          [ "machine-learning"
          , "sistemas-distribuidos"
          , "metodos-numericos"
          , "etica-e-privacidade"
          ]
      }
  , Stage
      { name = "Formatura"
      , summary = "O seu trabalho de conclusão e o caminho até o primeiro emprego."
      , slugs =
          [ "projeto-final"
          , "carreira-e-entrevistas"
          ]
      }
  ]

essentials :: [Slug]
essentials = concatMap (.slugs) stages

stepOf :: Slug -> Maybe Int
stepOf slug = lookup slug (zip essentials [1 ..])

stageOf :: Slug -> Maybe Int
stageOf slug = lookup slug [(s, n) | (n, stage) <- zip [1 ..] stages, s <- stage.slugs]

detailed :: Topic -> Topic
detailed topic = topic {goals = concatMap (.goals) (Parts.partsOf topic.slug) <> topic.goals}

programming :: [Topic]
programming =
  [ Topic
      { slug = "primeiro-programa"
      , title = "Introdução à programação"
      , track = Foundations
      , prereqs = []
      , summary =
          "Do zero ao primeiro programa de verdade em Python: variáveis, decisões, repetições, funções e listas."
      , goals =
          [ "Transformar um problema do dia a dia em um algoritmo passo a passo."
          , "Escrever programas em Python que leem dados, fazem contas e mostram resultados."
          , "Usar decisões e repetições para controlar o que o programa faz."
          , "Organizar o código em funções e guardar dados em listas."
          ]
      , resources =
          [ Resource
              "Curso completo no YouTube: Algoritmos e Programação de Computadores I (UNIVESP)"
              "https://www.youtube.com/playlist?list=PLxI8Can9yAHcUdIGv9aaZqkt-z0fepFa8"
          , Resource
              "Tutorial oficial do Python em português"
              "https://docs.python.org/pt-br/3/tutorial/"
          , Resource
              "Pense em Python (livro gratuito)"
              "https://penseallen.github.io/PensePython2e/"
          ]
      , project =
          "Escreva em Python um jogo de adivinhação que sorteia um número, dá dicas de maior ou menor e guarda numa lista os palpites do jogador."
      }
  , Topic
      { slug = "terminal-git"
      , title = "Ferramentas do programador"
      , track = Foundations
      , prereqs = []
      , summary = "Terminal, editor e Git: a oficina onde todo o resto acontece."
      , goals =
          [ "Navegar, criar, mover e apagar arquivos e pastas só pelo terminal."
          , "Descobrir sozinho como um comando funciona lendo o manual."
          , "Editar arquivos de texto no terminal com Vim ou Nano."
          , "Encadear comandos com redirecionamento e pipes para resolver tarefas rápidas."
          ]
      , resources =
          [ Resource
              "Curso completo no YouTube: Curso de Terminal Linux (Daniel Bergholz)"
              "https://www.youtube.com/playlist?list=PLbV6TI03ZWYXXwbP2TNTbviUaFh6YqqVt"
          , Resource
              "Pro Git, livro oficial do Git em português"
              "https://git-scm.com/book/pt-br/v2"
          , Resource
              "O semestre que falta na sua faculdade (Missing Semester em português)"
              "https://missing-semester-pt.github.io/"
          ]
      , project =
          "Crie pelo terminal uma pasta de projeto com um script e um README editados no Vim, transforme-a em repositório Git com pelo menos cinco commits e publique no GitHub."
      }
  , Topic
      { slug = "desenho-de-programas"
      , title = "Programação II"
      , track = Foundations
      , prereqs = ["primeiro-programa"]
      , summary =
          "Programas maiores: funções bem desenhadas, dicionários, arquivos, módulos, erros e testes."
      , goals =
          [ "Escolher entre tupla, lista e dicionário para guardar os dados de um programa."
          , "Escrever funções pequenas, com parâmetros, retorno e documentação."
          , "Dividir um programa grande em módulos e pacotes reutilizáveis."
          , "Tratar erros com try e except para o programa não quebrar na mão do usuário."
          ]
      , resources =
          [ Resource
              "Curso completo no YouTube: Curso de Python 3, Mundo 3 (Curso em Vídeo)"
              "https://www.youtube.com/playlist?list=PLHz_AreHm4dksnH2jVTIVNviIMBVYyFnH"
          , Resource
              "Tutorial do Python: leitura e escrita de arquivos"
              "https://docs.python.org/pt-br/3/tutorial/inputoutput.html"
          , Resource
              "Pense em Python (livro gratuito)"
              "https://penseallen.github.io/PensePython2e/"
          ]
      , project =
          "Crie em Python uma agenda de contatos dividida em módulos, com dicionários, funções documentadas, tratamento de erros e os dados salvos num arquivo."
      }
  , Topic
      { slug = "orientacao-a-objetos"
      , title = "Programação orientada a objetos"
      , track = Foundations
      , prereqs = ["desenho-de-programas"]
      , summary = "Classes, objetos, herança, interfaces e padrões, com Java."
      , goals =
          [ "Modelar um problema em classes e objetos com atributos, métodos e encapsulamento"
          , "Reaproveitar código com herança, polimorfismo, interfaces e classes abstratas"
          , "Usar listas, conjuntos e mapas da biblioteca de coleções do Java"
          , "Tratar erros com exceções e salvar objetos em arquivos com serialização"
          ]
      , resources =
          [ Resource
              "Curso completo no YouTube: Programação Orientada a Objetos (UNIVESP)"
              "https://www.youtube.com/playlist?list=PLxI8Can9yAHcC0iaIe4ijXkh_iC3hracj"
          , Resource
              "Apostila Java e Orientação a Objetos (Caelum/Alura)"
              "https://www.alura.com.br/apostila-java-orientacao-objetos"
          , Resource
              "Padrões de projeto explicados (Refactoring.Guru)"
              "https://refactoring.guru/pt-br/design-patterns"
          ]
      , project =
          "Crie em Java um sistema de biblioteca com livros, usuários e empréstimos, usando herança, interfaces, mapas e salvando os dados em arquivo."
      }
  ]

mathematics :: [Topic]
mathematics =
  [ Topic
      { slug = "matematica-de-base"
      , title = "Pré-cálculo"
      , track = Mathematics
      , prereqs = []
      , summary =
          "Funções, potências, logaritmos e trigonometria: a matemática do ensino médio que a computação usa o tempo todo."
      , goals =
          [ "Fazer contas com frações, porcentagens, potências e raízes sem medo."
          , "Usar logaritmos para resolver equações exponenciais e entender crescimento."
          , "Ler e desenhar gráficos de funções do 1º e do 2º grau."
          , "Resolver problemas de trigonometria no triângulo e no ciclo trigonométrico."
          ]
      , resources =
          [ Resource
              "Curso completo no YouTube: Matemática Básica (UNIVESP)"
              "https://www.youtube.com/playlist?list=PLxI8Can9yAHfkC-n82rUOWb-A6LYi7U4a"
          , Resource
              "Matemática Básica (Unicamp, livro gratuito do prof. Francisco Gomes)"
              "https://www.ime.unicamp.br/~chico/ma091/"
          , Resource "Pré-cálculo na Khan Academy" "https://pt.khanacademy.org/math/precalculus"
          ]
      , project =
          "Monte uma planilha que simula um empréstimo com juros compostos e use logaritmos para calcular em quantos meses a dívida dobra."
      }
  , Topic
      { slug = "matematica-discreta"
      , title = "Matemática discreta"
      , track = Mathematics
      , prereqs = ["matematica-de-base"]
      , summary = "Lógica, provas, conjuntos, relações, contagem, indução e grafos."
      , goals =
          [ "Traduzir frases para lógica e checar argumentos com tabelas-verdade."
          , "Escrever provas diretas, por contradição e por indução."
          , "Trabalhar com conjuntos, relações e funções e contar possibilidades."
          , "Modelar problemas reais como grafos e encontrar caminhos neles."
          ]
      , resources =
          [ Resource
              "Curso completo no YouTube: Fundamentos Matemáticos da Computação (UNIVESP)"
              "https://www.youtube.com/playlist?list=PLxI8Can9yAHcXBgFryV0AV7LYdLR1skuF"
          , Resource
              "Métodos de Contagem e Probabilidade (apostila gratuita da OBMEP)"
              "https://www.obmep.org.br/docs/apostila2.pdf"
          , Resource
              "MIT 6.042J Mathematics for Computer Science (em inglês)"
              "https://ocw.mit.edu/courses/6-042j-mathematics-for-computer-science-fall-2010/"
          ]
      , project =
          "Represente o mapa das linhas de ônibus do seu bairro como um grafo e escreva um programa que diz se dá para ir de um ponto a outro e por qual caminho."
      }
  , Topic
      { slug = "calculo"
      , title = "Cálculo I"
      , track = Mathematics
      , prereqs = ["matematica-de-base"]
      , summary = "Limites, derivadas e integrais de uma variável, com aplicações."
      , goals =
          [ "Calcular limites e explicar o que eles dizem sobre uma função."
          , "Derivar funções com as regras de derivação e a regra da cadeia."
          , "Usar derivadas para achar máximos e mínimos em problemas de otimização."
          , "Calcular integrais e usá-las para encontrar áreas e acumulados."
          ]
      , resources =
          [ Resource
              "Curso completo no YouTube: Cálculo I (UNIVESP)"
              "https://www.youtube.com/playlist?list=PLxI8Can9yAHdCutIIiKca1wrkuRLvBhHs"
          , Resource
              "Cálculo, livro aberto do REAMAT (UFRGS)"
              "https://www.ufrgs.br/reamat/Calculo/"
          , Resource "Cálculo 1 na Khan Academy" "https://pt.khanacademy.org/math/calculus-1"
          ]
      , project =
          "Escreva um programa que calcula derivadas e integrais numericamente e compare os resultados com as fórmulas exatas para três funções."
      }
  , Topic
      { slug = "algebra-linear"
      , title = "Álgebra linear"
      , track = Mathematics
      , prereqs = ["matematica-de-base"]
      , summary = "Vetores, matrizes, sistemas lineares, transformações e autovalores."
      , goals =
          [ "Operar com matrizes e calcular determinantes"
          , "Resolver sistemas lineares por escalonamento"
          , "Descrever transformações lineares do plano e do espaço por meio de matrizes"
          , "Calcular autovalores e autovetores e usar produto interno em aplicações"
          ]
      , resources =
          [ Resource
              "Curso completo no YouTube: Álgebra Linear (UNIVESP)"
              "https://www.youtube.com/playlist?list=PLxI8Can9yAHdUtWDKtTA9AmuICNyX9EIr"
          , Resource
              "Álgebra Linear, livro livre do projeto REAMAT (UFRGS)"
              "https://www.ufrgs.br/reamat/AlgebraLinear/livro/main.html"
          , Resource
              "MIT 18.06 Linear Algebra, de Gilbert Strang (em inglês)"
              "https://ocw.mit.edu/courses/18-06-linear-algebra-spring-2010/"
          ]
      , project =
          "Escreva um programa que aplique rotações, escalas e reflexões a um desenho 2D usando matrizes e mostre o resultado na tela."
      }
  , Topic
      { slug = "probabilidade"
      , title = "Probabilidade e estatística"
      , track = Mathematics
      , prereqs = ["calculo", "matematica-discreta"]
      , summary = "Probabilidade, variáveis aleatórias, distribuições, inferência e regressão."
      , goals =
          [ "Calcular probabilidades de eventos usando contagem e os teoremas básicos"
          , "Escolher a distribuição de probabilidade certa para modelar um fenômeno"
          , "Resumir um conjunto de dados com tabelas, médias e medidas de dispersão"
          , "Tirar conclusões sobre uma população com intervalos de confiança, testes de hipóteses e regressão"
          ]
      , resources =
          [ Resource
              "Curso completo no YouTube: Estatística (UNIVESP)"
              "https://www.youtube.com/playlist?list=PLxI8Can9yAHdJq561NyRN9wZpTqVJn0Z0"
          , Resource
              "Seeing Theory: probabilidade visual e interativa (em inglês)"
              "https://seeing-theory.brown.edu/"
          , Resource
              "Estatística e probabilidade na Khan Academy"
              "https://pt.khanacademy.org/math/statistics-probability"
          ]
      , project =
          "Colete os tempos de resposta de um site ou app que você usa, calcule média e desvio padrão, monte um intervalo de confiança e teste se o tempo médio passa de um limite."
      }
  , Topic
      { slug = "metodos-numericos"
      , title = "Cálculo numérico"
      , track = Mathematics
      , prereqs = ["calculo", "algebra-linear", "desenho-de-programas"]
      , summary = "Erros, zeros de funções, sistemas lineares, interpolação e integração no computador."
      , goals =
          [ "Estimar o erro de uma conta feita com números de ponto flutuante"
          , "Encontrar raízes de funções com bisseção e Newton em código"
          , "Resolver sistemas lineares por eliminação de Gauss e métodos iterativos"
          , "Aproximar dados e integrais com interpolação, quadrados mínimos e Simpson"
          ]
      , resources =
          [ Resource
              "Curso completo no YouTube: Métodos Numéricos (UNIVESP)"
              "https://www.youtube.com/playlist?list=PLxI8Can9yAHebCIYfnSq7xoITrKOQpI0p"
          , Resource
              "Cálculo Numérico: um livro colaborativo (REAMAT, UFRGS)"
              "https://www.ufrgs.br/reamat/CalculoNumerico/"
          ]
      , project =
          "Escreva uma pequena biblioteca em Python com bisseção, Newton, Gauss, interpolação de Lagrange e regra de Simpson, e compare cada resultado com o valor exato."
      }
  , Topic
      { slug = "calculo-varias-variaveis"
      , title = "Cálculo II"
      , track = Mathematics
      , prereqs = ["calculo", "algebra-linear"]
      , summary = "Funções de várias variáveis, derivadas parciais, gradiente e integrais múltiplas."
      , goals =
          [ "Calcular derivadas parciais, gradientes e planos tangentes"
          , "Encontrar máximos e mínimos com e sem restrições"
          , "Resolver integrais duplas e triplas com mudança de coordenadas"
          , "Aplicar os teoremas de Green, Stokes e da divergência"
          ]
      , resources =
          [ Resource
              "Curso completo no YouTube: Cálculo II (UNIVESP)"
              "https://www.youtube.com/playlist?list=PLxI8Can9yAHdk0qoXhima23tzo4QeMwW1"
          , Resource
              "OpenStax Calculus Volume 3, livro gratuito (em inglês)"
              "https://openstax.org/details/books/calculus-volume-3"
          , Resource
              "Paul's Online Notes: Calculus III (em inglês)"
              "https://tutorial.math.lamar.edu/Classes/CalcIII/CalcIII.aspx"
          ]
      , project =
          "Escreva um programa em Python que desenhe uma superfície z = f(x, y), mostre o gradiente em pontos da malha e encontre um mínimo por descida de gradiente."
      }
  ]

algorithms :: [Topic]
algorithms =
  [ Topic
      { slug = "estruturas-dados"
      , title = "Estruturas de dados"
      , track = Algorithms
      , prereqs = ["desenho-de-programas", "matematica-discreta"]
      , summary =
          "Listas, pilhas, filas, árvores, tabelas hash e grafos: como guardar dados para achar rápido."
      , goals =
          [ "Implementar listas ligadas, pilhas e filas em C, nas versões estática e dinâmica"
          , "Escolher a estrutura certa para cada problema pensando no custo de cada operação"
          , "Construir e balancear árvores binárias de busca e árvores AVL"
          , "Representar grafos e percorrê-los com busca em profundidade, em largura e Dijkstra"
          ]
      , resources =
          [ Resource
              "Curso completo no YouTube: Estrutura de Dados (UNIVESP)"
              "https://www.youtube.com/playlist?list=PLxI8Can9yAHf8k8LrUePyj0y3lLpigGcl"
          , Resource
              "Projeto de Algoritmos em C, de Paulo Feofiloff (IME-USP)"
              "https://www.ime.usp.br/~pf/algoritmos/"
          , Resource
              "Tabelas de dispersão (hash), de Paulo Feofiloff (IME-USP)"
              "https://www.ime.usp.br/~pf/algoritmos/aulas/hash.html"
          ]
      , project =
          "Crie em C uma agenda de contatos com busca por nome numa árvore AVL e um histórico de desfazer usando uma pilha."
      }
  , Topic
      { slug = "algoritmos"
      , title = "Projeto e análise de algoritmos"
      , track = Algorithms
      , prereqs = ["estruturas-dados", "calculo"]
      , summary =
          "Ordenação, divisão e conquista, algoritmos gulosos, programação dinâmica e grafos, com prova de custo."
      , goals =
          [ "Analisar o custo de um algoritmo com notação assintótica e recorrências"
          , "Resolver problemas com divisão e conquista, estratégia gulosa e programação dinâmica"
          , "Aplicar buscas em grafos e o algoritmo de Dijkstra"
          , "Reconhecer problemas NP-completos e usar reduções entre problemas"
          ]
      , resources =
          [ Resource
              "Curso completo no YouTube: Projeto e Análise de Algoritmos (UNIVESP)"
              "https://www.youtube.com/playlist?list=PLxI8Can9yAHf0301dOCgw8a2U_G3UcOjh"
          , Resource
              "Análise de Algoritmos, de Paulo Feofiloff (IME-USP)"
              "https://www.ime.usp.br/~pf/analise_de_algoritmos/"
          , Resource
              "Algorithms, livro livre de Jeff Erickson (em inglês)"
              "https://jeffe.cs.illinois.edu/teaching/algorithms/"
          ]
      , project =
          "Implemente o merge sort, o problema da mochila com programação dinâmica e o Dijkstra, meça o tempo com entradas crescentes e compare com a análise teórica."
      }
  ]

systems :: [Topic]
systems =
  [ Topic
      { slug = "como-computador-funciona"
      , title = "Circuitos digitais"
      , track = Systems
      , prereqs = []
      , summary =
          "Bits, portas lógicas, circuitos combinacionais e sequenciais: como o computador é montado por dentro."
      , goals =
          [ "Converter números entre binário, decimal e hexadecimal."
          , "Simplificar expressões booleanas e montar o circuito com portas lógicas."
          , "Projetar um somador binário e entender como o computador faz contas."
          , "Construir circuitos sequenciais como registradores e contadores num simulador."
          ]
      , resources =
          [ Resource
              "Curso completo no YouTube: Circuitos Digitais (UNIVESP)"
              "https://www.youtube.com/playlist?list=PLxI8Can9yAHdjvEPWD0afDXR_34JpsOoD"
          , Resource
              "Nand2Tetris: do NAND ao computador completo (em inglês)"
              "https://www.nand2tetris.org/"
          ]
      , project =
          "Monte num simulador de circuitos uma calculadora de 4 bits que soma e subtrai e guarda o resultado num registrador."
      }
  , Topic
      { slug = "arquitetura-de-computadores"
      , title = "Organização de computadores"
      , track = Systems
      , prereqs = ["como-computador-funciona"]
      , summary = "Processador, conjunto de instruções, assembly, memória, cache e entrada e saída."
      , goals =
          [ "Medir e comparar o desempenho de computadores"
          , "Ler e escrever pequenos programas em assembly do MIPS"
          , "Explicar como o processador executa instruções com caminho de dados e pipeline"
          , "Entender como a hierarquia de memória e a cache deixam os programas mais rápidos"
          ]
      , resources =
          [ Resource
              "Curso completo no YouTube: Organização de Computadores (UNIVESP)"
              "https://www.youtube.com/playlist?list=PLxI8Can9yAHdG-xUDj6i-HGB7IAsAU-t1"
          , Resource
              "Dive into Systems, livro livre (em inglês)"
              "https://diveintosystems.org/book/"
          ]
      , project =
          "Escreva em assembly do MIPS um programa que ordena um vetor de números e rode-o passo a passo num simulador, acompanhando os registradores."
      }
  , Topic
      { slug = "programar-em-c"
      , title = "Programação em C"
      , track = Systems
      , prereqs = ["desenho-de-programas", "arquitetura-de-computadores"]
      , summary = "Ponteiros, memória, structs e arquivos: programar perto da máquina."
      , goals =
          [ "Escrever programas em C que leem dados, decidem e repetem"
          , "Usar ponteiros para passar dados por referência e percorrer arrays"
          , "Reservar e liberar memória com malloc, realloc e free sem vazamentos"
          , "Guardar e recuperar structs em arquivos texto e binários"
          ]
      , resources =
          [ Resource
              "Curso completo no YouTube: Linguagem C (Programação Descomplicada)"
              "https://www.youtube.com/playlist?list=PL8iN9FQ7_jt4DJbeQqv--jpTy-2gTA3Cp"
          , Resource
              "Projeto de Algoritmos em C (Paulo Feofiloff, IME-USP)"
              "https://www.ime.usp.br/~pf/algoritmos/"
          , Resource "Beej's Guide to C Programming (em inglês)" "https://beej.us/guide/bgc/"
          ]
      , project =
          "Escreva uma agenda de contatos em C que guarda structs alocadas dinamicamente num arquivo binário e permite buscar, incluir e remover contatos."
      }
  , Topic
      { slug = "sistemas-operacionais"
      , title = "Sistemas operacionais"
      , track = Systems
      , prereqs = ["programar-em-c"]
      , summary = "Processos, threads, escalonamento, sincronização, memória virtual e arquivos."
      , goals =
          [ "Explicar como o sistema operacional cria, escalona e encerra processos"
          , "Sincronizar threads com semáforos e monitores evitando condições de corrida"
          , "Descrever como a memória virtual e a paginação isolam os programas"
          , "Entender como arquivos e diretórios são guardados no disco"
          ]
      , resources =
          [ Resource
              "Curso completo no YouTube: Sistemas Operacionais (UNIVESP)"
              "https://www.youtube.com/playlist?list=PLxI8Can9yAHeK7GUEGxMsqoPRmJKwI9Jw"
          , Resource
              "Sistemas Operacionais: Conceitos e Mecanismos (Carlos Maziero, livro gratuito)"
              "https://wiki.inf.ufpr.br/maziero/doku.php?id=socm:start"
          , Resource
              "Operating Systems: Three Easy Pieces (em inglês)"
              "https://pages.cs.wisc.edu/~remzi/OSTEP/"
          ]
      , project =
          "Escreva em C um programa produtor-consumidor com threads POSIX e semáforos, e meça como o tempo muda com o tamanho do buffer."
      }
  ]

networks :: [Topic]
networks =
  [ Topic
      { slug = "redes"
      , title = "Redes de computadores"
      , track = Networks
      , prereqs = ["programar-em-c"]
      , summary = "Camadas, Ethernet, IP, roteamento, TCP, UDP e as aplicações da internet."
      , goals =
          [ "Explicar o caminho de uma requisição web pelas camadas da internet"
          , "Distinguir quando usar TCP ou UDP numa aplicação"
          , "Calcular sub-redes e entender como os roteadores escolhem caminhos"
          , "Diagnosticar problemas de rede com ferramentas como ping e traceroute"
          ]
      , resources =
          [ Resource
              "Curso completo no YouTube: Redes de Computadores (UNIVESP)"
              "https://www.youtube.com/playlist?list=PLxI8Can9yAHc-_dZ6nsfoon08i2-4OvEk"
          , Resource
              "Computer Networks: A Systems Approach (em inglês)"
              "https://book.systemsapproach.org/"
          , Resource
              "Beej's Guide to Network Programming (em inglês)"
              "https://beej.us/guide/bgnet/"
          ]
      , project =
          "Escreva em C um servidor de chat com sockets TCP que atende vários clientes e capture o tráfego com o Wireshark para ver o handshake."
      }
  , Topic
      { slug = "seguranca"
      , title = "Segurança da informação"
      , track = Networks
      , prereqs = ["redes"]
      , summary = "Criptografia aplicada, autenticação, ataques comuns e defesa de sistemas."
      , goals =
          [ "Identificar ameaças a um sistema usando os pilares de confidencialidade, integridade e disponibilidade"
          , "Escolher entre cifras simétricas, assimétricas, hashes e MACs para proteger dados"
          , "Explicar como certificados digitais e mecanismos de autenticação garantem identidade"
          , "Planejar defesas com firewall, detecção de intrusão e cuidados contra malware"
          ]
      , resources =
          [ Resource
              "Curso completo no YouTube: Segurança da Informação (UNIVESP)"
              "https://www.youtube.com/playlist?list=PLxI8Can9yAHc_kWZ0XOny1Y0LcuU1n_86"
          , Resource "Cartilha de Segurança para Internet (CERT.br)" "https://cartilha.cert.br/"
          , Resource "OWASP Top 10 (em inglês)" "https://owasp.org/www-project-top-ten/"
          ]
      , project =
          "Faça uma auditoria de segurança de uma aplicação web sua: verifique senhas com hash, uso de HTTPS e as falhas do OWASP Top 10, e escreva um relatório com as correções."
      }
  , Topic
      { slug = "sistemas-distribuidos"
      , title = "Sistemas distribuídos"
      , track = Networks
      , prereqs = ["redes", "sistemas-operacionais"]
      , summary = "Comunicação, tempo, consenso, replicação e tolerância a falhas."
      , goals =
          [ "Explicar como processos em máquinas diferentes conversam por mensagens e RPC"
          , "Comparar arquiteturas cliente-servidor e peer-to-peer para um problema real"
          , "Ordenar eventos com relógios lógicos e coordenar processos com eleição de líder"
          , "Escolher um modelo de consistência e uma estratégia de replicação para um serviço"
          ]
      , resources =
          [ Resource
              "Curso completo no YouTube: Sistemas Distribuídos (UFPB)"
              "https://www.youtube.com/playlist?list=PLMrBOIEND0SY648InSZ6zxa3Fo04XvjMP"
          , Resource
              "Distributed Systems, Maarten van Steen e Andrew Tanenbaum, livro gratuito (em inglês)"
              "https://www.distributed-systems.net/index.php/books/ds4/"
          ]
      , project =
          "Construa um pequeno armazenamento chave-valor com três réplicas que trocam mensagens por RPC e elegem um líder quando uma delas cai."
      }
  , Topic
      { slug = "criptografia"
      , title = "Criptografia"
      , track = Networks
      , prereqs = ["seguranca", "probabilidade"]
      , summary = "Cifras simétricas, hashes, RSA, curvas elípticas e protocolos."
      , goals =
          [ "Cifrar e decifrar mensagens com AES escolhendo um modo de operação seguro"
          , "Calcular chaves e cifrar com RSA em exemplos pequenos"
          , "Verificar a integridade de arquivos com hashes e MACs"
          , "Explicar como certificados e TLS protegem uma conexão HTTPS"
          ]
      , resources =
          [ Resource
              "Curso completo no YouTube: Criptografia e Segurança da Informação (curso completo)"
              "https://www.youtube.com/playlist?list=PLfulfwErR0W_CgBwmdiDnp06dYNA1LRFQ"
          , Resource
              "Understanding Cryptography, de Paar e Pelzl: slides e aulas, incluindo curvas elípticas (em inglês)"
              "https://www.crypto-textbook.com/"
          , Resource
              "A Graduate Course in Applied Cryptography, de Boneh e Shoup (em inglês)"
              "https://toc.cryptobook.us/"
          ]
      , project =
          "Escreva um programa que gere um par de chaves RSA, assine um arquivo usando o hash SHA-256 e verifique a assinatura."
      }
  ]

databases :: [Topic]
databases =
  [ Topic
      { slug = "modelagem-e-sql"
      , title = "Banco de dados"
      , track = Databases
      , prereqs = ["desenho-de-programas"]
      , summary = "Modelagem entidade-relacionamento, modelo relacional, normalização e SQL."
      , goals =
          [ "Modelar um problema real num diagrama entidade-relacionamento"
          , "Transformar o modelo conceitual em tabelas com chaves e restrições"
          , "Escrever consultas SQL com filtros, junções e agregações"
          , "Normalizar um esquema para evitar redundância e anomalias"
          ]
      , resources =
          [ Resource
              "Curso completo no YouTube: Bancos de Dados (UNIVESP)"
              "https://www.youtube.com/playlist?list=PLxI8Can9yAHeHQr2McJ01e-ANyh3K0Lfq"
          , Resource "SQLBolt: exercícios interativos de SQL (em inglês)" "https://sqlbolt.com/"
          , Resource
              "Tutorial oficial do PostgreSQL (em inglês)"
              "https://www.postgresql.org/docs/current/tutorial.html"
          ]
      , project =
          "Modele o banco de dados de uma biblioteca escolar, normalize até a terceira forma normal, crie as tabelas no PostgreSQL ou SQLite e escreva as consultas de empréstimos atrasados."
      }
  , Topic
      { slug = "ciencia-de-dados"
      , title = "Ciência de dados com Python"
      , track = Databases
      , prereqs = ["probabilidade", "desenho-de-programas"]
      , summary = "Pandas, limpeza de dados, visualização e análise exploratória com bases reais."
      , goals =
          [ "Carregar, filtrar e agrupar bases reais com Pandas"
          , "Limpar dados faltantes, duplicados e inconsistentes"
          , "Criar gráficos com Matplotlib e Seaborn para explorar uma base"
          , "Treinar e avaliar um modelo simples de predição com scikit-learn"
          ]
      , resources =
          [ Resource
              "Curso completo no YouTube: Introdução à Ciência de Dados (UNIVESP)"
              "https://www.youtube.com/playlist?list=PLxI8Can9yAHfsMKsLoHT5rKwOEffPgyWe"
          , Resource
              "Python for Data Analysis, de Wes McKinney, edição online gratuita (em inglês)"
              "https://wesmckinney.com/book/"
          , Resource
              "10 minutes to pandas, guia oficial (em inglês)"
              "https://pandas.pydata.org/docs/user_guide/10min.html"
          ]
      , project =
          "Faça no Google Colab uma análise exploratória dos microdados do ENEM de um estado, com limpeza, gráficos e um resumo das principais descobertas."
      }
  ]

intelligence :: [Topic]
intelligence =
  [ Topic
      { slug = "inteligencia-artificial"
      , title = "Inteligência artificial"
      , track = Intelligence
      , prereqs = ["algoritmos", "probabilidade"]
      , summary = "Busca, jogos, lógica, raciocínio com incerteza e os primeiros passos de aprendizado."
      , goals =
          [ "Modelar um problema como espaço de estados e resolvê-lo com BFS, DFS e A*"
          , "Programar um jogador de jogo da velha com minimax e poda alfa-beta"
          , "Representar conhecimento em lógica proposicional e tirar conclusões por inferência"
          , "Usar probabilidade, Naive Bayes e redes neurais simples para decidir com incerteza"
          ]
      , resources =
          [ Resource
              "Curso completo no YouTube: Introdução à Inteligência Artificial (AlgoritmoZ)"
              "https://www.youtube.com/playlist?list=PLBqjnKyN75dQiW0WJtvNoBESF5q8OWdge"
          , Resource
              "Site do livro Artificial Intelligence: A Modern Approach (em inglês)"
              "https://aima.cs.berkeley.edu/"
          , Resource "CS50 AI de Harvard (em inglês)" "https://cs50.harvard.edu/ai/"
          ]
      , project =
          "Programe em Python um resolvedor do quebra-cabeça de 8 peças com BFS e A*, compare quantos estados cada um explora e escreva um resumo dos resultados."
      }
  , Topic
      { slug = "machine-learning"
      , title = "Aprendizado de máquina"
      , track = Intelligence
      , prereqs = ["algebra-linear", "probabilidade", "inteligencia-artificial"]
      , summary = "Regressão, classificação, árvores, avaliação de modelos, agrupamento e redes neurais."
      , goals =
          [ "Separar dados em treino, validação e teste para medir o erro de um modelo"
          , "Treinar e comparar modelos de regressão como KNN, lasso, árvores e florestas"
          , "Construir classificadores e avaliá-los com métricas adequadas, mesmo com classes desbalanceadas"
          , "Encontrar grupos e reduzir a dimensão de dados sem rótulos"
          ]
      , resources =
          [ Resource
              "Curso completo no YouTube: Aprendizado de Máquina: uma abordagem estatística (Rafael Izbicki, UFSCar)"
              "https://www.youtube.com/playlist?list=PLMZwWwAgHhmAB8-qg5HWkdB5VDr8ROeyj"
          , Resource
              "Livro gratuito: Aprendizado de Máquina, uma abordagem estatística"
              "https://rafaelizbicki.com/AME.pdf"
          , Resource
              "Curso intensivo de machine learning do Google"
              "https://developers.google.com/machine-learning/crash-course?hl=pt-br"
          ]
      , project =
          "Use um conjunto de dados público, como o de preços de imóveis, para treinar e comparar regressão linear, lasso, árvore e floresta aleatória com validação cruzada, e explique qual modelo escolheria."
      }
  , Topic
      { slug = "redes-neurais"
      , title = "Deep learning"
      , track = Intelligence
      , prereqs = ["machine-learning"]
      , summary = "Redes profundas, convolucionais, recorrentes e transformers."
      , goals =
          [ "Treinar uma rede neural do zero entendendo o backpropagation"
          , "Classificar imagens com uma rede convolucional"
          , "Melhorar o treino com otimizadores, regularização e transferência de aprendizado"
          , "Explicar e usar atenção e transformers em tarefas com texto"
          ]
      , resources =
          [ Resource
              "Curso completo no YouTube: Deep Learning (João Guilherme Madeira Araújo)"
              "https://www.youtube.com/playlist?list=PL-iSnl3GkU0d7CVxHDVKSkfhtFujIjbfh"
          , Resource
              "Mergulho Profundo no Aprendizado Profundo (d2l.ai em português)"
              "https://pt.d2l.ai/"
          ]
      , project =
          "Treine uma rede que classifica resenhas de filmes em português como positivas ou negativas, comparando uma LSTM com um pequeno transformer."
      }
  ]

software :: [Topic]
software =
  [ Topic
      { slug = "engenharia-de-software"
      , title = "Engenharia de software"
      , track = Software
      , prereqs = ["orientacao-a-objetos"]
      , summary = "Requisitos, processos, modelagem UML, testes e qualidade em projetos de equipe."
      , goals =
          [ "Escolher um processo de desenvolvimento adequado ao tamanho e ao risco do projeto"
          , "Levantar e documentar requisitos com o cliente"
          , "Descrever um sistema com diagramas UML de classes, sequência e estados"
          , "Planejar testes em vários níveis e versionar o código em equipe"
          ]
      , resources =
          [ Resource
              "Curso completo no YouTube: Engenharia de Software (UNIVESP)"
              "https://www.youtube.com/playlist?list=PLxI8Can9yAHfeoA_yMm9iKJVxQprljmL9"
          , Resource
              "Engenharia de Software Moderna (Marco Tulio Valente, livro gratuito)"
              "https://engsoftmoderna.info/"
          ]
      , project =
          "Em grupo, escreva os requisitos, os diagramas UML e os testes automatizados de um pequeno sistema de agendamento, versionando tudo num repositório Git."
      }
  , Topic
      { slug = "servicos-web"
      , title = "Desenvolvimento back-end"
      , track = Software
      , prereqs = ["javascript-no-navegador", "modelagem-e-sql"]
      , summary = "Servidores, HTTP, APIs REST, autenticação e banco de dados em uma aplicação completa."
      , goals =
          [ "Montar um servidor HTTP com Node, Express e TypeScript organizado em pastas e camadas"
          , "Criar endpoints REST com status codes corretos e validação dos dados de entrada"
          , "Guardar dados em um banco SQL usando migrations, seeds e providers"
          , "Proteger rotas com senhas criptografadas e tokens JWT e publicar a API em produção"
          ]
      , resources =
          [ Resource
              "Curso completo no YouTube: API REST com Node e TypeScript (Lucas Souza Dev)"
              "https://www.youtube.com/playlist?list=PL29TaWXah3iaaXDFPgTHiFMBF6wQahurP"
          , Resource
              "MDN: Express e Node.js"
              "https://developer.mozilla.org/pt-BR/docs/Learn/Server-side/Express_Nodejs"
          , Resource "MDN: guia de HTTP" "https://developer.mozilla.org/pt-BR/docs/Web/HTTP"
          ]
      , project =
          "Crie uma API REST de lista de tarefas com cadastro, login por JWT, banco PostgreSQL e testes automatizados, e publique-a na internet."
      }
  , Topic
      { slug = "nuvem-e-conteineres"
      , title = "DevOps: contêineres e nuvem"
      , track = Software
      , prereqs = ["sistemas-operacionais", "servicos-web"]
      , summary = "Docker, Kubernetes, integração contínua e deploy."
      , goals =
          [ "Empacotar uma aplicação numa imagem Docker e enviá-la para um registry"
          , "Fazer deploy no Kubernetes com manifestos, services e ingress"
          , "Separar a configuração com ConfigMaps e Secrets e empacotar tudo com Helm"
          , "Montar um pipeline de integração contínua que gere a imagem e faça o deploy"
          ]
      , resources =
          [ Resource
              "Curso completo no YouTube: Kubernetes para Devs (Lucas Santos)"
              "https://www.youtube.com/playlist?list=PLnOICPAPShyTwuLit7vP6In9kETQ0BSnQ"
          , Resource "Documentação oficial do Kubernetes" "https://kubernetes.io/pt-br/docs/home/"
          , Resource
              "Documentação do GitHub Actions (integração contínua)"
              "https://docs.github.com/pt/actions"
          ]
      , project =
          "Crie um pipeline no GitHub Actions que gere a imagem Docker de uma API, envie para o Docker Hub e faça o deploy num cluster Kubernetes local com Helm."
      }
  ]

interfaces :: [Topic]
interfaces =
  [ Topic
      { slug = "paginas-web"
      , title = "Desenvolvimento web: HTML e CSS"
      , track = Interfaces
      , prereqs = ["primeiro-programa"]
      , summary = "Páginas acessíveis e responsivas, do zero até publicar."
      , goals =
          [ "Escrever páginas com HTML semântico, imagens com texto alternativo, listas, links, tabelas e formulários"
          , "Estilizar páginas com CSS: cores, fontes, seletores e modelo de caixas"
          , "Deixar um site responsivo com media queries, mobile first e Flexbox"
          , "Publicar um site de graça no GitHub Pages"
          ]
      , resources =
          [ Resource
              "Curso completo no YouTube: HTML5 e CSS3 (Curso em Vídeo)"
              "https://www.youtube.com/playlist?list=PLHz_AreHm4dkZ9-atkcmcBaMZdmLHft8n"
          , Resource
              "Aprendendo desenvolvimento web (MDN)"
              "https://developer.mozilla.org/pt-BR/docs/Learn_web_development"
          , Resource "Learn CSS (web.dev, em inglês)" "https://web.dev/learn/css"
          ]
      , project =
          "Crie e publique no GitHub Pages um site pessoal responsivo, com menu, seção de projetos e formulário de contato acessível."
      }
  , Topic
      { slug = "javascript-no-navegador"
      , title = "Desenvolvimento web: JavaScript"
      , track = Interfaces
      , prereqs = ["paginas-web"]
      , summary = "Dar vida às páginas: DOM, eventos, funções, objetos e requisições."
      , goals =
          [ "Escrever scripts que leem e alteram elementos da página pelo DOM"
          , "Reagir a cliques e outros eventos do usuário"
          , "Usar condições, laços, vetores e funções para organizar a lógica"
          , "Montar pequenas páginas interativas como calculadoras e tabuadas"
          ]
      , resources =
          [ Resource
              "Curso completo no YouTube: JavaScript para Iniciantes (Curso em Vídeo)"
              "https://www.youtube.com/playlist?list=PLHz_AreHm4dlsK3Nr9GVvXCbpQyHQl1o1"
          , Resource
              "Guia de JavaScript (MDN)"
              "https://developer.mozilla.org/pt-BR/docs/Web/JavaScript/Guide"
          , Resource
              "Usando Fetch para fazer requisições (MDN)"
              "https://developer.mozilla.org/pt-BR/docs/Web/API/Fetch_API/Using_Fetch"
          ]
      , project =
          "Crie uma página de lista de tarefas que adiciona, marca e remove itens pelo DOM e busca uma frase do dia numa API com fetch."
      }
  , Topic
      { slug = "interacao-humano-computador"
      , title = "Interação humano-computador"
      , track = Interfaces
      , prereqs = ["paginas-web"]
      , summary = "Usabilidade, acessibilidade, prototipação e avaliação com pessoas."
      , goals =
          [ "Explicar como percepção, memória e atenção das pessoas afetam o uso de uma interface"
          , "Conduzir um processo de design centrado no humano, do estudo de usuários ao protótipo"
          , "Aplicar regras de design, usabilidade e acessibilidade em telas web e de celular"
          , "Avaliar uma interface com avaliação heurística e teste de usabilidade com pessoas"
          ]
      , resources =
          [ Resource
              "Curso completo no YouTube: Interface Humano-Computador (UNIVESP)"
              "https://www.youtube.com/playlist?list=PLxI8Can9yAHczJzQgf21ypX10GVTGXzM4"
          , Resource
              "Livro gratuito: Interação Humano-Computador e Experiência do Usuário"
              "https://leanpub.com/ihc-ux"
          , Resource "WCAG 2.1 em português" "https://www.w3c.br/traducoes/wcag/wcag21-pt-BR/"
          ]
      , project =
          "Prototipe o redesenho de um site público que você usa, faça uma avaliação heurística e um teste de usabilidade com três pessoas e documente as melhorias."
      }
  , Topic
      { slug = "computacao-grafica"
      , title = "Computação gráfica"
      , track = Interfaces
      , prereqs = ["algebra-linear", "programar-em-c"]
      , summary = "Transformações, rasterização, iluminação, texturas e a GPU."
      , goals =
          [ "Aplicar transformações geométricas com matrizes em 2D e 3D"
          , "Explicar cada etapa do pipeline gráfico, do vértice ao pixel na GPU"
          , "Rasterizar linhas e triângulos com recorte e descarte de faces"
          , "Implementar iluminação e texturas em shaders com OpenGL"
          ]
      , resources =
          [ Resource
              "Curso completo no YouTube: Fundamentos de Computação Gráfica (UFRGS)"
              "https://www.youtube.com/playlist?list=PLE51fUFkeIwLXwe4rvG4EMgw7zgjP-tDx"
          , Resource
              "Computer Graphics from Scratch, de Gabriel Gambetta (em inglês)"
              "https://gabrielgambetta.com/computer-graphics-from-scratch/"
          , Resource
              "Tiny Renderer: um rasterizador do zero em C++ (em inglês)"
              "https://github.com/ssloy/tinyrenderer/wiki"
          ]
      , project =
          "Construa um visualizador 3D em OpenGL que carregue um modelo, deixe girar a câmera e aplique iluminação de Phong e uma textura."
      }
  , Topic
      { slug = "jogos-digitais"
      , title = "Desenvolvimento de jogos"
      , track = Interfaces
      , prereqs = ["orientacao-a-objetos"]
      , summary = "Laço de jogo, física simples, colisões, câmeras e publicar um jogo pequeno."
      , goals =
          [ "Programar o laço de jogo com _physics_process e delta para mover personagens"
          , "Montar fases com tile maps, colisores, câmera e paralaxe"
          , "Organizar o comportamento do jogador e dos inimigos com máquinas de estados"
          , "Exportar o jogo pela Godot e publicar uma versão jogável na web"
          ]
      , resources =
          [ Resource
              "Curso completo no YouTube: Godot do Zero: jogo de plataforma 2D (Rafael Forbeck)"
              "https://www.youtube.com/playlist?list=PLNlPErl_v81vNINVVotsh0nYBBSp4LEgY"
          , Resource
              "Documentação da Godot: exportando projetos"
              "https://docs.godotengine.org/pt-br/4.x/tutorials/export/exporting_projects.html"
          , Resource
              "Game Programming Patterns: o padrão Game Loop (em inglês)"
              "https://gameprogrammingpatterns.com/game-loop.html"
          ]
      , project =
          "Crie e publique no itch.io um jogo de plataforma 2D com duas fases, um inimigo e um item coletável."
      }
  , Topic
      { slug = "aplicacoes-front-end"
      , title = "Front-end com React"
      , track = Interfaces
      , prereqs = ["javascript-no-navegador"]
      , summary = "Componentes, estado, efeitos e rotas numa aplicação web completa."
      , goals =
          [ "Criar componentes reutilizáveis com JSX e props"
          , "Controlar estado e eventos com useState e useEffect"
          , "Navegar entre páginas com o React Router"
          , "Consumir e atualizar dados de uma API num projeto completo"
          ]
      , resources =
          [ Resource
              "Curso completo no YouTube: Curso de React (Hora de Codar)"
              "https://www.youtube.com/playlist?list=PLnDvRpP8BneyVA0SZ2okm-QBojomniQVO"
          , Resource "Documentação oficial do React: Aprenda React" "https://pt-br.react.dev/learn"
          ]
      , project =
          "Construa um gerenciador de tarefas em React com rotas, formulário e dados salvos numa API local com json-server."
      }
  , Topic
      { slug = "apps-para-celular"
      , title = "Apps para celular"
      , track = Interfaces
      , prereqs = ["javascript-no-navegador"]
      , summary = "Criar e publicar um app Android ou multiplataforma."
      , goals =
          [ "Criar telas com componentes do React Native e do Expo"
          , "Navegar entre telas passando parâmetros com React Navigation"
          , "Salvar dados no próprio celular com Async Storage"
          , "Gerar um build Android e enviar o app para a Google Play"
          ]
      , resources =
          [ Resource
              "Curso completo no YouTube: Curso base de React Native (Lucas Souza Dev)"
              "https://www.youtube.com/playlist?list=PL29TaWXah3ibI0ewWkI7xMI952wHEaFTK"
          , Resource
              "Tutorial oficial do Expo (em inglês)"
              "https://docs.expo.dev/tutorial/introduction/"
          , Resource
              "Expo: enviar o app para a Google Play (em inglês)"
              "https://docs.expo.dev/submit/android/"
          ]
      , project =
          "Crie e publique um app de hábitos diários com lista, formulário, navegação e dados salvos no celular."
      }
  ]

languages :: [Topic]
languages =
  [ Topic
      { slug = "paradigmas-de-programacao"
      , title = "Paradigmas de programação"
      , track = Languages
      , prereqs = ["estruturas-dados", "orientacao-a-objetos"]
      , summary = "Imperativo, orientado a objetos, funcional e lógico: as ideias por trás das linguagens."
      , goals =
          [ "Comparar os paradigmas imperativo, orientado a objetos, funcional e lógico"
          , "Resolver o mesmo problema em estilo imperativo e orientado a objetos em Python"
          , "Usar funções puras, recursão e funções de ordem superior no lugar de laços"
          , "Descrever um problema com fatos e regras no estilo da programação lógica"
          ]
      , resources =
          [ Resource
              "Curso completo no YouTube: Paradigmas de Programação (João Paulo Leite)"
              "https://www.youtube.com/playlist?list=PLsri1g4fxrjuf6UCYHqCmqsfXR4gofAFH"
          , Resource
              "Python: guia de programação funcional"
              "https://docs.python.org/pt-br/3/howto/functional.html"
          , Resource "Wikilivros: Prolog" "https://pt.wikibooks.org/wiki/Prolog"
          ]
      , project =
          "Implemente um sistema simples de biblioteca três vezes, em estilo imperativo, orientado a objetos e funcional, e escreva um texto comparando as versões."
      }
  , Topic
      { slug = "compiladores"
      , title = "Compiladores"
      , track = Languages
      , prereqs = ["automatos-computabilidade", "programar-em-c"]
      , summary = "Análise léxica e sintática, árvores, tipos, geração de código e otimização."
      , goals =
          [ "Explicar o caminho do código-fonte até o código de máquina e o papel de cada fase"
          , "Construir um analisador léxico a partir de expressões regulares e autômatos"
          , "Calcular First e Follow e montar analisadores sintáticos LL e SLR"
          , "Gerar código intermediário de três endereços e aplicar otimizações simples"
          ]
      , resources =
          [ Resource
              "Curso completo no YouTube: Compiladores (Wilson Castello, IFSC)"
              "https://www.youtube.com/playlist?list=PLzQ6XQkjUvZ-_oJbCrOplrsooavy1FqDj"
          , Resource "Crafting Interpreters (em inglês)" "https://craftinginterpreters.com/"
          ]
      , project =
          "Escreva um compilador para uma calculadora com variáveis, if e while que gere código de três endereços e o execute em um interpretador simples."
      }
  ]

theory :: [Topic]
theory =
  [ Topic
      { slug = "automatos-computabilidade"
      , title = "Teoria da computação"
      , track = Theory
      , prereqs = ["matematica-discreta", "estruturas-dados"]
      , summary =
          "Linguagens formais, autômatos, gramáticas, máquinas de Turing, computabilidade e P versus NP."
      , goals =
          [ "Projetar autômatos finitos e expressões regulares que reconhecem padrões"
          , "Provar que uma linguagem não é regular com o lema do bombeamento"
          , "Escrever gramáticas livres de contexto e autômatos de pilha para linguagens com aninhamento"
          , "Explicar por que alguns problemas são indecidíveis e o que significa P versus NP"
          ]
      , resources =
          [ Resource
              "Curso completo no YouTube: Teoria da Computação (UFU)"
              "https://www.youtube.com/playlist?list=PLuARAw3cqFRBLFB9VuGbwFyh_RehmBX1c"
          , Resource
              "Theory of Computation, MIT OpenCourseWare (em inglês)"
              "https://ocw.mit.edu/courses/18-404j-theory-of-computation-fall-2020/"
          , Resource
              "Models of Computation, Jeff Erickson (em inglês)"
              "https://jeffe.cs.illinois.edu/teaching/algorithms/"
          ]
      , project =
          "Programe um simulador que lê a descrição de um autômato finito ou de uma máquina de Turing e mostra passo a passo se uma palavra é aceita."
      }
  ]

functional :: [Topic]
functional =
  [ Topic
      { slug = "haskell-basico"
      , title = "Programação funcional em Haskell"
      , track = Functional
      , prereqs = ["paradigmas-de-programacao"]
      , summary = "Tipos, recursão, funções de alta ordem, classes de tipos e mônadas."
      , goals =
          [ "Escrever funções puras em Haskell com recursão e pattern matching"
          , "Resolver problemas com map, filter e folds em vez de laços"
          , "Modelar dados com tipos algébricos e classes de tipos"
          , "Usar Functor, Applicative e mônadas para lidar com erros, estado e IO"
          ]
      , resources =
          [ Resource
              "Curso completo no YouTube: Programação Funcional em Haskell (UFABC)"
              "https://www.youtube.com/playlist?list=PLYItvall0TqJ25sVTLcMhxsE0Hci58mpQ"
          , Resource
              "Introdução a Haskell, material do curso (Fabrício Olivetti, UFABC)"
              "https://folivetti.github.io/courses/Haskell/"
          , Resource
              "Learn You a Haskell for Great Good (em inglês)"
              "https://learnyouahaskell.github.io/"
          ]
      , project =
          "Escreva em Haskell uma calculadora de expressões que lê uma linha, monta uma árvore com tipos algébricos, avalia com a mônada Either para tratar erros e imprime o resultado."
      }
  ]

career :: [Topic]
career =
  [ Topic
      { slug = "etica-e-privacidade"
      , title = "Computação, ética e sociedade"
      , track = Career
      , prereqs = ["modelagem-e-sql"]
      , summary = "Privacidade, LGPD, vieses, trabalho e o impacto do software na vida das pessoas."
      , goals =
          [ "Avaliar decisões de projeto pelo impacto que causam nas pessoas"
          , "Aplicar princípios de acessibilidade a uma interface que você construiu"
          , "Escolher uma licença de software livre adequada para um projeto"
          , "Identificar vieses e riscos de privacidade em sistemas de dados e IA"
          ]
      , resources =
          [ Resource
              "Curso completo no YouTube: Impactos da Computação na Sociedade (UNIVESP)"
              "https://www.youtube.com/playlist?list=PLxI8Can9yAHfnRpf36l5UZ58_Vz7ma8je"
          , Resource
              "Perguntas frequentes sobre a LGPD (ANPD)"
              "https://www.gov.br/anpd/pt-br/acesso-a-informacao/perguntas-frequentes"
          ]
      , project =
          "Faça uma auditoria de um app que você usa: liste os dados pessoais que ele coleta, compare com a LGPD, aponte barreiras de acessibilidade e proponha três melhorias."
      }
  , Topic
      { slug = "projeto-final"
      , title = "Trabalho de conclusão"
      , track = Career
      , prereqs = ["engenharia-de-software", "servicos-web", "algoritmos"]
      , summary =
          "Escolher um problema, pesquisar, construir, avaliar e apresentar um projeto seu do começo ao fim."
      , goals =
          [ "Transformar um interesse em um problema de pesquisa claro e viável"
          , "Montar um plano de projeto com cronograma e critérios de sucesso"
          , "Buscar e organizar referências que sustentem o seu trabalho"
          , "Avaliar os resultados com dados e apresentar as conclusões"
          ]
      , resources =
          [ Resource
              "Curso completo no YouTube: Metodologia Científica (UNIVESP)"
              "https://www.youtube.com/playlist?list=PLxI8Can9yAHcZW4W6dht9temszDfmDsif"
          , Resource "Portal de Periódicos CAPES" "https://www.periodicos.capes.gov.br/"
          , Resource "SciELO: artigos científicos gratuitos" "https://www.scielo.br/"
          ]
      , project =
          "Escolha um problema real da sua comunidade, escreva uma proposta de uma página, construa um software que o resolva, meça se funcionou e apresente tudo em um relatório curto."
      }
  , Topic
      { slug = "carreira-e-entrevistas"
      , title = "Portfólio e carreira"
      , track = Career
      , prereqs = ["algoritmos", "terminal-git"]
      , summary = "Portfólio, currículo, código aberto, estágio e entrevistas técnicas."
      , goals =
          [ "Montar um currículo de uma página focado em projetos"
          , "Criar um perfil no LinkedIn e no GitHub que mostre o seu trabalho"
          , "Fazer a sua primeira contribuição para um projeto de código aberto"
          , "Responder perguntas de RH e resolver problemas em entrevistas técnicas"
          ]
      , resources =
          [ Resource
              "Curso completo no YouTube: Como conseguir emprego em TI do zero (Daniel Carneiro)"
              "https://www.youtube.com/playlist?list=PLam4rmrQWtdDykWisyroALeSxsF2kAZkO"
          , Resource
              "Como contribuir com código aberto (Open Source Guides)"
              "https://opensource.guide/pt/how-to-contribute/"
          , Resource "Tech Interview Handbook (em inglês)" "https://www.techinterviewhandbook.org/"
          ]
      , project =
          "Monte um portfólio público com três projetos seus documentados no GitHub, um currículo de uma página e um pull request aceito em um projeto de código aberto."
      }
  ]
