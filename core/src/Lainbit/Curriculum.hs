module Lainbit.Curriculum
  ( curriculum
  , stages
  , essentials
  , stepOf
  , stageOf
  ) where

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
        ]
    )

stages :: [Stage]
stages =
  [ Stage
      { name = "Primeiros programas"
      , summary = "Escrever, rodar e consertar programas pequenos, com a matemática que eles pedem."
      , slugs =
          [ "primeiro-programa"
          , "funcoes-e-colecoes"
          , "terminal-git"
          , "matematica-de-base"
          ]
      }
  , Stage
      { name = "Programar com método"
      , summary = "Planejar antes de digitar, ler a documentação e provar o que o código faz."
      , slugs =
          [ "desenho-de-programas"
          , "ler-documentacao"
          , "matematica-discreta"
          , "orientacao-a-objetos"
          , "paginas-web"
          ]
      }
  , Stage
      { name = "A web e os dados"
      , summary = "Páginas vivas, tabelas bem desenhadas, testes e as primeiras estruturas de dados."
      , slugs =
          [ "javascript-no-navegador"
          , "modelagem-e-sql"
          , "testes-e-refatoracao"
          , "como-computador-funciona"
          , "estruturas-dados"
          ]
      }
  , Stage
      { name = "Algoritmos"
      , summary = "Resolver problemas com custo conhecido e descer até o C."
      , slugs =
          [ "algoritmos"
          , "calculo"
          , "servicos-web"
          , "programar-em-c"
          , "algebra-linear"
          ]
      }
  , Stage
      { name = "Dentro da máquina"
      , summary = "Memória, processador, grafos e o trabalho em equipe."
      , slugs =
          [ "arquitetura-de-computadores"
          , "c-e-memoria"
          , "algoritmos-em-grafos"
          , "engenharia-de-software"
          , "interacao-humano-computador"
          , "probabilidade"
          ]
      }
  , Stage
      { name = "Sistemas e redes"
      , summary = "O sistema operacional, a internet, a estatística e o código aberto."
      , slugs =
          [ "sistemas-operacionais"
          , "redes"
          , "estatistica"
          , "automatos-computabilidade"
          , "codigo-aberto"
          , "etica-e-privacidade"
          ]
      }
  , Stage
      { name = "Teoria e escala"
      , summary = "Paradigmas, bancos de dados, segurança e os limites do que dá para computar."
      , slugs =
          [ "paradigmas-de-programacao"
          , "bancos-de-dados"
          , "seguranca"
          , "complexidade"
          , "inteligencia-artificial"
          ]
      }
  , Stage
      { name = "Formatura"
      , summary = "Interpretadores, aprendizado de máquina, sistemas distribuídos e o seu projeto final."
      , slugs =
          [ "interpretadores"
          , "machine-learning"
          , "sistemas-distribuidos"
          , "carreira-e-entrevistas"
          , "projeto-final"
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
      , title = "Seu primeiro programa"
      , track = Foundations
      , prereqs = []
      , summary = "Escrever, rodar e consertar programas curtos em Python, sem saber nada antes."
      , goals =
          [ "Prever no papel o que um programa de dez linhas vai mostrar"
          , "Ler uma mensagem de erro e achar a linha do problema"
          , "Trocar linhas repetidas por um laço"
          , "Dividir um problema do dia a dia em passos que o computador entende"
          ]
      , resources =
          [ Resource "Pense em Python, em português" "https://penseallen.github.io/PensePython2e/"
          , Resource
              "Pensamento Computacional com Python (USP)"
              "https://panda.ime.usp.br/cc110/static/cc110/"
          , Resource
              "Python Tutor, para ver o programa passo a passo (em inglês)"
              "https://pythontutor.com"
          ]
      , project = "Faça um jogo de adivinhar o número: o programa sorteia, dá dicas de maior ou menor e conta as tentativas."
      }
  , Topic
      { slug = "funcoes-e-colecoes"
      , title = "Funções, listas e arquivos"
      , track = Foundations
      , prereqs = ["primeiro-programa"]
      , summary = "Dar nome a pedaços de código e guardar muitos dados de uma vez."
      , goals =
          [ "Escrever uma função que devolve valor em vez de imprimir"
          , "Escolher entre lista, dicionário e conjunto e justificar"
          , "Explicar por que mudar uma lista dentro de uma função muda a lista de fora"
          , "Processar um arquivo com mil linhas sem abrir o editor"
          ]
      , resources =
          [ Resource "Pense em Python, em português" "https://penseallen.github.io/PensePython2e/"
          , Resource
              "Tutorial oficial do Python, em português"
              "https://docs.python.org/pt-br/3/tutorial/"
          ]
      , project = "Crie um controle de gastos que lê um CSV, soma por categoria e grava um resumo do mês."
      }
  , Topic
      { slug = "terminal-git"
      , title = "Terminal e Git"
      , track = Foundations
      , prereqs = []
      , summary = "A oficina onde todo o resto acontece."
      , goals =
          [ "Combinar comandos com pipes e redirecionamento"
          , "Explicar o que são commit, branch e HEAD no grafo do Git"
          , "Desfazer um erro com reflog sem entrar em pânico"
          ]
      , resources =
          [ Resource "The Missing Semester (MIT) (em inglês)" "https://missing.csail.mit.edu"
          , Resource "Pro Git, em português" "https://git-scm.com/book/pt-br/v2"
          ]
      , project = "Versione seus dotfiles com um script que configura uma máquina nova."
      }
  , Topic
      { slug = "desenho-de-programas"
      , title = "Desenhar programas"
      , track = Foundations
      , prereqs = ["funcoes-e-colecoes"]
      , summary = "Sair do código que funciona por sorte para o código que você consegue explicar e mudar."
      , goals =
          [ "Planejar um programa no papel antes de abrir o editor"
          , "Mudar um requisito alterando um só lugar do código"
          , "Explicar seu programa em voz alta para alguém que não programa"
          , "Conferir funções com assert"
          ]
      , resources =
          [ Resource "Pense em Python, em português" "https://penseallen.github.io/PensePython2e/"
          , Resource
              "FAQ de programação do Python, em português"
              "https://docs.python.org/pt-br/3/faq/programming.html"
          , Resource "Composing Programs (em inglês)" "https://composingprograms.com"
          ]
      , project = "Faça uma agenda de contatos no terminal com busca, edição e gravação em arquivo, separada em módulos."
      }
  , Topic
      { slug = "orientacao-a-objetos"
      , title = "Orientação a objetos"
      , track = Foundations
      , prereqs = ["desenho-de-programas"]
      , summary = "Classes, objetos e interfaces, e quando eles ajudam em vez de atrapalhar."
      , goals =
          [ "Modelar um pequeno sistema com classes, atributos e métodos bem escolhidos"
          , "Proteger o estado de um objeto com encapsulamento e validação"
          , "Trocar uma hierarquia de herança por composição e explicar o ganho"
          , "Usar interfaces para que partes do programa troquem de implementação sem mudar o resto"
          ]
      , resources =
          [ Resource
              "Tutorial do Python: Classes"
              "https://docs.python.org/pt-br/3/tutorial/classes.html"
          , Resource
              "Apostila Java e Orientação a Objetos (Alura/Caelum)"
              "https://www.alura.com.br/apostila-java-orientacao-objetos"
          , Resource
              "Refactoring Guru: Padrões de projeto"
              "https://refactoring.guru/pt-br/design-patterns"
          ]
      , project = "Faça um sistema de biblioteca em que livros, usuários e empréstimos são objetos, com uma interface de notificação que pode mandar aviso por e-mail ou pelo terminal."
      }
  ]

mathematics :: [Topic]
mathematics =
  [ Topic
      { slug = "matematica-de-base"
      , title = "Matemática para começar"
      , track = Mathematics
      , prereqs = []
      , summary = "As ferramentas do ensino médio que a computação usa o tempo todo."
      , goals =
          [ "Dizer quantas vezes dá para dividir um milhão por dois até chegar a um"
          , "Comparar no gráfico o crescimento de n, n² e 2ⁿ"
          , "Transformar um problema escrito em equação e resolver"
          , "Calcular 1 + 2 + ... + n sem somar termo a termo"
          ]
      , resources =
          [ Resource
              "Pré-cálculo, um livro colaborativo (UFRGS)"
              "https://www.ufrgs.br/reamat/PreCalculo/livro/main.html"
          , Resource
              "Matemática Básica MA091 (Unicamp)"
              "https://www.ime.unicamp.br/~chico/ma091/"
          ]
      , project = "Monte uma tabela que simula uma dívida com juros compostos e descubra, com logaritmo, quando ela dobra."
      }
  , Topic
      { slug = "matematica-discreta"
      , title = "Matemática discreta"
      , track = Mathematics
      , prereqs = ["matematica-de-base", "funcoes-e-colecoes"]
      , summary = "Lógica, provas, conjuntos, contagem e grafos."
      , goals =
          [ "Provar uma propriedade por indução"
          , "Escrever uma prova por contradição"
          , "Contar com combinações e com o princípio da casa dos pombos"
          , "Definir relação de equivalência e de ordem com exemplos"
          ]
      , resources =
          [ Resource
              "Mathematics for Computer Science (MIT 6.042J) (em inglês)"
              "https://ocw.mit.edu/courses/6-042j-mathematics-for-computer-science-fall-2010/"
          ]
      , project = "Faça um verificador de tautologias: recebe uma fórmula e imprime a tabela-verdade."
      }
  , Topic
      { slug = "logica-para-computacao"
      , title = "Lógica para computação"
      , track = Mathematics
      , prereqs = ["matematica-discreta"]
      , summary = "Lógica proposicional e de predicados, dedução natural e problemas SAT."
      , goals =
          [ "Montar a tabela-verdade de uma fórmula e dizer se ela é tautologia"
          , "Traduzir frases do português para lógica de predicados com quantificadores"
          , "Escrever uma prova em dedução natural para um argumento simples"
          , "Converter uma fórmula para forma normal conjuntiva e resolvê-la com um resolvedor SAT"
          ]
      , resources =
          [ Resource
              "Apostila de Lógica para Computação (UFPE)"
              "https://www.cin.ufpe.br/~mlogica/livros/Apostila_joao_victor.pdf"
          , Resource
              "Teoria da Computação: complexidade e lógica computacional (SBC)"
              "https://books-sol.sbc.org.br/index.php/sbc/catalog/download/68/297/550?inline=1"
          , Resource
              "forall x: Calgary, livro aberto de lógica (em inglês)"
              "https://forallx.openlogicproject.org/"
          ]
      , project = "Faça um verificador de tautologias: recebe uma fórmula e imprime a tabela-verdade."
      }
  , Topic
      { slug = "teoria-dos-numeros"
      , title = "Teoria dos números"
      , track = Mathematics
      , prereqs = ["matematica-discreta"]
      , summary = "Divisibilidade, primos e aritmética modular, a base da criptografia."
      , goals =
          [ "Calcular o MDC e o inverso modular com o algoritmo de Euclides estendido"
          , "Gerar todos os primos até um milhão com o crivo de Eratóstenes"
          , "Calcular potências grandes módulo n com exponenciação rápida"
          , "Explicar por que o RSA funciona usando o pequeno teorema de Fermat"
          ]
      , resources =
          [ Resource
              "Apostila de Aritmética do PIC (OBMEP)"
              "https://www.obmep.org.br/docs/aritmetica.pdf"
          , Resource
              "Criptografia na Khan Academy"
              "https://pt.khanacademy.org/computing/computer-science/cryptography"
          , Resource
              "Elementary Number Theory, de William Stein (em inglês)"
              "https://wstein.org/ent/"
          ]
      , project = "Faça um RSA de brinquedo: gera duas chaves a partir de dois primos, cifra uma mensagem curta e depois decifra de volta."
      }
  , Topic
      { slug = "calculo"
      , title = "Cálculo"
      , track = Mathematics
      , prereqs = ["matematica-de-base"]
      , summary = "A matemática do que muda: velocidade, área e o melhor ponto possível."
      , goals =
          [ "Achar o ponto mínimo de uma função e provar que é mínimo"
          , "Derivar uma composição de funções sem consultar tabela"
          , "Estimar uma área no computador e comparar com a integral exata"
          , "Explicar por que o gradiente aponta para onde a função mais cresce"
          ]
      , resources =
          [ Resource
              "OpenStax Calculus, volume 1 (em inglês)"
              "https://openstax.org/details/books/calculus-volume-1"
          , Resource
              "Pré-cálculo, um livro colaborativo (UFRGS), para revisar"
              "https://www.ufrgs.br/reamat/PreCalculo/livro/main.html"
          ]
      , project = "Escreva um programa que acha o mínimo de uma função descendo pela derivada e mostre o caminho em um gráfico."
      }
  , Topic
      { slug = "algebra-linear"
      , title = "Álgebra linear"
      , track = Mathematics
      , prereqs = ["matematica-de-base", "funcoes-e-colecoes"]
      , summary = "Vetores, matrizes e transformações, com intuição geométrica."
      , goals =
          [ "Ver uma matriz como transformação linear"
          , "Resolver sistemas por eliminação de Gauss"
          , "Explicar autovalores e autovetores com um desenho"
          ]
      , resources =
          [ Resource
              "Álgebra Linear, um livro colaborativo (UFRGS)"
              "https://www.ufrgs.br/reamat/AlgebraLinear/livro/main.html"
          , Resource
              "Linear Algebra, Gilbert Strang (MIT 18.06SC) (em inglês)"
              "https://ocw.mit.edu/courses/18-06sc-linear-algebra-fall-2011/"
          ]
      , project = "Implemente o PageRank com iteração de potência sobre um grafo pequeno."
      }
  , Topic
      { slug = "calculo-varias-variaveis"
      , title = "Cálculo de várias variáveis"
      , track = Mathematics
      , prereqs = ["calculo", "algebra-linear"]
      , summary = "Derivadas parciais, gradiente e integrais múltiplas, a matemática do aprendizado de máquina."
      , goals =
          [ "Calcular derivadas parciais e o gradiente de uma função de duas variáveis"
          , "Usar a regra da cadeia para derivar uma composição de funções, como numa rede neural"
          , "Encontrar máximos e mínimos com e sem restrição"
          , "Calcular áreas e volumes com integrais duplas"
          ]
      , resources =
          [ Resource
              "Cálculo de várias variáveis na Khan Academy"
              "https://pt.khanacademy.org/math/multivariable-calculus"
          , Resource
              "OpenStax Calculus Volume 3 (em inglês)"
              "https://openstax.org/details/books/calculus-volume-3"
          ]
      , project = "Faça um programa que desenha as curvas de nível de uma função e mostra a descida do gradiente caminhando até o mínimo."
      }
  , Topic
      { slug = "probabilidade"
      , title = "Probabilidade e informação"
      , track = Mathematics
      , prereqs = ["matematica-discreta", "calculo"]
      , summary = "Raciocinar sob incerteza e medir informação."
      , goals =
          [ "Aplicar o teorema de Bayes em um problema real"
          , "Calcular esperança e variância de uma variável aleatória"
          , "Explicar entropia como surpresa média"
          ]
      , resources =
          [ Resource
              "Seeing Theory, probabilidade com desenhos (em inglês)"
              "https://seeing-theory.brown.edu"
          , Resource
              "Information Theory, Inference, and Learning Algorithms (em inglês)"
              "https://www.inference.org.uk/mackay/itila/"
          ]
      , project = "Escreva um compressor de Huffman e compare a taxa obtida com a entropia do texto."
      }
  , Topic
      { slug = "estatistica"
      , title = "Estatística com dados"
      , track = Mathematics
      , prereqs = ["probabilidade", "funcoes-e-colecoes"]
      , summary = "Tirar conclusões de dados sem se enganar, e notar quando alguém quer enganar você."
      , goals =
          [ "Escolher entre média e mediana para descrever salários"
          , "Explicar o que um valor p não diz"
          , "Achar o truque em um gráfico publicado em jornal"
          , "Limpar uma tabela real com dados faltando"
          ]
      , resources =
          [ Resource
              "Seeing Theory, probabilidade e estatística com desenhos (em inglês)"
              "https://seeing-theory.brown.edu"
          , Resource
              "Think Stats, com Python (em inglês)"
              "https://greenteapress.com/wp/think-stats-2e/"
          , Resource
              "OpenStax Introductory Statistics (em inglês)"
              "https://openstax.org/details/books/introductory-statistics-2e"
          ]
      , project = "Pegue uma base aberta do governo sobre a sua cidade, faça uma pergunta e responda em uma página com gráficos e a margem de erro."
      }
  , Topic
      { slug = "metodos-numericos"
      , title = "Métodos numéricos"
      , track = Mathematics
      , prereqs = ["calculo", "algebra-linear", "funcoes-e-colecoes"]
      , summary = "Resolver no computador as contas que ninguém resolve no papel."
      , goals =
          [ "Mostrar um caso em que somar em outra ordem muda o resultado"
          , "Estimar a ordem de convergência de um método"
          , "Escolher o método certo e justificar pelo custo e pelo erro"
          ]
      , resources =
          [ Resource
              "Cálculo Numérico, versão Python (UFRGS)"
              "https://www.ufrgs.br/reamat/CalculoNumerico/livro-py/main.html"
          , Resource
              "Python Programming and Numerical Methods (em inglês)"
              "https://pythonnumericalmethods.studentorg.berkeley.edu/notebooks/Index.html"
          ]
      , project = "Simule a órbita de um planeta com Euler e com Runge-Kutta e compare como a energia se perde em cada um."
      }
  , Topic
      { slug = "otimizacao"
      , title = "Otimização e pesquisa operacional"
      , track = Mathematics
      , prereqs = ["algebra-linear", "calculo"]
      , summary = "Programação linear, inteira e heurísticas para escolher o melhor plano possível."
      , goals =
          [ "Modelar um problema de produção como programa linear"
          , "Resolver um programa linear pequeno à mão com o simplex"
          , "Modelar uma escala ou mochila com variáveis binárias e resolver com um resolvedor"
          , "Implementar uma busca local para o caixeiro viajante e comparar com a solução ótima"
          ]
      , resources =
          [ Resource
              "Google OR-Tools: guias de otimização"
              "https://developers.google.com/optimization?hl=pt-br"
          , Resource "Documentação do PuLP (em inglês)" "https://coin-or.github.io/pulp/"
          , Resource
              "MIT 15.053 Optimization Methods (em inglês)"
              "https://ocw.mit.edu/courses/15-053-optimization-methods-in-management-science-spring-2013/"
          ]
      , project = "Faça um montador de cardápio barato: escolhe alimentos que cumprem as necessidades de nutrientes do dia pelo menor preço usando programação linear."
      }
  ]

algorithms :: [Topic]
algorithms =
  [ Topic
      { slug = "estruturas-dados"
      , title = "Estruturas de dados"
      , track = Algorithms
      , prereqs = ["desenho-de-programas", "matematica-discreta"]
      , summary = "Listas, árvores, heaps e hash tables, mutáveis e persistentes."
      , goals =
          [ "Analisar custo com notação O, incluindo custo amortizado"
          , "Implementar uma árvore balanceada persistente"
          , "Explicar colisões e fator de carga em hash tables"
          ]
      , resources =
          [ Resource
              "Algoritmos em Python, curso em português"
              "https://algoritmosempython.com.br"
          , Resource
              "Introduction to Algorithms (MIT 6.006) (em inglês)"
              "https://ocw.mit.edu/courses/6-006-introduction-to-algorithms-spring-2020/"
          , Resource
              "Algorithms, Sedgewick e Wayne (em inglês)"
              "https://algs4.cs.princeton.edu/home/"
          ]
      , project = "Implemente um dicionário com árvore rubro-negra e confira os invariantes com testes gerados ao acaso."
      }
  , Topic
      { slug = "algoritmos"
      , title = "Projeto de algoritmos"
      , track = Algorithms
      , prereqs = ["estruturas-dados"]
      , summary = "Dividir e conquistar, guloso, programação dinâmica e grafos."
      , goals =
          [ "Formular um problema de programação dinâmica pela recorrência"
          , "Provar que um algoritmo guloso é ótimo"
          , "Comparar na prática merge sort, quicksort e ordenação por contagem"
          , "Resolver recorrências com o teorema mestre"
          ]
      , resources =
          [ Resource
              "Análise de Algoritmos, Paulo Feofiloff (USP)"
              "https://users.ime.usp.br/~pf/analise_de_algoritmos/"
          , Resource
              "Algorithms, Jeff Erickson (em inglês)"
              "https://jeffe.cs.illinois.edu/teaching/algorithms/"
          ]
      , project = "Faça um diff de arquivos com subsequência comum máxima."
      }
  , Topic
      { slug = "algoritmos-em-grafos"
      , title = "Algoritmos em grafos"
      , track = Algorithms
      , prereqs = ["algoritmos"]
      , summary = "Busca em largura e profundidade, caminhos mínimos, árvores geradoras e fluxo."
      , goals =
          [ "Implementar busca em largura e profundidade e achar componentes conexas"
          , "Implementar Dijkstra com heap e comparar com BFS"
          , "Construir uma árvore geradora mínima com Kruskal e union-find"
          , "Calcular o fluxo máximo de uma rede com Ford-Fulkerson"
          ]
      , resources =
          [ Resource
              "Algoritmos para Grafos, de Paulo Feofiloff (IME-USP)"
              "https://www.ime.usp.br/~pf/algoritmos_para_grafos/"
          , Resource
              "Uma Introdução Sucinta à Teoria dos Grafos (IME-USP)"
              "https://www.ime.usp.br/~pf/teoriadosgrafos/"
          , Resource "CP-Algorithms: grafos (em inglês)" "https://cp-algorithms.com/"
          ]
      , project = "Faça um planejador de rotas de ônibus da sua cidade: lê as paradas e os tempos entre elas e mostra o caminho mais rápido com Dijkstra."
      }
  , Topic
      { slug = "programacao-competitiva"
      , title = "Maratona de programação"
      , track = Algorithms
      , prereqs = ["algoritmos"]
      , summary = "Resolver problemas difíceis contra o relógio, sozinho ou em equipe."
      , goals =
          [ "Resolver cinquenta problemas de um juiz online"
          , "Participar de uma prova inteira e refazer depois o que não saiu"
          , "Manter um caderno próprio de códigos testados"
          , "Explicar uma solução sua para outra pessoa do time"
          ]
      , resources =
          [ Resource
              "MOJ, juiz online brasileiro com problemas livres"
              "https://moj.naquadah.com.br"
          , Resource
              "Competitive Programmer's Handbook (em inglês)"
              "https://cses.fi/book/index.php"
          , Resource
              "Olimpíada Brasileira de Informática, provas e prática"
              "https://olimpiada.ic.unicamp.br"
          ]
      , project = "Escreva um problema inédito com enunciado, casos de teste e duas soluções, uma lenta e uma rápida, e peça para amigos resolverem."
      }
  , Topic
      { slug = "algoritmos-avancados"
      , title = "Algoritmos avançados"
      , track = Algorithms
      , prereqs = ["algoritmos", "probabilidade"]
      , summary = "Fluxo, aleatorização e aproximação."
      , goals =
          [ "Reduzir um problema a fluxo máximo"
          , "Analisar um algoritmo aleatorizado pela esperança"
          , "Dar um algoritmo de aproximação com garantia provada"
          ]
      , resources =
          [ Resource
              "Design and Analysis of Algorithms (MIT 6.046J) (em inglês)"
              "https://ocw.mit.edu/courses/6-046j-design-and-analysis-of-algorithms-spring-2015/"
          ]
      , project = "Implemente um Bloom filter e compare a taxa de falsos positivos com a teoria."
      }
  ]

systems :: [Topic]
systems =
  [ Topic
      { slug = "como-computador-funciona"
      , title = "Do NAND ao computador"
      , track = Systems
      , prereqs = ["primeiro-programa"]
      , summary = "Portas lógicas, ALU, memória e CPU, montadas por você."
      , goals =
          [ "Construir AND, OR e NOT usando só NAND"
          , "Converter entre binário, hexadecimal e complemento de dois"
          , "Descrever o ciclo de busca, decodificação e execução"
          ]
      , resources = [Resource "Nand2Tetris (em inglês)" "https://www.nand2tetris.org"]
      , project = "Simule uma ALU de 16 bits em qualquer linguagem, partindo só de uma função nand."
      }
  , Topic
      { slug = "programar-em-c"
      , title = "Programar em C"
      , track = Systems
      , prereqs = ["desenho-de-programas", "terminal-git"]
      , summary = "Uma segunda linguagem, pequena e direta, para chegar perto da máquina."
      , goals =
          [ "Reescrever em C um programa seu feito em Python"
          , "Explicar cada asterisco e cada e comercial de um trecho de código"
          , "Compilar sem nenhum aviso com -Wall e -Wextra"
          , "Evitar estouro ao ler uma linha de texto"
          ]
      , resources =
          [ Resource
              "Projeto de Algoritmos em C, Paulo Feofiloff (USP)"
              "https://users.ime.usp.br/~pf/algoritmos/"
          , Resource "Beej's Guide to C Programming (em inglês)" "https://beej.us/guide/bgc/"
          ]
      , project = "Faça sua versão do comando wc: conta linhas, palavras e bytes de um ou mais arquivos e bate com a original."
      }
  , Topic
      { slug = "arquitetura-de-computadores"
      , title = "Arquitetura de computadores"
      , track = Systems
      , prereqs = ["como-computador-funciona"]
      , summary = "Como um processador faz bilhões de instruções por segundo e onde ele perde tempo."
      , goals =
          [ "Calcular o tempo de execução a partir de ciclos por instrução"
          , "Simular à mão uma cache pequena para uma lista de endereços"
          , "Escrever uma função curta em assembly RISC-V"
          , "Explicar por que mais gigahertz não garante mais velocidade"
          ]
      , resources =
          [ Resource
              "An Introduction to Assembly Programming with RISC-V, livro de um professor da Unicamp (em inglês)"
              "https://riscv-programming.org"
          , Resource "Dive into Systems (em inglês)" "https://diveintosystems.org"
          ]
      , project = "Escreva um simulador de cache que lê uma lista de endereços e mostra acertos e falhas para cada configuração."
      }
  , Topic
      { slug = "c-e-memoria"
      , title = "C, memória e assembly"
      , track = Systems
      , prereqs = ["programar-em-c", "arquitetura-de-computadores"]
      , summary = "O que o seu programa vira quando chega na máquina."
      , goals =
          [ "Desenhar stack e heap durante uma chamada de função"
          , "Ler o assembly gerado para um laço simples"
          , "Explicar por que percorrer uma matriz por colunas é mais lento"
          , "Achar um uso de memória inválido com um sanitizer"
          ]
      , resources = [Resource "Dive into Systems (em inglês)" "https://diveintosystems.org"]
      , project = "Escreva seu próprio malloc e free."
      }
  , Topic
      { slug = "sistemas-operacionais"
      , title = "Sistemas operacionais"
      , track = Systems
      , prereqs = ["c-e-memoria"]
      , summary = "Processos, memória virtual, concorrência e sistemas de arquivos."
      , goals =
          [ "Explicar fork, exec e wait"
          , "Traduzir um endereço virtual pela tabela de páginas"
          , "Identificar e corrigir uma condição de corrida"
          , "Explicar como journaling protege um sistema de arquivos"
          ]
      , resources =
          [ Resource
              "Sistemas Operacionais: Conceitos e Mecanismos, Carlos Maziero (UFPR)"
              "https://wiki.inf.ufpr.br/maziero/doku.php?id=socm:start"
          , Resource
              "Operating Systems: Three Easy Pieces (em inglês)"
              "https://pages.cs.wisc.edu/~remzi/OSTEP/"
          , Resource
              "Operating System Engineering (MIT 6.1810) (em inglês)"
              "https://pdos.csail.mit.edu/6.1810/"
          ]
      , project = "Escreva um shell com pipes, redirecionamento e jobs em background."
      }
  , Topic
      { slug = "sistemas-embarcados"
      , title = "Sistemas embarcados"
      , track = Systems
      , prereqs = ["c-e-memoria"]
      , summary = "Programas que vivem dentro de coisas: sensores, motores e pouca memória."
      , goals =
          [ "Ler a folha de dados de um sensor e achar a faixa de tensão"
          , "Piscar dois LEDs em ritmos diferentes sem travar o programa"
          , "Medir quanta memória o seu programa usa"
          ]
      , resources =
          [ Resource
              "Documentação do Wokwi, simulador gratuito (em inglês)"
              "https://docs.wokwi.com"
          , Resource "Arduino, guias oficiais (em inglês)" "https://docs.arduino.cc/learn/"
          ]
      , project = "Monte no simulador uma estação que mede temperatura, mostra no visor e avisa quando passa do limite."
      }
  , Topic
      { slug = "computacao-paralela"
      , title = "Computação paralela"
      , track = Systems
      , prereqs = ["algoritmos", "sistemas-operacionais"]
      , summary = "Dividir o trabalho entre muitos núcleos e descobrir quando isso não ajuda."
      , goals =
          [ "Medir a aceleração com 1, 2 e 4 núcleos e explicar a curva"
          , "Achar a parte sequencial que limita um programa"
          , "Corrigir uma soma paralela que dá resultado diferente a cada vez"
          ]
      , resources =
          [ Resource
              "OpenMP, tutorial do LLNL (em inglês)"
              "https://hpc-tutorials.llnl.gov/openmp/"
          , Resource "MPI, tutorial do LLNL (em inglês)" "https://hpc-tutorials.llnl.gov/mpi/"
          , Resource "Programming Parallel Computers (em inglês)" "https://ppc.cs.aalto.fi"
          ]
      , project = "Gere o conjunto de Mandelbrot em sequência e em paralelo, e apresente o gráfico de tempo por número de núcleos."
      }
  , Topic
      { slug = "desempenho"
      , title = "Desempenho e profiling"
      , track = Systems
      , prereqs = ["c-e-memoria", "algoritmos"]
      , summary = "Medir antes de otimizar: cache, profilers e benchmarks honestos."
      , goals =
          [ "Escrever um benchmark honesto, com aquecimento e várias repetições, e reportar a mediana"
          , "Encontrar a função mais lenta de um programa usando cProfile e um flame graph"
          , "Mostrar com números a diferença entre percorrer uma matriz por linha e por coluna"
          , "Acelerar um programa real trocando o algoritmo e medir o ganho antes e depois"
          ]
      , resources =
          [ Resource
              "Documentação do Python: os profilers (cProfile)"
              "https://docs.python.org/pt-br/3/library/profile.html"
          , Resource
              "Documentação do Python: timeit"
              "https://docs.python.org/pt-br/3/library/timeit.html"
          , Resource
              "Brendan Gregg: exemplos de perf no Linux (em inglês)"
              "https://www.brendangregg.com/perf.html"
          ]
      , project = "Faça um mini laboratório de desempenho: compare três formas de somar uma matriz grande, meça cada uma com repetições e mostre os tempos em uma tabela."
      }
  ]

networks :: [Topic]
networks =
  [ Topic
      { slug = "redes"
      , title = "Redes"
      , track = Networks
      , prereqs = ["c-e-memoria"]
      , summary = "Do pacote ao HTTP: o que acontece quando você abre um site."
      , goals =
          [ "Descrever o handshake do TCP e para que serve cada passo"
          , "Seguir uma consulta de DNS do começo ao fim"
          , "Explicar o que o TLS garante e o que não garante"
          ]
      , resources =
          [ Resource
              "Beej's Guide to Network Programming (em inglês)"
              "https://beej.us/guide/bgnet/"
          , Resource "High Performance Browser Networking (em inglês)" "https://hpbn.co"
          ]
      , project = "Faça um servidor HTTP/1.1 em cima de sockets puros."
      }
  , Topic
      { slug = "seguranca"
      , title = "Segurança e criptografia"
      , track = Networks
      , prereqs = ["redes", "servicos-web", "matematica-discreta"]
      , summary = "Pensar como quem ataca para construir melhor."
      , goals =
          [ "Montar um modelo de ameaças para um app seu"
          , "Explicar um buffer overflow e suas mitigações"
          , "Diferenciar hash, MAC, cifra e assinatura"
          ]
      , resources =
          [ Resource "OWASP Top 10, em português" "https://top10.owasp.org/2021/pt-BR/"
          , Resource "Cryptopals (em inglês)" "https://cryptopals.com"
          , Resource
              "Computer Systems Security (MIT 6.858) (em inglês)"
              "https://ocw.mit.edu/courses/6-858-computer-systems-security-fall-2014/"
          ]
      , project = "Monte no seu computador um app vulnerável a injeção de SQL e XSS, explore cada falha e corrija."
      }
  , Topic
      { slug = "seguranca-web"
      , title = "Segurança de aplicações web"
      , track = Networks
      , prereqs = ["seguranca"]
      , summary = "OWASP Top 10, injeção, XSS, autenticação e sessões, do jeito de quem defende."
      , goals =
          [ "Corrigir uma consulta vulnerável a SQL injection usando parâmetros"
          , "Bloquear um XSS armazenado escapando a saída e ativando uma CSP"
          , "Guardar senhas com hash lento e sal, nunca em texto puro"
          , "Revisar as rotas de uma aplicação e garantir que cada uma confere quem pode acessar o quê"
          ]
      , resources =
          [ Resource "OWASP Top 10 (2021) em português" "https://top10.owasp.org/2021/pt-BR/"
          , Resource "MDN: Segurança Web" "https://developer.mozilla.org/pt-BR/docs/Web/Security"
          , Resource
              "PortSwigger Web Security Academy, laboratórios gratuitos (em inglês)"
              "https://portswigger.net/web-security"
          ]
      , project = "Faça um app de recados propositalmente vulnerável a SQL injection e XSS, escreva um teste que prove cada falha e depois corrija as duas."
      }
  , Topic
      { slug = "criptografia"
      , title = "Criptografia moderna"
      , track = Networks
      , prereqs = ["seguranca", "complexidade"]
      , summary = "A matemática que deixa dois desconhecidos guardarem segredo em público."
      , goals =
          [ "Quebrar uma cifra que reaproveita a chave"
          , "Explicar por que não se inventa a própria criptografia em produção"
          , "Calcular um RSA pequeno à mão"
          , "Escolher primitivas para um aplicativo de mensagens"
          ]
      , resources =
          [ Resource
              "A Graduate Course in Applied Cryptography (em inglês)"
              "https://toc.cryptobook.us"
          , Resource "CryptoHack, desafios (em inglês)" "https://cryptohack.org"
          , Resource "Cryptopals (em inglês)" "https://cryptopals.com"
          ]
      , project = "Resolva o primeiro set do Cryptopals na linguagem que preferir e escreva como cada ataque funciona."
      }
  , Topic
      { slug = "hacking-etico"
      , title = "Segurança ofensiva e CTF"
      , track = Networks
      , prereqs = ["seguranca", "c-e-memoria"]
      , summary = "Aprender a defender atacando em ambientes autorizados: CTFs, engenharia reversa e exploração."
      , goals =
          [ "Resolver os primeiros níveis do Bandit no OverTheWire usando só o terminal"
          , "Completar desafios iniciantes do picoCTF em pelo menos três categorias"
          , "Abrir um executável pequeno no GDB e descobrir a senha que ele espera"
          , "Explicar um estouro de buffer em um programa seu e corrigi-lo com uma função segura"
          ]
      , resources =
          [ Resource "picoCTF, CTF gratuito para estudantes (em inglês)" "https://picoctf.org/"
          , Resource "OverTheWire: Bandit (em inglês)" "https://overthewire.org/wargames/bandit/"
          , Resource
              "Fundamentos de Engenharia Reversa, livro gratuito do Mente Binária"
              "https://mentebinaria.gitbook.io/engenharia-reversa"
          ]
      , project = "Faça um crackme seu: um programa em C que pede uma senha, troque com um colega para cada um descobrir a do outro no GDB e escrevam juntos como deixar o programa mais seguro."
      }
  , Topic
      { slug = "sistemas-distribuidos"
      , title = "Sistemas distribuídos"
      , track = Networks
      , prereqs = ["redes", "bancos-de-dados"]
      , summary = "Consenso, replicação e falhas parciais."
      , goals =
          [ "Explicar o teorema CAP sem simplificar demais"
          , "Descrever eleição e replicação de log no Raft"
          , "Projetar uma operação idempotente"
          ]
      , resources =
          [ Resource
              "Notas de Aula em Sistemas Distribuídos, em português"
              "https://lasarojc.github.io/ds_notes/"
          , Resource
              "Distributed Systems (MIT 6.824) (em inglês)"
              "https://pdos.csail.mit.edu/6.824/"
          , Resource "Visualização do Raft (em inglês)" "https://raft.github.io"
          ]
      , project = "Implemente Raft e derrube nós de propósito para testar."
      }
  ]

databases :: [Topic]
databases =
  [ Topic
      { slug = "modelagem-e-sql"
      , title = "Modelagem de dados e SQL"
      , track = Databases
      , prereqs = ["funcoes-e-colecoes"]
      , summary = "Organizar informação em tabelas e fazer perguntas a elas."
      , goals =
          [ "Desenhar as tabelas de um pequeno negócio real"
          , "Responder a uma pergunta que cruza três tabelas"
          , "Explicar por que repetir o mesmo dado em dois lugares dá problema"
          , "Escrever uma consulta que não aceita injeção de SQL"
          ]
      , resources =
          [ Resource
              "PostgreSQL Prático, livro em português"
              "https://pt.wikibooks.org/wiki/PostgreSQL_Pr%C3%A1tico"
          , Resource "SQLBolt, exercícios no navegador (em inglês)" "https://sqlbolt.com"
          , Resource "PostgreSQL Exercises (em inglês)" "https://pgexercises.com"
          ]
      , project = "Modele o campeonato do seu bairro: times, jogos e gols. Escreva consultas para a tabela de classificação e a artilharia."
      }
  , Topic
      { slug = "bancos-de-dados"
      , title = "Bancos de dados"
      , track = Databases
      , prereqs = ["modelagem-e-sql", "estruturas-dados", "sistemas-operacionais"]
      , summary = "Árvores B, logs e transações: o que acontece por baixo de cada consulta."
      , goals =
          [ "Ler um plano de execução e escolher um índice"
          , "Explicar os níveis de isolamento com anomalias de exemplo"
          , "Descrever como o write-ahead log recupera de uma queda"
          ]
      , resources =
          [ Resource
              "Database Systems (CMU 15-445) (em inglês)"
              "https://15445.courses.cs.cmu.edu"
          , Resource "Use The Index, Luke (em inglês)" "https://use-the-index-luke.com"
          ]
      , project = "Faça um banco chave-valor em disco com log e recuperação após queda."
      }
  , Topic
      { slug = "engenharia-de-dados"
      , title = "Engenharia de dados"
      , track = Databases
      , prereqs = ["bancos-de-dados"]
      , summary = "Pipelines, ETL, data warehouses e processamento em lote e em fluxo."
      , goals =
          [ "Montar um pipeline que baixa dados públicos, limpa e carrega em um banco SQL"
          , "Modelar uma tabela fato e duas dimensões para responder perguntas de negócio"
          , "Agendar o pipeline em uma DAG do Airflow que pode rodar de novo sem duplicar dados"
          , "Comparar o mesmo cálculo feito em lote e em fluxo e explicar quando cada um faz sentido"
          ]
      , resources =
          [ Resource
              "Base dos Dados: dados públicos brasileiros tratados"
              "https://basedosdados.org/"
          , Resource
              "Data Engineering Zoomcamp, curso gratuito (em inglês)"
              "https://github.com/DataTalksClub/data-engineering-zoomcamp"
          , Resource "Documentação do Apache Airflow (em inglês)" "https://airflow.apache.org/docs/"
          ]
      , project = "Faça um pipeline diário que baixa dados públicos do seu município, valida as colunas, salva em Parquet e carrega em um modelo estrela no SQLite."
      }
  , Topic
      { slug = "visualizacao-de-dados"
      , title = "Visualização de dados"
      , track = Databases
      , prereqs = ["estatistica", "paginas-web"]
      , summary = "Escolher o gráfico certo, contar uma história honesta e publicar na web."
      , goals =
          [ "Escolher o gráfico certo para comparar, mostrar evolução, distribuição ou parte do todo"
          , "Refazer um gráfico enganoso da imprensa de forma honesta e explicar o que mudou"
          , "Criar um gráfico com título que conta a conclusão e destaque só no que importa"
          , "Publicar uma página web com um gráfico interativo feito com dados públicos"
          ]
      , resources =
          [ Resource
              "From Data to Viz, guia para escolher o gráfico (em inglês)"
              "https://www.data-to-viz.com/"
          , Resource
              "Fundamentals of Data Visualization, livro gratuito de Claus Wilke (em inglês)"
              "https://clauswilke.com/dataviz/"
          , Resource "Documentação do Chart.js (em inglês)" "https://www.chartjs.org/docs/latest/"
          ]
      , project = "Faça uma página web com três gráficos sobre dados públicos da sua cidade, cada um com um título que diga a conclusão e a fonte no rodapé."
      }
  , Topic
      { slug = "recuperacao-de-informacao"
      , title = "Busca e recuperação de informação"
      , track = Databases
      , prereqs = ["estruturas-dados", "estatistica", "algebra-linear"]
      , summary = "Como um buscador acha a página certa entre milhões em um piscar de olhos."
      , goals =
          [ "Explicar por que um documento longo não pode vencer só por ser longo"
          , "Comparar duas ordenações com uma métrica"
          , "Tratar acentos e plural do português"
          ]
      , resources =
          [ Resource
              "Search Engines: Information Retrieval in Practice (em inglês)"
              "https://ciir.cs.umass.edu/irbook/"
          , Resource
              "Speech and Language Processing, Jurafsky e Martin (em inglês)"
              "https://web.stanford.edu/~jurafsky/slp3/"
          ]
      , project = "Construa um buscador para as suas próprias notas: índice invertido, ordenação com BM25 e destaque do trecho encontrado."
      }
  ]

intelligence :: [Topic]
intelligence =
  [ Topic
      { slug = "inteligencia-artificial"
      , title = "Inteligência artificial clássica"
      , track = Intelligence
      , prereqs = ["algoritmos", "probabilidade"]
      , summary = "Agentes que procuram, planejam e jogam, antes de qualquer rede neural."
      , goals =
          [ "Provar que uma heurística nunca passa do custo real"
          , "Comparar quantos estados cada busca visita"
          , "Escrever um jogador de jogo da velha que nunca perde"
          , "Dizer quando um problema não precisa de aprendizado de máquina"
          ]
      , resources =
          [ Resource
              "Introduction to Artificial Intelligence, texto de Berkeley (em inglês)"
              "https://inst.eecs.berkeley.edu/~cs188/textbook/"
          , Resource
              "Introduction to the A* Algorithm, interativo (em inglês)"
              "https://www.redblobgames.com/pathfinding/a-star/introduction.html"
          , Resource
              "CS50's Introduction to Artificial Intelligence with Python (em inglês)"
              "https://cs50.harvard.edu/ai/"
          ]
      , project = "Faça um programa que monta a grade de horários de uma escola respeitando salas, professores e turmas."
      }
  , Topic
      { slug = "machine-learning"
      , title = "Aprendizado de máquina"
      , track = Intelligence
      , prereqs = ["algebra-linear", "calculo", "estatistica", "estruturas-dados"]
      , summary = "Otimização, generalização e modelos clássicos."
      , goals =
          [ "Derivar o gradiente da regressão logística"
          , "Diagnosticar overfitting com treino e validação"
          , "Explicar o equilíbrio entre viés e variância"
          ]
      , resources =
          [ Resource
              "An Introduction to Statistical Learning (em inglês)"
              "https://www.statlearning.com"
          , Resource
              "Deep Learning (Goodfellow, Bengio, Courville) (em inglês)"
              "https://www.deeplearningbook.org"
          ]
      , project = "Classifique dígitos com regressão logística escrita do zero."
      }
  , Topic
      { slug = "redes-neurais"
      , title = "Redes neurais e transformers"
      , track = Intelligence
      , prereqs = ["machine-learning"]
      , summary = "Do backpropagation a um GPT pequeno."
      , goals =
          [ "Implementar diferenciação automática reversa"
          , "Explicar atenção com as matrizes Q, K e V"
          , "Treinar um modelo de linguagem em nível de caractere"
          ]
      , resources =
          [ Resource "Dive into Deep Learning, em português" "https://pt.d2l.ai"
          , Resource
              "Neural Networks: Zero to Hero (em inglês)"
              "https://karpathy.ai/zero-to-hero.html"
          ]
      , project = "Faça uma biblioteca de autodiff do zero e treine uma rede com ela."
      }
  , Topic
      { slug = "visao-computacional"
      , title = "Visão computacional"
      , track = Intelligence
      , prereqs = ["redes-neurais"]
      , summary = "Imagens como matrizes, convoluções, detecção e segmentação."
      , goals =
          [ "Carregar uma imagem como matriz e mudar brilho, contraste e cores com NumPy"
          , "Aplicar filtros de convolução para desfocar e encontrar bordas"
          , "Treinar uma rede convolucional pequena para classificar imagens"
          , "Usar um modelo pronto para detectar objetos em fotos e medir os acertos"
          ]
      , resources =
          [ Resource
              "Dive into Deep Learning: Redes Neurais Convolucionais"
              "https://pt.d2l.ai/chapter_convolutional-neural-networks/index.html"
          , Resource "Deep Learning Book" "https://www.deeplearningbook.com.br/"
          , Resource
              "CS231n: Deep Learning for Computer Vision, Stanford (em inglês)"
              "https://cs231n.github.io/"
          ]
      , project = "Faça um detector de bordas: recebe uma foto, aplica um filtro de convolução escrito à mão e salva a imagem com os contornos destacados."
      }
  , Topic
      { slug = "processamento-de-linguagem-natural"
      , title = "Processamento de linguagem natural"
      , track = Intelligence
      , prereqs = ["redes-neurais"]
      , summary = "Texto no computador: tokens, embeddings, classificação e tradução."
      , goals =
          [ "Quebrar textos em tokens e limpar ruído como pontuação e palavras vazias"
          , "Representar frases com TF-IDF e embeddings e comparar a similaridade entre elas"
          , "Treinar um classificador de sentimento e avaliar com precisão e revocação"
          , "Explicar como a atenção ajuda um modelo a traduzir frases longas"
          ]
      , resources =
          [ Resource "Livro das Brasileiras em PLN" "https://brasileiraspln.com/livro-pln/"
          , Resource
              "Curso de LLMs da Hugging Face"
              "https://huggingface.co/learn/llm-course/pt/chapter1/1"
          ]
      , project = "Faça um classificador de avaliações: recebe comentários de produtos em português e diz se cada um é positivo ou negativo, usando TF-IDF e regressão logística."
      }
  , Topic
      { slug = "modelos-de-linguagem"
      , title = "Modelos de linguagem na prática"
      , track = Intelligence
      , prereqs = ["redes-neurais", "servicos-web"]
      , summary = "Usar LLMs em programas: prompts, busca com contexto (RAG), avaliação e limites."
      , goals =
          [ "Chamar um LLM por API a partir de um programa e tratar erros e limites de uso"
          , "Escrever prompts com exemplos que devolvem JSON válido para o programa ler"
          , "Montar um RAG simples que busca trechos de documentos e cita a fonte na resposta"
          , "Criar um conjunto de perguntas de teste para medir acertos e alucinações"
          ]
      , resources =
          [ Resource
              "Curso de LLMs da Hugging Face"
              "https://huggingface.co/learn/llm-course/pt/chapter1/1"
          , Resource "Guia de Engenharia de Prompt" "https://www.promptingguide.ai/pt"
          , Resource "Livro das Brasileiras em PLN" "https://brasileiraspln.com/livro-pln/"
          ]
      , project = "Faça um tira-dúvidas das suas anotações: o programa busca os trechos mais parecidos com a pergunta, envia como contexto para um LLM e mostra a resposta com a fonte."
      }
  , Topic
      { slug = "aprendizado-por-reforco"
      , title = "Aprendizado por reforço"
      , track = Intelligence
      , prereqs = ["machine-learning", "probabilidade"]
      , summary = "Agentes que aprendem por tentativa e erro: MDPs, Q-learning e políticas."
      , goals =
          [ "Modelar um problema simples como MDP com estados, ações e recompensas"
          , "Calcular a melhor política de um labirinto pequeno com iteração de valor"
          , "Implementar Q-learning com tabela e epsilon-guloso em um ambiente do Gymnasium"
          , "Comparar a curva de recompensa com diferentes taxas de exploração"
          ]
      , resources =
          [ Resource
              "Reinforcement Learning: An Introduction, Sutton e Barto (em inglês)"
              "http://incompleteideas.net/book/the-book-2nd.html"
          , Resource
              "Deep Reinforcement Learning Course, Hugging Face (em inglês)"
              "https://huggingface.co/learn/deep-rl-course/unit0/introduction"
          ]
      , project = "Faça um agente que aprende a sair de um labirinto em grade: use Q-learning com tabela e mostre no terminal o caminho aprendido a cada 100 episódios."
      }
  ]

software :: [Topic]
software =
  [ Topic
      { slug = "testes-e-refatoracao"
      , title = "Testes e refatoração"
      , track = Software
      , prereqs = ["desenho-de-programas", "terminal-git"]
      , summary = "Mudar o código sem medo, porque algo avisa quando ele quebra."
      , goals =
          [ "Escrever um teste que falha pelo motivo certo"
          , "Refatorar um programa antigo seu sem mudar o que ele faz"
          , "Descobrir por que um teste às vezes passa e às vezes não"
          , "Apontar um teste que não protege nada"
          ]
      , resources =
          [ Resource
              "Testes, capítulo 8 de Engenharia de Software Moderna"
              "https://engsoftmoderna.info/cap8.html"
          , Resource
              "Refatoração, catálogo em português"
              "https://refactoring.guru/pt-br/refactoring"
          , Resource
              "pytest, primeiros passos (em inglês)"
              "https://docs.pytest.org/en/stable/getting-started.html"
          ]
      , project = "Pegue um programa que você escreveu no começo, cubra com testes e reescreva por dentro sem quebrar nenhum."
      }
  , Topic
      { slug = "integracao-continua"
      , title = "Integração e entrega contínua"
      , track = Software
      , prereqs = ["testes-e-refatoracao"]
      , summary = "Testes automáticos a cada commit, builds reproduzíveis e deploy sem medo."
      , goals =
          [ "Configurar um workflow que roda lint e testes em todo push e pull request"
          , "Bloquear o merge quando algum teste falhar"
          , "Empacotar a aplicação em um container que gera o mesmo resultado em qualquer máquina"
          , "Fazer deploy automático depois que os testes passam e saber voltar para a versão anterior"
          ]
      , resources =
          [ Resource "Documentação do GitHub Actions" "https://docs.github.com/pt/actions"
          , Resource
              "Atlassian: o que é integração contínua"
              "https://www.atlassian.com/br/continuous-delivery/continuous-integration"
          , Resource
              "Martin Fowler: Continuous Integration (em inglês)"
              "https://martinfowler.com/articles/continuousIntegration.html"
          ]
      , project = "Faça um repositório com uma pequena API e um workflow que roda os testes a cada push e publica a aplicação só quando tudo passa."
      }
  , Topic
      { slug = "servicos-web"
      , title = "Serviços web"
      , track = Software
      , prereqs = ["paginas-web", "modelagem-e-sql", "testes-e-refatoracao"]
      , summary = "O programa do outro lado: recebe pedidos, confere, guarda e responde."
      , goals =
          [ "Testar uma rota sem abrir o navegador"
          , "Documentar uma API para outra pessoa usar"
          , "Explicar o que acontece se o mesmo pedido chega duas vezes"
          , "Colocar o serviço no ar com as senhas fora do código"
          ]
      , resources =
          [ Resource
              "FastAPI do Zero, curso gratuito em português"
              "https://fastapidozero.dunossauro.com/estavel/"
          , Resource
              "HTTP no MDN, em português"
              "https://developer.mozilla.org/pt-BR/docs/Web/HTTP"
          , Resource "The Twelve-Factor App, em português" "https://12factor.net/pt_br/"
          ]
      , project = "Faça a API e as telas de uma biblioteca comunitária: cadastro de livros, empréstimo, devolução e login."
      }
  , Topic
      { slug = "engenharia-de-software"
      , title = "Engenharia de software"
      , track = Software
      , prereqs = ["testes-e-refatoracao"]
      , summary = "Construir com outras pessoas um sistema que ainda vai existir daqui a anos."
      , goals =
          [ "Escrever critérios de aceite que qualquer pessoa consegue conferir"
          , "Revisar um pull request apontando problema e sugestão"
          , "Configurar uma verificação automática que barra código quebrado"
          , "Conduzir uma retrospectiva e sair com uma ação"
          ]
      , resources =
          [ Resource
              "Engenharia de Software Moderna, Marco Tulio Valente (UFMG)"
              "https://engsoftmoderna.info"
          , Resource
              "Olá, Mundo do GitHub, em português"
              "https://docs.github.com/pt/get-started/using-github/hello-world"
          ]
      , project = "Junte duas ou três pessoas, escolha um problema de uma escola ou associação e entregue três versões, com revisão e quadro público."
      }
  , Topic
      { slug = "arquitetura-de-software"
      , title = "Arquitetura de software"
      , track = Software
      , prereqs = ["engenharia-de-software", "servicos-web"]
      , summary = "Escolher onde cortar o sistema para ele mudar sem desmoronar."
      , goals =
          [ "Desenhar a arquitetura de um sistema de código aberto que você usa"
          , "Justificar uma escolha listando o que se perde"
          , "Trocar o banco de dados de um app sem tocar nas regras"
          ]
      , resources =
          [ Resource
              "Arquitetura, capítulo 7 de Engenharia de Software Moderna"
              "https://engsoftmoderna.info/cap7.html"
          , Resource
              "Padrões de Projeto, catálogo em português"
              "https://refactoring.guru/pt-br/design-patterns"
          , Resource
              "The Architecture of Open Source Applications (em inglês)"
              "https://aosabook.org/en/"
          ]
      , project = "Pegue um serviço seu, isole as regras de negócio do framework e prove trocando a interface web por uma de terminal."
      }
  , Topic
      { slug = "nuvem-e-conteineres"
      , title = "Nuvem e contêineres"
      , track = Software
      , prereqs = ["servicos-web", "sistemas-operacionais", "redes"]
      , summary = "Colocar um serviço no ar e saber o que está acontecendo com ele."
      , goals =
          [ "Reconstruir o servidor do zero só com o que está no repositório"
          , "Explicar a diferença entre contêiner e máquina virtual"
          , "Investigar uma lentidão a partir das métricas"
          , "Restaurar uma cópia de segurança em outra máquina"
          ]
      , resources =
          [ Resource "Docker Learn, guia oficial (em inglês)" "https://docs.docker.com/learn/"
          , Resource
              "Kubernetes, noções básicas em português"
              "https://kubernetes.io/pt-br/docs/tutorials/kubernetes-basics/"
          , Resource
              "Site Reliability Engineering, Google (em inglês)"
              "https://sre.google/sre-book/table-of-contents/"
          ]
      , project = "Publique um serviço seu em contêiner, com entrega automática a cada commit, painel de métricas e um plano de volta."
      }
  ]

interfaces :: [Topic]
interfaces =
  [ Topic
      { slug = "paginas-web"
      , title = "Páginas web"
      , track = Interfaces
      , prereqs = ["funcoes-e-colecoes"]
      , summary = "Publicar uma página sua que abre bem no celular de qualquer pessoa."
      , goals =
          [ "Escrever uma página inteira sem copiar modelo pronto"
          , "Descobrir pelo inspetor do navegador por que um estilo não pegou"
          , "Passar uma página sua pelo leitor de tela do celular"
          , "Colocar um site no ar de graça"
          ]
      , resources =
          [ Resource
              "Aprendendo desenvolvimento web (MDN), em português"
              "https://developer.mozilla.org/pt-BR/docs/Learn_web_development"
          , Resource "Aprenda CSS (web.dev), em português" "https://web.dev/learn/css?hl=pt-br"
          , Resource "Flexbox Froggy, jogo em português" "https://flexboxfroggy.com/#pt-br"
          ]
      , project = "Faça e publique o site de um comércio ou projeto do seu bairro, com endereço, horários e contato."
      }
  , Topic
      { slug = "javascript-no-navegador"
      , title = "JavaScript no navegador"
      , track = Interfaces
      , prereqs = ["paginas-web", "desenho-de-programas"]
      , summary = "Dar vida à página: responder a cliques, buscar dados e lembrar escolhas."
      , goals =
          [ "Prever a ordem em que mensagens assíncronas aparecem"
          , "Mostrar carregando, erro e vazio ao buscar dados"
          , "Inserir texto da pessoa na página sem abrir brecha de segurança"
          , "Explicar a diferença entre == e ==="
          ]
      , resources =
          [ Resource
              "Guia JavaScript do MDN, em português"
              "https://developer.mozilla.org/pt-BR/docs/Web/JavaScript/Guide"
          , Resource
              "JavaScript Eloquente, tradução em português"
              "https://braziljs.github.io/eloquente-javascript/"
          , Resource "The Modern JavaScript Tutorial (em inglês)" "https://javascript.info"
          ]
      , project = "Crie um cronômetro de estudos que guarda suas sessões no navegador e continua abrindo sem internet."
      }
  , Topic
      { slug = "aplicacoes-front-end"
      , title = "Aplicações front-end"
      , track = Interfaces
      , prereqs = ["javascript-no-navegador"]
      , summary = "Componentes, estado e rotas: construir uma aplicação web inteira com um framework como React."
      , goals =
          [ "Dividir uma interface em componentes reutilizáveis que recebem props"
          , "Controlar formulários e listas com estado e eventos"
          , "Buscar dados de uma API e mostrar carregamento e erro na tela"
          , "Publicar a aplicação com várias páginas em uma hospedagem gratuita"
          ]
      , resources =
          [ Resource "Documentação do React" "https://pt-br.react.dev/learn"
          , Resource
              "MDN: Frameworks e bibliotecas JavaScript"
              "https://developer.mozilla.org/pt-BR/docs/Learn_web_development/Core/Frameworks_libraries"
          ]
      , project = "Faça uma lista de estudos em React: cadastre matérias, marque as concluídas, abra uma página de detalhes por rota e publique o site de graça."
      }
  , Topic
      { slug = "apps-para-celular"
      , title = "Apps para celular"
      , track = Interfaces
      , prereqs = ["aplicacoes-front-end"]
      , summary = "Criar, testar e publicar um app Android ou multiplataforma."
      , goals =
          [ "Criar um app com Expo e rodar no próprio celular"
          , "Montar duas ou mais telas com navegação e dados salvos no aparelho"
          , "Gerar um APK e instalar em outro celular para testar"
          , "Preparar ícone, descrição e capturas de tela para publicar na Google Play"
          ]
      , resources =
          [ Resource
              "Tutorial oficial do Expo (em inglês)"
              "https://docs.expo.dev/tutorial/introduction/"
          , Resource
              "Noções básicas do Android com Compose"
              "https://developer.android.com/courses/android-basics-compose/course?hl=pt-br"
          , Resource
              "Primeiros passos com Flutter (em inglês)"
              "https://docs.flutter.dev/get-started"
          ]
      , project = "Faça um app de flashcards para celular: crie cartas com pergunta e resposta, guarde no aparelho e gere um APK para instalar no celular de um amigo."
      }
  , Topic
      { slug = "interacao-humano-computador"
      , title = "Interação humano-computador"
      , track = Interfaces
      , prereqs = ["paginas-web"]
      , summary = "Desenhar com as pessoas, testar com elas e corrigir o que atrapalha."
      , goals =
          [ "Conduzir um teste sem dar a resposta para a pessoa"
          , "Avaliar um aplicativo do governo com as dez heurísticas"
          , "Priorizar problemas por gravidade"
          , "Defender uma decisão de tela com o que você observou"
          ]
      , resources =
          [ Resource
              "eMAG, modelo de acessibilidade do governo brasileiro"
              "https://emag.governoeletronico.gov.br"
          , Resource
              "10 Usability Heuristics, Nielsen Norman Group (em inglês)"
              "https://www.nngroup.com/articles/ten-usability-heuristics/"
          , Resource
              "Learn Accessibility, web.dev (em inglês)"
              "https://web.dev/learn/accessibility"
          ]
      , project = "Escolha um serviço público digital, teste com três pessoas de idades diferentes e apresente um protótipo com as correções."
      }
  , Topic
      { slug = "jogos-digitais"
      , title = "Jogos digitais"
      , track = Interfaces
      , prereqs = ["desenho-de-programas", "matematica-de-base"]
      , summary = "Programação, arte e regras juntas para alguém querer jogar de novo."
      , goals =
          [ "Fazer o jogo andar igual em computador rápido e lento"
          , "Observar alguém jogando sem explicar nada"
          , "Cortar uma ideia para terminar o jogo"
          ]
      , resources =
          [ Resource
              "Documentação da Godot, em português"
              "https://docs.godotengine.org/pt-br/4.x/"
          , Resource "Game Programming Patterns (em inglês)" "https://gameprogrammingpatterns.com"
          ]
      , project = "Termine e publique um jogo pequeno, de uma tela só, com começo, fim e pontuação."
      }
  , Topic
      { slug = "computacao-grafica"
      , title = "Computação gráfica"
      , track = Interfaces
      , prereqs = ["algebra-linear", "algoritmos"]
      , summary = "Transformar números em imagem: geometria, luz e muitos pixels."
      , goals =
          [ "Girar um objeto em torno de um ponto qualquer"
          , "Explicar por que a ordem das matrizes importa"
          , "Reconhecer serrilhado e aplicar uma correção"
          ]
      , resources =
          [ Resource "Ray Tracing in One Weekend (em inglês)" "https://raytracing.github.io"
          , Resource "Learn OpenGL (em inglês)" "https://learnopengl.com"
          , Resource "Scratchapixel (em inglês)" "https://www.scratchapixel.com"
          ]
      , project = "Escreva um traçador de raios que gera a imagem de três esferas com sombra e reflexo."
      }
  ]

languages :: [Topic]
languages =
  [ Topic
      { slug = "paradigmas-de-programacao"
      , title = "Paradigmas de programação"
      , track = Languages
      , prereqs = ["estruturas-dados"]
      , summary = "O mesmo problema visto de quatro jeitos, para escolher a ferramenta e não só o costume."
      , goals =
          [ "Resolver o mesmo problema em dois paradigmas e comparar"
          , "Reconhecer qual paradigma uma biblioteca espera de você"
          , "Trocar uma variável mutável por uma transformação"
          , "Ler um programa em uma linguagem que você nunca viu e dizer o que ele faz"
          ]
      , resources =
          [ Resource
              "Programação funcional em Python, guia oficial"
              "https://docs.python.org/pt-br/3/howto/functional.html"
          , Resource "Composing Programs (em inglês)" "https://composingprograms.com"
          ]
      , project = "Escreva a árvore genealógica de uma família em Prolog e em Python e compare como cada uma responde quem é primo de quem."
      }
  , Topic
      { slug = "interpretadores"
      , title = "Interpretadores"
      , track = Languages
      , prereqs = ["estruturas-dados"]
      , summary = "Do texto à execução: lexer, parser, AST e avaliação."
      , goals =
          [ "Escrever um lexer e um parser com precedência de operadores"
          , "Implementar escopo léxico com closures"
          , "Explicar a diferença entre AST e bytecode"
          ]
      , resources =
          [ Resource "Crafting Interpreters (em inglês)" "https://craftinginterpreters.com"
          ]
      , project = "Crie uma linguagem pequena com funções de primeira classe e um REPL."
      }
  , Topic
      { slug = "compiladores"
      , title = "Compiladores"
      , track = Languages
      , prereqs = ["interpretadores", "c-e-memoria", "algoritmos"]
      , summary = "Representações intermediárias, análise e otimização."
      , goals =
          [ "Converter um programa para SSA"
          , "Implementar eliminação de código morto"
          , "Explicar alocação de registradores como coloração de grafo"
          ]
      , resources =
          [ Resource
              "Advanced Compilers (Cornell CS 6120) (em inglês)"
              "https://www.cs.cornell.edu/courses/cs6120/2020fa/self-guided/"
          ]
      , project = "Compile a sua linguagem para WebAssembly ou LLVM IR."
      }
  , Topic
      { slug = "sistemas-de-tipos"
      , title = "Sistemas de tipos"
      , track = Languages
      , prereqs = ["interpretadores", "matematica-discreta"]
      , summary = "Cálculo lambda, regras de inferência e segurança de tipos."
      , goals =
          [ "Reduzir termos do cálculo lambda à mão"
          , "Enunciar progresso e preservação"
          , "Implementar unificação"
          ]
      , resources =
          [ Resource
              "Practical Foundations for Programming Languages (em inglês)"
              "https://www.cs.cmu.edu/~rwh/pfpl/"
          ]
      , project = "Implemente inferência Hindley-Milner para a sua linguagem."
      }
  , Topic
      { slug = "rust"
      , title = "Rust e memória segura"
      , track = Languages
      , prereqs = ["c-e-memoria"]
      , summary = "Posse, empréstimo e tempos de vida: a segurança de memória verificada pelo compilador."
      , goals =
          [ "Criar e rodar um projeto com Cargo usando structs, enums e match"
          , "Explicar por que o compilador recusa um código com dois empréstimos mutáveis ao mesmo tempo"
          , "Escrever uma função que devolve uma referência com a anotação de lifetime correta"
          , "Tratar erros de leitura de arquivo com Result e o operador ? sem usar unwrap"
          ]
      , resources =
          [ Resource
              "A linguagem de programação Rust (livro em português)"
              "https://rust-br.github.io/rust-book-pt-br/"
          , Resource
              "Rustlings: exercícios pequenos de Rust (em inglês)"
              "https://github.com/rust-lang/rustlings"
          , Resource "Rust by Example (em inglês)" "https://doc.rust-lang.org/rust-by-example/"
          ]
      , project = "Faça um contador de palavras de linha de comando: lê um arquivo, conta cada palavra num HashMap e trata os erros com Result."
      }
  , Topic
      { slug = "programacao-logica"
      , title = "Programação lógica"
      , track = Languages
      , prereqs = ["paradigmas-de-programacao", "logica-para-computacao"]
      , summary = "Prolog, unificação e busca com retrocesso: programar dizendo o que é verdade."
      , goals =
          [ "Modelar uma árvore genealógica com fatos e regras e consultar quem é avô de quem"
          , "Prever passo a passo como o Prolog unifica dois termos e quando ele volta atrás"
          , "Escrever predicados recursivos sobre listas, como tamanho, soma e inverter"
          , "Usar o corte para evitar respostas repetidas e explicar o que mudou na busca"
          ]
      , resources =
          [ Resource
              "Apostila de Prolog do prof. Silvio Lago (IME-USP)"
              "https://www.ime.usp.br/~slago/slago-prolog.pdf"
          , Resource "Learn Prolog Now! (em inglês)" "http://www.learnprolognow.org/"
          , Resource "SWI-Prolog, interpretador gratuito (em inglês)" "https://www.swi-prolog.org/"
          ]
      , project = "Faça um resolvedor de labirinto em Prolog: descreva as passagens como fatos e peça ao programa um caminho da entrada até a saída."
      }
  ]

theory :: [Topic]
theory =
  [ Topic
      { slug = "automatos-computabilidade"
      , title = "Autômatos e computabilidade"
      , track = Theory
      , prereqs = ["matematica-discreta", "funcoes-e-colecoes"]
      , summary = "O que dá para computar, e o que nunca vai dar."
      , goals =
          [ "Converter uma expressão regular em autômato"
          , "Mostrar que uma linguagem não é regular"
          , "Provar que o problema da parada é indecidível"
          ]
      , resources =
          [ Resource
              "Theory of Computation, Sipser (MIT 18.404J) (em inglês)"
              "https://ocw.mit.edu/courses/18-404j-theory-of-computation-fall-2020/"
          ]
      , project = "Faça um motor de expressões regulares com autômatos e um simulador de máquina de Turing."
      }
  , Topic
      { slug = "complexidade"
      , title = "Complexidade computacional"
      , track = Theory
      , prereqs = ["automatos-computabilidade", "algoritmos"]
      , summary = "P, NP e o custo inevitável dos problemas."
      , goals =
          [ "Definir P, NP e NP-completo com precisão"
          , "Fazer uma redução polinomial completa"
          , "Reconhecer um problema NP-difícil no dia a dia"
          ]
      , resources =
          [ Resource
              "Theory of Computation, Sipser (MIT 18.404J) (em inglês)"
              "https://ocw.mit.edu/courses/18-404j-theory-of-computation-fall-2020/"
          ]
      , project = "Escreva um SAT solver DPLL e resolva Sudoku com ele."
      }
  , Topic
      { slug = "provas-formais"
      , title = "Provas formais"
      , track = Theory
      , prereqs = ["sistemas-de-tipos"]
      , summary = "Proposições como tipos, programas como provas."
      , goals =
          [ "Explicar a correspondência de Curry-Howard"
          , "Provar a associatividade de append em um assistente de provas"
          , "Usar tipos dependentes para expressar um invariante"
          ]
      , resources =
          [ Resource
              "Programming Language Foundations in Agda (em inglês)"
              "https://plfa.github.io"
          , Resource
              "Software Foundations (em inglês)"
              "https://softwarefoundations.cis.upenn.edu"
          , Resource
              "Theorem Proving in Lean 4 (em inglês)"
              "https://leanprover.github.io/theorem_proving_in_lean4/"
          ]
      , project = "Prove a corretude de um algoritmo de ordenação em Lean ou Agda."
      }
  , Topic
      { slug = "computacao-quantica"
      , title = "Computação quântica"
      , track = Theory
      , prereqs = ["algebra-linear", "probabilidade", "complexidade"]
      , summary = "Qubits, portas, emaranhamento e os algoritmos de Deutsch, Grover e Shor."
      , goals =
          [ "Calcular à mão o estado de um qubit depois de aplicar Hadamard e medir"
          , "Montar um circuito que cria um estado de Bell e conferir as medições num simulador"
          , "Explicar por que o algoritmo de Deutsch precisa de uma consulta só ao oráculo"
          , "Rodar a busca de Grover em 2 qubits no Qiskit e comparar com a busca clássica"
          ]
      , resources =
          [ Resource
              "IBM Quantum Learning, cursos gratuitos com Qiskit (em inglês)"
              "https://quantum.cloud.ibm.com/learning"
          , Resource
              "Quantum Country, ensaio com revisão espaçada (em inglês)"
              "https://quantum.country/"
          ]
      , project = "Faça um simulador de 2 qubits em Python com NumPy: aplica portas H, X e CNOT a um vetor de estado e sorteia o resultado da medição."
      }
  ]

functional :: [Topic]
functional =
  [ Topic
      { slug = "haskell-basico"
      , title = "Primeiros passos em Haskell"
      , track = Functional
      , prereqs = ["funcoes-e-colecoes"]
      , summary = "Pensar em expressões, tipos e funções em vez de passos."
      , goals =
          [ "Definir tipos com data e consumi-los com pattern matching"
          , "Reescrever recursão explícita com map, filter e foldr"
          , "Ler uma assinatura e prever o que a função pode fazer"
          , "Explicar avaliação preguiçosa usando take em uma lista infinita"
          ]
      , resources =
          [ Resource
              "Learn You a Haskell (em inglês)"
              "https://learnyouahaskell.github.io/chapters.html"
          , Resource "Haskell MOOC (Helsinque) (em inglês)" "https://haskell.mooc.fi"
          , Resource "CIS 194 (UPenn) (em inglês)" "https://www.cis.upenn.edu/~cis1940/spring13/"
          ]
      , project = "Escreva um jogo da velha no terminal em que estados inválidos não compilam."
      }
  , Topic
      { slug = "typeclasses"
      , title = "Functor, Applicative, Monad"
      , track = Functional
      , prereqs = ["haskell-basico"]
      , summary = "As abstrações que organizam quase todo código Haskell."
      , goals =
          [ "Escrever instâncias de Functor, Applicative e Monad para um tipo seu"
          , "Verificar as leis à mão para Maybe"
          , "Escolher entre traverse, mapM_ e foldMap sem consultar nada"
          , "Implementar State do zero"
          ]
      , resources =
          [ Resource "Typeclassopedia (em inglês)" "https://wiki.haskell.org/Typeclassopedia"
          , Resource "Learn4Haskell (em inglês)" "https://github.com/kowainik/learn4haskell"
          ]
      , project = "Faça um parser de JSON com combinadores próprios, sem bibliotecas de parsing."
      }
  , Topic
      { slug = "haskell-aplicado"
      , title = "Haskell no mundo real"
      , track = Functional
      , prereqs = ["typeclasses", "terminal-git"]
      , summary = "Cabal, testes de propriedade, efeitos e aplicações de verdade."
      , goals =
          [ "Estruturar um projeto com biblioteca, executável e testes"
          , "Testar propriedades com QuickCheck"
          , "Organizar efeitos com ReaderT sobre IO"
          , "Achar um vazamento de memória com o profiler"
          ]
      , resources = [Resource "Advent of Code (em inglês)" "https://adventofcode.com"]
      , project = "Contribua com o lainbit: crie uma funcionalidade sua, com testes."
      }
  , Topic
      { slug = "concorrencia-haskell"
      , title = "Concorrência e STM"
      , track = Functional
      , prereqs = ["haskell-aplicado", "sistemas-operacionais"]
      , summary = "Threads leves e memória transacional, sem locks na mão."
      , goals =
          [ "Explicar por que transações STM compõem e locks não"
          , "Usar async e tratar cancelamento corretamente"
          , "Distinguir paralelismo de concorrência com um exemplo"
          ]
      , resources =
          [ Resource
              "Parallel and Concurrent Programming in Haskell (em inglês)"
              "https://simonmar.github.io/pages/pcph.html"
          ]
      , project = "Faça um servidor de chat TCP com salas, usando STM."
      }
  , Topic
      { slug = "tipos-avancados"
      , title = "Programação em nível de tipos"
      , track = Functional
      , prereqs = ["haskell-aplicado"]
      , summary = "GADTs, type families e DataKinds para provar mais em compilação."
      , goals =
          [ "Modelar uma expressão bem tipada com GADTs"
          , "Escrever Vec com o tamanho no tipo"
          , "Explicar rank-N types e onde aparecem"
          ]
      , resources =
          [ Resource "Blog Reasonably Polymorphic (em inglês)" "https://reasonablypolymorphic.com"
          , Resource
              "Extensões da linguagem no manual do GHC (em inglês)"
              "https://downloads.haskell.org/ghc/latest/docs/users_guide/exts.html"
          ]
      , project = "Crie um mini-Servant: rotas descritas no tipo e handlers conferidos pelo GHC."
      }
  , Topic
      { slug = "teoria-categorias"
      , title = "Teoria das categorias"
      , track = Functional
      , prereqs = ["typeclasses", "matematica-discreta"]
      , summary = "De onde vêm functors, mônadas e adjunções."
      , goals =
          [ "Definir categoria, functor e transformação natural"
          , "Enunciar o lema de Yoneda e dar um exemplo em Haskell"
          , "Explicar mônada como monoide na categoria de endofunctors"
          ]
      , resources =
          [ Resource
              "Category Theory for Programmers (em inglês)"
              "https://github.com/hmemcpy/milewski-ctfp-pdf"
          ]
      , project = "Implemente catamorfismos com Fix e reescreva três funções recursivas com eles."
      }
  ]

career :: [Topic]
career =
  [ Topic
      { slug = "ler-documentacao"
      , title = "Ler documentação e inglês técnico"
      , track = Career
      , prereqs = ["funcoes-e-colecoes"]
      , summary = "Achar respostas na fonte, mesmo quando ela só existe em inglês."
      , goals =
          [ "Ler uma página técnica em inglês e resumir em cinco linhas"
          , "Resolver uma dúvida usando só a documentação oficial"
          , "Escrever uma pergunta que dá para responder sem pedir mais informação"
          ]
      , resources =
          [ Resource
              "MDN Web Docs, em português"
              "https://developer.mozilla.org/pt-BR/docs/Learn_web_development"
          , Resource "DevDocs, referência de várias linguagens (em inglês)" "https://devdocs.io"
          , Resource
              "VOA Learning English, leitura em nível fácil (em inglês)"
              "https://learningenglish.voanews.com"
          ]
      , project = "Escolha uma função do Python que você nunca usou, leia a página oficial em inglês e escreva em português o guia que você queria ter encontrado."
      }
  , Topic
      { slug = "codigo-aberto"
      , title = "Código aberto e colaboração"
      , track = Career
      , prereqs = ["terminal-git", "ler-documentacao"]
      , summary = "Contribuir com projetos abertos: issues, pull requests, revisão de código e licenças."
      , goals =
          [ "Fazer a primeira contribuição no repositório first-contributions do começo ao fim"
          , "Encontrar uma issue marcada como good first issue e combinar com o time antes de começar"
          , "Abrir um pull request pequeno, com descrição clara, e ajustar o código depois da revisão"
          , "Explicar a diferença entre MIT e GPL e escolher uma licença para um projeto seu"
          ]
      , resources =
          [ Resource "Guias de código aberto (em português)" "https://opensource.guide/pt/"
          , Resource
              "First Contributions: faça sua primeira contribuição (em português)"
              "https://github.com/firstcontributions/first-contributions/blob/main/docs/translations/README.pt_br.md"
          , Resource "Choose a License (em inglês)" "https://choosealicense.com/"
          ]
      , project = "Faça e publique no GitHub uma pequena biblioteca com README, licença MIT, guia CONTRIBUTING e três issues marcadas para iniciantes."
      }
  , Topic
      { slug = "etica-e-privacidade"
      , title = "Ética, privacidade e LGPD"
      , track = Career
      , prereqs = ["modelagem-e-sql"]
      , summary = "O que a lei manda, o que ela não cobre e quem paga quando o sistema erra."
      , goals =
          [ "Listar cada dado que um app seu coleta e cortar o que não precisa"
          , "Escrever um aviso de privacidade que sua família entende"
          , "Planejar o que fazer nas primeiras horas após um vazamento"
          , "Argumentar dos dois lados de um caso real sem lei clara"
          ]
      , resources =
          [ Resource
              "Lei Geral de Proteção de Dados, texto oficial"
              "https://www.planalto.gov.br/ccivil_03/_ato2015-2018/2018/lei/l13709.htm"
          , Resource
              "Marco Civil da Internet, texto oficial"
              "https://www.planalto.gov.br/ccivil_03/_ato2011-2014/2014/lei/l12965.htm"
          , Resource "Cartilha de Segurança para Internet (CERT.br)" "https://cartilha.cert.br"
          ]
      , project = "Faça uma auditoria de privacidade de um projeto seu: mapa dos dados, base legal de cada um, prazo de guarda e botão de apagar conta."
      }
  , Topic
      { slug = "carreira-e-entrevistas"
      , title = "Portfólio e entrevistas"
      , track = Career
      , prereqs = ["algoritmos", "codigo-aberto"]
      , summary = "Mostrar o que você sabe: portfólio, currículo, entrevistas técnicas, estágio e primeiro emprego."
      , goals =
          [ "Publicar um portfólio no GitHub Pages com pelo menos dois projetos explicados"
          , "Montar um currículo de uma página e um perfil do LinkedIn focados em estágio"
          , "Resolver 30 problemas no Beecrowd ou LeetCode, anotando o padrão de cada um"
          , "Fazer uma entrevista simulada com um colega, explicando a solução em voz alta"
          ]
      , resources =
          [ Resource
              "GitHub Pages: guia de início rápido (em português)"
              "https://docs.github.com/pt/pages/quickstart"
          , Resource
              "Projeto de Algoritmos, do prof. Paulo Feofiloff (IME-USP)"
              "https://www.ime.usp.br/~pf/algoritmos/"
          , Resource "Tech Interview Handbook (em inglês)" "https://www.techinterviewhandbook.org/"
          ]
      , project = "Faça seu site de portfólio no GitHub Pages com uma página por projeto, contando o problema, o que você fez e o link do código."
      }
  , Topic
      { slug = "iniciacao-cientifica"
      , title = "Pesquisa e escrita científica"
      , track = Career
      , prereqs = ["ler-documentacao", "estatistica"]
      , summary = "Ler artigos, fazer perguntas testáveis, escrever em LaTeX e apresentar resultados."
      , goals =
          [ "Ler um artigo de computação e resumir em um parágrafo o problema, o método e o resultado"
          , "Transformar uma curiosidade em uma pergunta de pesquisa que dá para testar com um experimento"
          , "Escrever um relatório curto no Overleaf com figura, tabela, equação e referências em BibTeX"
          , "Apresentar seus resultados em 5 minutos com slides e gráficos honestos"
          ]
      , resources =
          [ Resource "Google Acadêmico" "https://scholar.google.com.br/"
          , Resource
              "Aprenda LaTeX em 30 minutos, do Overleaf (em inglês)"
              "https://pt.overleaf.com/learn/latex/Learn_LaTeX_in_30_minutes"
          , Resource "arXiv, artigos científicos gratuitos (em inglês)" "https://arxiv.org/"
          ]
      , project = "Faça um mini-artigo de 4 páginas em LaTeX comparando o tempo de dois algoritmos de ordenação, com hipótese, gráfico e conclusão."
      }
  , Topic
      { slug = "projeto-final"
      , title = "Projeto final"
      , track = Career
      , prereqs = ["engenharia-de-software", "servicos-web", "interacao-humano-computador", "etica-e-privacidade", "algoritmos"]
      , summary = "Um trabalho seu, do problema à defesa, usando o que você aprendeu na trilha."
      , goals =
          [ "Defender uma decisão técnica diante de alguém da área"
          , "Terminar com algo menor do que o plano, mas inteiro"
          , "Escrever um relatório que outra pessoa consegue repetir"
          , "Dizer o que faria diferente se começasse hoje"
          ]
      , resources =
          [ Resource
              "Como Contribuir para o Open Source, em português"
              "https://opensource.guide/pt/how-to-contribute/"
          , Resource "Make a README (em inglês)" "https://www.makeareadme.com"
          , Resource
              "Guia de documentação Write the Docs (em inglês)"
              "https://www.writethedocs.org/guide/"
          ]
      , project = "Construa, publique e apresente um sistema que resolve um problema real de pessoas próximas, com código aberto, testes, avaliação com usuários e relatório."
      }
  ]
