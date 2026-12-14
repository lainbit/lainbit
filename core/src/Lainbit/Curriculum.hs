module Lainbit.Curriculum
  ( curriculum
  , essentials
  , stepOf
  ) where

import Lainbit.Enem (enem)
import Lainbit.Parts qualified as Parts
import Lainbit.Roadmap (Resource (..), Slug, Topic (..), Track (..))

curriculum :: [Topic]
curriculum =
  map
    detailed
    ( concat
        [ foundations
        , mathematics
        , interfaces
        , algorithms
        , systems
        , software
        , intelligence
        , languages
        , theory
        , functional
        , enem
        ]
    )

essentials :: [Slug]
essentials =
  [ "primeiro-programa"
  , "funcoes-e-colecoes"
  , "terminal-git"
  , "matematica-de-base"
  , "desenho-de-programas"
  , "ler-documentacao"
  , "paginas-web"
  , "matematica-discreta"
  , "javascript-no-navegador"
  , "como-computador-funciona"
  , "estruturas-dados"
  , "modelagem-e-sql"
  , "calculo"
  , "testes-e-refatoracao"
  , "servicos-web"
  , "algebra-linear"
  , "programar-em-c"
  , "interacao-humano-computador"
  , "algoritmos"
  , "arquitetura-de-computadores"
  , "engenharia-de-software"
  , "probabilidade"
  , "c-e-memoria"
  , "etica-e-privacidade"
  , "sistemas-operacionais"
  , "estatistica"
  , "automatos-computabilidade"
  , "redes"
  , "paradigmas-de-programacao"
  , "bancos-de-dados"
  , "seguranca"
  , "inteligencia-artificial"
  , "interpretadores"
  , "complexidade"
  , "machine-learning"
  , "sistemas-distribuidos"
  , "projeto-final"
  ]

stepOf :: Slug -> Maybe Int
stepOf slug = lookup slug (zip essentials [1 ..])

detailed :: Topic -> Topic
detailed topic = topic {goals = concatMap (.goals) (Parts.partsOf topic.slug) <> topic.goals}

foundations :: [Topic]
foundations =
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
      { slug = "ler-documentacao"
      , title = "Ler documentação e inglês técnico"
      , track = Foundations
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
      { slug = "como-computador-funciona"
      , title = "Do NAND ao computador"
      , track = Foundations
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
          , "Implementar BFS, DFS e Dijkstra"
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
      { slug = "computacao-paralela"
      , title = "Computação paralela"
      , track = Algorithms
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
      { slug = "redes"
      , title = "Redes"
      , track = Systems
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
      , track = Systems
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
      { slug = "sistemas-distribuidos"
      , title = "Sistemas distribuídos"
      , track = Systems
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
      { slug = "etica-e-privacidade"
      , title = "Ética, privacidade e LGPD"
      , track = Software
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
      { slug = "projeto-final"
      , title = "Projeto final"
      , track = Software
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

intelligence :: [Topic]
intelligence =
  [ Topic
      { slug = "modelagem-e-sql"
      , title = "Modelagem de dados e SQL"
      , track = Intelligence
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
      , track = Intelligence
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
      { slug = "recuperacao-de-informacao"
      , title = "Busca e recuperação de informação"
      , track = Intelligence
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
      { slug = "criptografia"
      , title = "Criptografia moderna"
      , track = Theory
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
