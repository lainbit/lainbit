module Lainbit.Curriculum
  ( curriculum
  ) where

import Lainbit.Enem (enem)
import Lainbit.Parts qualified as Parts
import Lainbit.Roadmap (Resource (..), Topic (..), Track (..))

curriculum :: [Topic]
curriculum =
  map
    detailed
    ( concat
        [foundations, mathematics, functional, algorithms, systems, languages, theory, intelligence, enem]
    )

detailed :: Topic -> Topic
detailed topic = topic {goals = concatMap (.goals) (Parts.partsOf topic.slug) <> topic.goals}

foundations :: [Topic]
foundations =
  [ Topic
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
          [ Resource "The Missing Semester (MIT)" "https://missing.csail.mit.edu"
          , Resource "Pro Git, em português" "https://git-scm.com/book/pt-br/v2"
          ]
      , project = "Versione seus dotfiles com um script que configura uma máquina nova."
      }
  , Topic
      { slug = "haskell-basico"
      , title = "Primeiros passos em Haskell"
      , track = Foundations
      , prereqs = []
      , summary = "Pensar em expressões, tipos e funções em vez de passos."
      , goals =
          [ "Definir tipos com data e consumi-los com pattern matching"
          , "Reescrever recursão explícita com map, filter e foldr"
          , "Ler uma assinatura e prever o que a função pode fazer"
          , "Explicar avaliação preguiçosa usando take em uma lista infinita"
          ]
      , resources =
          [ Resource "Learn You a Haskell" "https://learnyouahaskell.github.io/chapters.html"
          , Resource "Haskell MOOC (Helsinque)" "https://haskell.mooc.fi"
          , Resource "CIS 194 (UPenn)" "https://www.cis.upenn.edu/~cis1940/spring13/"
          ]
      , project = "Escreva um jogo da velha no terminal em que estados inválidos não compilam."
      }
  , Topic
      { slug = "como-computador-funciona"
      , title = "Do NAND ao computador"
      , track = Foundations
      , prereqs = []
      , summary = "Portas lógicas, ALU, memória e CPU, montadas por você."
      , goals =
          [ "Construir AND, OR e NOT usando só NAND"
          , "Converter entre binário, hexadecimal e complemento de dois"
          , "Descrever o ciclo de busca, decodificação e execução"
          ]
      , resources = [Resource "Nand2Tetris" "https://www.nand2tetris.org"]
      , project = "Simule uma ALU de 16 bits em Haskell, partindo só de uma função nand."
      }
  ]

mathematics :: [Topic]
mathematics =
  [ Topic
      { slug = "matematica-discreta"
      , title = "Matemática discreta"
      , track = Mathematics
      , prereqs = []
      , summary = "Lógica, provas, conjuntos, contagem e grafos."
      , goals =
          [ "Provar uma propriedade por indução"
          , "Escrever uma prova por contradição"
          , "Contar com combinações e com o princípio da casa dos pombos"
          , "Definir relação de equivalência e de ordem com exemplos"
          ]
      , resources =
          [ Resource
              "Mathematics for Computer Science (MIT 6.042J)"
              "https://ocw.mit.edu/courses/6-042j-mathematics-for-computer-science-fall-2010/"
          ]
      , project = "Faça um verificador de tautologias: recebe uma fórmula e imprime a tabela-verdade."
      }
  , Topic
      { slug = "algebra-linear"
      , title = "Álgebra linear"
      , track = Mathematics
      , prereqs = ["matematica-discreta"]
      , summary = "Vetores, matrizes e transformações, com intuição geométrica."
      , goals =
          [ "Ver uma matriz como transformação linear"
          , "Resolver sistemas por eliminação de Gauss"
          , "Explicar autovalores e autovetores com um desenho"
          ]
      , resources =
          [ Resource
              "Linear Algebra, Gilbert Strang (MIT 18.06SC)"
              "https://ocw.mit.edu/courses/18-06sc-linear-algebra-fall-2011/"
          ]
      , project = "Implemente o PageRank com iteração de potência sobre um grafo pequeno."
      }
  , Topic
      { slug = "probabilidade"
      , title = "Probabilidade e informação"
      , track = Mathematics
      , prereqs = ["matematica-discreta"]
      , summary = "Raciocinar sob incerteza e medir informação."
      , goals =
          [ "Aplicar o teorema de Bayes em um problema real"
          , "Calcular esperança e variância de uma variável aleatória"
          , "Explicar entropia como surpresa média"
          ]
      , resources =
          [ Resource
              "Information Theory, Inference, and Learning Algorithms"
              "https://www.inference.org.uk/mackay/itila/"
          ]
      , project = "Escreva um compressor de Huffman e compare a taxa obtida com a entropia do texto."
      }
  ]

functional :: [Topic]
functional =
  [ Topic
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
          [ Resource "Typeclassopedia" "https://wiki.haskell.org/Typeclassopedia"
          , Resource "Learn4Haskell" "https://github.com/kowainik/learn4haskell"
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
      , resources = [Resource "Advent of Code" "https://adventofcode.com"]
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
              "Parallel and Concurrent Programming in Haskell"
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
          [ Resource "Thinking with Types" "https://thinkingwithtypes.com"
          , Resource "Blog Reasonably Polymorphic" "https://reasonablypolymorphic.com"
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
          [Resource "Category Theory for Programmers" "https://github.com/hmemcpy/milewski-ctfp-pdf"]
      , project = "Implemente catamorfismos com Fix e reescreva três funções recursivas com eles."
      }
  ]

algorithms :: [Topic]
algorithms =
  [ Topic
      { slug = "estruturas-dados"
      , title = "Estruturas de dados"
      , track = Algorithms
      , prereqs = ["haskell-basico", "matematica-discreta"]
      , summary = "Listas, árvores, heaps e hash tables, mutáveis e persistentes."
      , goals =
          [ "Analisar custo com notação O, incluindo custo amortizado"
          , "Implementar uma árvore balanceada persistente"
          , "Explicar colisões e fator de carga em hash tables"
          ]
      , resources =
          [ Resource
              "Introduction to Algorithms (MIT 6.006)"
              "https://ocw.mit.edu/courses/6-006-introduction-to-algorithms-spring-2020/"
          , Resource "Algorithms, Sedgewick e Wayne" "https://algs4.cs.princeton.edu/home/"
          ]
      , project = "Implemente Map com árvore rubro-negra e teste os invariantes com QuickCheck."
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
          [Resource "Algorithms, Jeff Erickson" "https://jeffe.cs.illinois.edu/teaching/algorithms/"]
      , project = "Faça um diff de arquivos com subsequência comum máxima."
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
              "Design and Analysis of Algorithms (MIT 6.046J)"
              "https://ocw.mit.edu/courses/6-046j-design-and-analysis-of-algorithms-spring-2015/"
          ]
      , project = "Implemente um Bloom filter e compare a taxa de falsos positivos com a teoria."
      }
  ]

systems :: [Topic]
systems =
  [ Topic
      { slug = "c-e-memoria"
      , title = "C, memória e assembly"
      , track = Systems
      , prereqs = ["como-computador-funciona", "terminal-git"]
      , summary = "O que o seu programa vira quando chega na máquina."
      , goals =
          [ "Desenhar stack e heap durante uma chamada de função"
          , "Ler o assembly gerado para um laço simples"
          , "Explicar por que percorrer uma matriz por colunas é mais lento"
          , "Achar um uso de memória inválido com um sanitizer"
          ]
      , resources = [Resource "Computer Systems: A Programmer's Perspective" "https://csapp.cs.cmu.edu"]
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
          [ Resource "Operating Systems: Three Easy Pieces" "https://pages.cs.wisc.edu/~remzi/OSTEP/"
          , Resource "Operating System Engineering (MIT 6.1810)" "https://pdos.csail.mit.edu/6.1810/"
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
          [ Resource "Beej's Guide to Network Programming" "https://beej.us/guide/bgnet/"
          , Resource "High Performance Browser Networking" "https://hpbn.co"
          ]
      , project = "Faça um servidor HTTP/1.1 em cima de sockets puros."
      }
  , Topic
      { slug = "bancos-de-dados"
      , title = "Bancos de dados"
      , track = Systems
      , prereqs = ["estruturas-dados", "sistemas-operacionais"]
      , summary = "SQL por cima; árvores B, logs e transações por baixo."
      , goals =
          [ "Ler um plano de execução e escolher um índice"
          , "Explicar os níveis de isolamento com anomalias de exemplo"
          , "Descrever como o write-ahead log recupera de uma queda"
          ]
      , resources =
          [ Resource "Database Systems (CMU 15-445)" "https://15445.courses.cs.cmu.edu"
          , Resource "Use The Index, Luke" "https://use-the-index-luke.com"
          ]
      , project = "Faça um banco chave-valor em disco com log e recuperação após queda."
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
          [ Resource "Distributed Systems (MIT 6.824)" "https://pdos.csail.mit.edu/6.824/"
          , Resource "Visualização do Raft" "https://raft.github.io"
          , Resource "Designing Data-Intensive Applications" "https://dataintensive.net"
          ]
      , project = "Implemente Raft e derrube nós de propósito para testar."
      }
  , Topic
      { slug = "seguranca"
      , title = "Segurança e criptografia"
      , track = Systems
      , prereqs = ["redes", "matematica-discreta"]
      , summary = "Pensar como quem ataca para construir melhor."
      , goals =
          [ "Montar um modelo de ameaças para um app seu"
          , "Explicar um buffer overflow e suas mitigações"
          , "Diferenciar hash, MAC, cifra e assinatura"
          ]
      , resources =
          [ Resource "Cryptopals" "https://cryptopals.com"
          , Resource
              "Computer Systems Security (MIT 6.858)"
              "https://ocw.mit.edu/courses/6-858-computer-systems-security-fall-2014/"
          ]
      , project = "Resolva o primeiro set do Cryptopals em Haskell."
      }
  ]

languages :: [Topic]
languages =
  [ Topic
      { slug = "interpretadores"
      , title = "Interpretadores"
      , track = Languages
      , prereqs = ["typeclasses", "estruturas-dados"]
      , summary = "Do texto à execução: lexer, parser, AST e avaliação."
      , goals =
          [ "Escrever um lexer e um parser com precedência de operadores"
          , "Implementar escopo léxico com closures"
          , "Explicar a diferença entre AST e bytecode"
          ]
      , resources = [Resource "Crafting Interpreters" "https://craftinginterpreters.com"]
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
              "Advanced Compilers (Cornell CS 6120)"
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
          [Resource "Practical Foundations for Programming Languages" "https://www.cs.cmu.edu/~rwh/pfpl/"]
      , project = "Implemente inferência Hindley-Milner para a sua linguagem."
      }
  ]

theory :: [Topic]
theory =
  [ Topic
      { slug = "automatos-computabilidade"
      , title = "Autômatos e computabilidade"
      , track = Theory
      , prereqs = ["matematica-discreta"]
      , summary = "O que dá para computar, e o que nunca vai dar."
      , goals =
          [ "Converter uma expressão regular em autômato"
          , "Mostrar que uma linguagem não é regular"
          , "Provar que o problema da parada é indecidível"
          ]
      , resources =
          [ Resource
              "Theory of Computation, Sipser (MIT 18.404J)"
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
              "Theory of Computation, Sipser (MIT 18.404J)"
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
          [ Resource "Programming Language Foundations in Agda" "https://plfa.github.io"
          , Resource "Software Foundations" "https://softwarefoundations.cis.upenn.edu"
          , Resource "Theorem Proving in Lean 4" "https://leanprover.github.io/theorem_proving_in_lean4/"
          ]
      , project = "Prove a corretude de um algoritmo de ordenação em Lean ou Agda."
      }
  ]

intelligence :: [Topic]
intelligence =
  [ Topic
      { slug = "machine-learning"
      , title = "Aprendizado de máquina"
      , track = Intelligence
      , prereqs = ["algebra-linear", "probabilidade", "estruturas-dados"]
      , summary = "Otimização, generalização e modelos clássicos."
      , goals =
          [ "Derivar o gradiente da regressão logística"
          , "Diagnosticar overfitting com treino e validação"
          , "Explicar o equilíbrio entre viés e variância"
          ]
      , resources =
          [Resource "Deep Learning (Goodfellow, Bengio, Courville)" "https://www.deeplearningbook.org"]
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
      , resources = [Resource "Neural Networks: Zero to Hero" "https://karpathy.ai/zero-to-hero.html"]
      , project = "Faça uma biblioteca de autodiff em Haskell e treine uma rede com ela."
      }
  ]
