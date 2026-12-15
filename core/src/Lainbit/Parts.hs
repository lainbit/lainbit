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
    [ ( "terminal-git"
      , [ Part "Andar no terminal" ["Navegar, copiar e mover arquivos", "Achar texto com grep e arquivos com find", "Permissões de arquivo e chmod"] []
        , Part "Juntar comandos" ["Pipes e redirecionamento", "Variáveis de ambiente e PATH", "Escrever um script de shell curto"] []
        , Part "Git no dia a dia" ["Criar commits pequenos", "Criar e juntar branches", "Resolver um conflito de merge"] []
        , Part "Git por dentro" ["Objetos blob, tree e commit", "Rebase e histórico linear", "Recuperar trabalho com reflog"] []
        ]
      )
    , ( "haskell-basico"
      , [ Part "Valores e tipos" ["Tipos básicos e listas", "Ler assinaturas de função", "Inferência de tipos"] []
        , Part "Dados próprios" ["Tipos soma e tipos produto", "Pattern matching", "Maybe e Either no lugar de erro"] []
        , Part "Funções" ["Recursão em listas", "map, filter e foldr", "Composição e aplicação parcial"] []
        , Part "Avaliação preguiçosa" ["Listas infinitas", "Thunks e seq"] []
        ]
      )
    , ( "como-computador-funciona"
      , [ Part "Bits" ["Binário e hexadecimal", "Complemento de dois", "Ponto flutuante e seus erros"] []
        , Part "Circuitos" ["Portas lógicas", "Somador e ULA", "Flip-flop e memória"] []
        , Part "Processador" ["Registradores e contador de programa", "Ciclo de busca e execução", "Linguagem de máquina e assembly"] []
        ]
      )
    , ( "matematica-discreta"
      , [ Part "Lógica" ["Proposições e conectivos", "Quantificadores", "Contrapositiva"] []
        , Part "Provas" ["Prova direta", "Prova por contradição", "Indução simples e forte"] []
        , Part "Conjuntos e relações" ["Operações com conjuntos", "Funções injetoras e sobrejetoras", "Relações de equivalência e de ordem"] []
        , Part "Contagem e grafos" ["Combinações e casa dos pombos", "Grafos, caminhos e ciclos", "Árvores", "Aritmética modular"] []
        ]
      )
    , ( "algebra-linear"
      , [ Part "Vetores" ["Combinação linear e independência", "Produto interno e ângulo", "Base e dimensão"] []
        , Part "Matrizes" ["Matriz como transformação", "Multiplicação de matrizes", "Inversa e determinante"] []
        , Part "Sistemas" ["Eliminação de Gauss", "Espaço nulo e espaço coluna"] []
        , Part "Autovalores" ["Achar autovalores e autovetores", "Diagonalização", "Decomposição SVD"] []
        ]
      )
    , ( "probabilidade"
      , [ Part "Base" ["Espaço amostral e eventos", "Probabilidade condicional", "Teorema de Bayes"] []
        , Part "Variáveis aleatórias" ["Esperança", "Variância", "Binomial, Poisson e normal"] []
        , Part "Muitas amostras" ["Lei dos grandes números", "Teorema central do limite"] []
        , Part "Informação" ["Entropia", "Entropia cruzada e divergência KL"] []
        ]
      )
    , ( "typeclasses"
      , [ Part "Classes" ["Eq, Ord e Show", "Semigroup e Monoid", "Escrever a própria classe"] []
        , Part "Functor e Applicative" ["Instância de Functor", "Instância de Applicative", "Validação com Applicative"] []
        , Part "Monad" ["Encadear com do", "State do zero", "As três leis"] []
        , Part "Percorrer" ["Foldable", "Traversable e traverse"] []
        ]
      )
    , ( "haskell-aplicado"
      , [ Part "Projeto" ["Cabal, biblioteca e executável", "Módulos e o que exportar"] []
        , Part "Testes" ["Testes com Hspec", "Propriedades com QuickCheck"] []
        , Part "Efeitos" ["IO e exceções", "ReaderT sobre IO", "Concorrência com STM"] []
        , Part "Desempenho" ["Text e ByteString", "Vazamento de memória e profiler"] []
        ]
      )
    , ( "teoria-categorias"
      , [ Part "Começo" ["Objetos, setas e composição", "Produtos e coprodutos", "Isomorfismo"] []
        , Part "Functores" ["Functor entre categorias", "Transformação natural", "Lema de Yoneda"] []
        , Part "Mônadas" ["Adjunções", "Mônada como monoide", "Categoria de Kleisli"] []
        ]
      )
    , ( "estruturas-dados"
      , [ Part "Custo" ["Notação O", "Pior caso e caso médio", "Custo amortizado"] []
        , Part "Lineares" ["Vetor e lista ligada", "Pilha e fila"] []
        , Part "Busca" ["Tabela hash e colisões", "Árvore binária de busca", "Árvores balanceadas"] []
        , Part "Prioridade e grafos" ["Heap binário", "Lista e matriz de adjacência", "Union-find"] []
        ]
      )
    , ( "algoritmos"
      , [ Part "Ordenar e buscar" ["Busca binária", "Merge sort e quicksort", "Limite n log n"] []
        , Part "Dividir e conquistar" ["Recorrências", "Teorema mestre"] []
        , Part "Técnicas" ["Programação dinâmica", "Algoritmos gulosos", "Backtracking"] []
        ]
      )
    , ( "algoritmos-avancados"
      , [ Part "Fluxo" ["Fluxo máximo e corte mínimo", "Emparelhamento bipartido"] []
        , Part "Aleatoriedade" ["Quicksort aleatorizado", "Filtro de Bloom", "Hash universal"] []
        , Part "Aproximação" ["Cobertura de vértices", "Programação linear"] []
        , Part "Texto" ["KMP", "Trie e array de sufixos"] []
        ]
      )
    , ( "c-e-memoria"
      , [ Part "Linguagem C" ["Ponteiros e vetores", "Structs e alinhamento", "Compilar, montar e ligar"] []
        , Part "Memória" ["Stack e heap", "malloc, free e vazamentos", "Sanitizers e depurador"] []
        , Part "Máquina" ["Ler assembly de um laço", "Convenção de chamada", "Cache e localidade"] []
        ]
      )
    , ( "sistemas-operacionais"
      , [ Part "Processos" ["fork, exec e wait", "Troca de contexto", "Escalonamento"] []
        , Part "Memória virtual" ["Páginas e tabela de páginas", "TLB", "Troca de páginas"] []
        , Part "Concorrência" ["Condição de corrida", "Mutex, semáforo e condição", "Deadlock"] []
        , Part "Arquivos" ["Inodes e diretórios", "Journaling", "Chamadas de sistema"] []
        ]
      )
    , ( "redes"
      , [ Part "Camadas" ["Modelo em camadas", "Ethernet e endereço MAC", "IP, sub-redes e roteamento"] []
        , Part "Transporte" ["UDP", "Handshake e retransmissão no TCP", "Controle de congestionamento"] []
        , Part "Aplicação" ["DNS", "HTTP/1.1, HTTP/2 e HTTP/3", "TLS e certificados"] []
        ]
      )
    , ( "bancos-de-dados"
      , [ Part "Guardar em disco" ["Páginas e registros", "Páginas mantidas na memória", "Árvore LSM"] []
        , Part "Por dentro" ["Índice B-tree", "Plano de execução", "Write-ahead log"] []
        , Part "Executar consultas" ["Algoritmos de junção", "Estimar o custo de um plano"] []
        , Part "Transações" ["ACID", "Níveis de isolamento", "MVCC"] []
        ]
      )
    , ( "sistemas-distribuidos"
      , [ Part "Problemas" ["Falhas parciais e timeouts", "Relógios lógicos", "Teorema CAP"] []
        , Part "Cópias" ["Replicação com líder", "Quórum", "Consistência eventual"] []
        , Part "Acordo" ["Eleição no Raft", "Replicação de log no Raft"] []
        , Part "Na prática" ["Particionamento", "Operações idempotentes", "Filas e mensagens"] []
        ]
      )
    , ( "seguranca"
      , [ Part "Criptografia" ["Hash e senhas", "Cifra simétrica", "Chave pública e assinatura"] []
        , Part "Ataques" ["Buffer overflow", "Injeção de SQL", "XSS e CSRF"] []
        , Part "Defesa" ["Modelo de ameaças", "Menor privilégio", "Autenticação e sessões"] []
        ]
      )
    , ( "interpretadores"
      , [ Part "Ler o programa" ["Lexer", "Parser recursivo", "Precedência de operadores"] []
        , Part "Executar" ["Avaliar a AST", "Ambientes e escopo léxico", "Closures"] []
        , Part "Máquina virtual" ["Gerar bytecode", "Pilha de execução", "Coleta de lixo"] []
        ]
      )
    , ( "compiladores"
      , [ Part "Frente" ["Análise semântica", "Tabela de símbolos"] []
        , Part "Meio" ["Representação intermediária", "Forma SSA", "Eliminação de código morto", "Propagação de constantes"] []
        , Part "Fundo" ["Seleção de instruções", "Alocação de registradores", "Geração de assembly"] []
        ]
      )
    , ( "sistemas-de-tipos"
      , [ Part "Cálculo lambda" ["Redução beta", "Codificação de Church", "Cálculo simplesmente tipado"] []
        , Part "Garantias" ["Regras de tipagem", "Progresso e preservação"] []
        , Part "Inferência" ["Unificação", "Hindley-Milner", "Polimorfismo paramétrico"] []
        ]
      )
    , ( "automatos-computabilidade"
      , [ Part "Linguagens regulares" ["Autômato finito", "Expressões regulares", "Lema do bombeamento"] []
        , Part "Livres de contexto" ["Gramáticas", "Autômato de pilha"] []
        , Part "Computabilidade" ["Máquina de Turing", "Problema da parada", "Redução entre problemas"] []
        ]
      )
    , ( "complexidade"
      , [ Part "Classes" ["P e NP", "coNP e PSPACE"] []
        , Part "NP-completude" ["SAT e teorema de Cook-Levin", "Reduções polinomiais", "Problemas NP-completos clássicos"] []
        , Part "Conviver com o difícil" ["Heurísticas", "Aproximação com garantia", "Solucionadores SAT"] []
        ]
      )
    , ( "provas-formais"
      , [ Part "Provas como programas" ["Curry-Howard", "Igualdade e reescrita"] []
        , Part "Assistente" ["Táticas básicas", "Indução no assistente", "Lemas auxiliares"] []
        , Part "Tipos dependentes" ["Vetor com tamanho no tipo", "Invariantes nos tipos"] []
        ]
      )
    , ( "machine-learning"
      , [ Part "Começo" ["Treino, validação e teste", "Regressão linear", "Gradiente descendente"] []
        , Part "Classificar" ["Regressão logística", "Árvores e florestas", "k vizinhos mais próximos"] []
        , Part "Avaliar" ["Precisão e revocação", "Overfitting e regularização", "Viés e variância"] []
        , Part "Sem rótulo" ["k-means", "Análise de componentes principais"] []
        ]
      )
    , ( "redes-neurais"
      , [ Part "Base" ["Neurônio e função de ativação", "Retropropagação", "Otimizadores"] []
        , Part "Arquiteturas" ["Convolução", "Embeddings", "Atenção", "Transformer"] []
        , Part "Treinar" ["Taxa de aprendizado e lotes", "Dropout e normalização", "Ajuste fino"] []
        ]
      )
    , ( "redacao-dissertacao"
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
    , ( "concorrencia-haskell"
      , [ Part "Fios leves" ["forkIO e MVar", "Exceções assíncronas", "async e cancelamento"] []
        , Part "Memória transacional" ["TVar e atomically", "retry e orElse"] []
        , Part "Paralelismo" ["Estratégias e sparks", "Medir ganho com mais núcleos"] []
        ]
      )
    , ( "tipos-avancados"
      , [ Part "Tipos mais ricos" ["GADTs", "Tipos existenciais", "Polimorfismo de rank n"] []
        , Part "Programar nos tipos" ["DataKinds", "Famílias de tipos", "Tipos fantasma"] []
        , Part "Desenhar bibliotecas" ["Construtores inteligentes", "Estados no tipo", "Mensagens de erro próprias"] []
        ]
      )
    , ( "primeiro-programa"
      , [ Part "Preparar o lugar" ["Rodar Python no navegador, no celular ou no computador", "Escrever um texto na tela com print", "Salvar um programa e rodar de novo"] ["https://www.youtube.com/watch?v=rh65Lh5V7S0", "https://www.youtube.com/watch?v=cyJiQHMcyzY"]
        , Part "Guardar valores" ["Variáveis e atribuição", "Números, textos e valores lógicos", "Ler o que a pessoa digita com input", "Converter texto em número"] ["https://www.youtube.com/watch?v=31llNGKWDdo"]
        , Part "Decidir" ["Comparações e os conectivos and, or e not", "if, elif e else", "Indentação e blocos"] ["https://www.youtube.com/watch?v=K10u3XIf1-Q"]
        , Part "Repetir" ["while com condição de parada", "for com range", "Contadores e acumuladores"] ["https://www.youtube.com/watch?v=LH6OIn2lBaI", "https://www.youtube.com/watch?v=0nQydU6FQF8"]
        ]
      )
    , ( "funcoes-e-colecoes"
      , [ Part "Funções" ["Parâmetros e valor de retorno", "Variáveis locais e globais", "Importar módulos prontos"] ["https://www.youtube.com/watch?v=AMUxtcJ8yfc"]
        , Part "Listas e textos" ["Índices e fatias", "Percorrer uma lista com for", "Métodos de texto: split, join e strip"] ["https://www.youtube.com/watch?v=N1hTsbW50eM"]
        , Part "Dicionários e conjuntos" ["Buscar um valor pela chave", "Contar ocorrências com dicionário", "Tirar repetidos com conjunto"] ["https://www.youtube.com/watch?v=ZWj8o692qGY"]
        , Part "Arquivos" ["Ler e escrever um arquivo de texto", "Ler uma planilha CSV", "Acentos e UTF-8"] ["https://www.youtube.com/watch?v=neCfKlK74a8"]
        ]
      )
    , ( "desenho-de-programas"
      , [ Part "Quebrar o problema" ["Escrever exemplos de entrada e saída antes do código", "Dividir em funções pequenas", "Separar cálculo de leitura e impressão"] ["https://www.youtube.com/watch?v=_bZe0sh0tCs"]
        , Part "Modelar dados" ["Escolher nomes que explicam", "Criar uma classe com atributos e métodos", "Manter um objeto sempre válido"] ["https://www.youtube.com/watch?v=dJyZmwLpxnE"]
        , Part "Quando dá errado" ["Usar o depurador com breakpoint", "Tratar exceções com try e except", "Reduzir um bug ao menor exemplo"] ["https://www.youtube.com/watch?v=dkuu0kbl_Fc", "https://www.youtube.com/watch?v=xz2B3bfNjEk"]
        , Part "Recursão" ["Caso base e passo recursivo", "Desenhar a pilha de chamadas", "Trocar recursão por laço"] ["https://www.youtube.com/watch?v=fbj5Y19x0fs"]
        ]
      )
    , ( "ler-documentacao"
      , [ Part "Inglês para ler" ["Passar o olho para achar o assunto e a resposta", "Palavras que se repetem em todo manual", "Usar o tradutor sem perder o termo técnico"] ["https://www.youtube.com/watch?v=C-Mc6SlvrfM", "https://www.youtube.com/watch?v=XDbUO-dm4jQ"]
        , Part "Dentro de um manual" ["Diferença entre tutorial, guia e referência", "Ler a assinatura de uma função na documentação", "Conferir a versão do que está lendo"] ["https://www.youtube.com/watch?v=rI4BX_bW9qA", "https://www.youtube.com/watch?v=_1yN9RCZDwk"]
        , Part "Pedir ajuda" ["Pesquisar a mensagem de erro sem os dados pessoais", "Montar um exemplo mínimo que outra pessoa consegue rodar", "Conferir na fonte a resposta de um fórum ou de uma IA"] []
        ]
      )
    , ( "matematica-de-base"
      , [ Part "Álgebra sem medo" ["Isolar uma variável", "Potências e raízes", "Fatorar e simplificar uma expressão"] []
        , Part "Funções e seus gráficos" ["Domínio, imagem e leitura de gráfico", "Função afim e quadrática", "Composição e função inversa"] ["https://www.youtube.com/watch?v=6OkI2V-kUo4"]
        , Part "Crescer e encolher" ["Exponencial e tempo de duplicação", "Logaritmo na base 2", "Propriedades do logaritmo"] ["https://www.youtube.com/watch?v=MSUreYH2bDE", "https://www.youtube.com/watch?v=nPE5TXdqug0"]
        , Part "Somas e ângulos" ["Notação de somatório", "Soma de progressões", "Seno e cosseno no círculo"] ["https://www.youtube.com/watch?v=AyZCHk9_BPg", "https://www.youtube.com/watch?v=sFmTiBXcFd0"]
        ]
      )
    , ( "calculo"
      , [ Part "Limites" ["Ideia de aproximação", "Continuidade", "Comparar crescimento com limites"] ["https://www.youtube.com/watch?v=h8mn9FJUrZg"]
        , Part "Derivadas" ["Derivada como inclinação da reta tangente", "Regras do produto e da cadeia", "Máximos e mínimos"] ["https://www.youtube.com/watch?v=-RdvM3J9DpA", "https://www.youtube.com/watch?v=2NBVVW3XvZc", "https://www.youtube.com/watch?v=dDwWaoJlSlA"]
        , Part "Integrais" ["Integral como área acumulada", "Teorema fundamental do cálculo", "Integração por substituição"] ["https://www.youtube.com/watch?v=pJpUMUJlLpk"]
        , Part "Várias variáveis" ["Derivada parcial", "Vetor gradiente", "Aproximar uma função por seu polinômio de Taylor"] ["https://www.youtube.com/watch?v=3ktGwOYFwQk"]
        ]
      )
    , ( "estatistica"
      , [ Part "Descrever" ["Média, mediana e quartis", "Desvio padrão", "Histograma e gráfico de dispersão"] ["https://www.youtube.com/watch?v=mSk2vjGXA90"]
        , Part "Estimar" ["População, amostra e viés de seleção", "Intervalo de confiança", "Reamostragem com bootstrap"] ["https://www.youtube.com/watch?v=MmWwHz8nsVc", "https://www.youtube.com/watch?v=xMRJpDG8bvs"]
        , Part "Testar" ["Hipótese nula e valor p", "Erros do tipo I e II", "Poder do teste e tamanho da amostra"] ["https://www.youtube.com/watch?v=uH3CCIoGbog"]
        , Part "Relacionar" ["Correlação", "Regressão linear simples", "Variável de confusão e causalidade"] ["https://www.youtube.com/watch?v=uF78_zMorHU", "https://www.youtube.com/watch?v=KJFc_fR6lAE"]
        ]
      )
    , ( "metodos-numericos"
      , [ Part "Erros" ["Arredondamento e cancelamento", "Problema mal condicionado", "Critério de parada"] ["https://www.youtube.com/watch?v=usAVN11obrk"]
        , Part "Raízes e sistemas" ["Bisseção e Newton", "Pivoteamento na eliminação de Gauss", "Métodos iterativos de Jacobi e Gauss-Seidel"] ["https://www.youtube.com/watch?v=l5NE-2k8T8Y"]
        , Part "Aproximar" ["Interpolação", "Mínimos quadrados", "Trapézios e Simpson"] ["https://www.youtube.com/watch?v=OuB9fULYYZ0", "https://www.youtube.com/watch?v=Sk-4b64xKeQ"]
        , Part "Simular" ["Método de Euler para equações diferenciais", "Runge-Kutta", "Monte Carlo"] ["https://www.youtube.com/watch?v=_dqcIbabEJk"]
        ]
      )
    , ( "programacao-competitiva"
      , [ Part "Começar a competir" ["Ler o enunciado atrás dos limites de entrada", "Estimar se a solução cabe no tempo", "Interpretar resposta errada e tempo excedido"] []
        , Part "Truques de base" ["Somas de prefixo", "Dois ponteiros", "Busca binária na resposta"] ["https://www.youtube.com/watch?v=s9W9zJrcrzY"]
        , Part "Estruturas rápidas" ["Árvore de segmentos", "Árvore de Fenwick", "Propagação preguiçosa"] ["https://www.youtube.com/watch?v=OW_nQN-UQhA", "https://www.youtube.com/watch?v=gvaDSThIDhk"]
        , Part "Programação dinâmica sob pressão" ["Mochila e variações", "Programação dinâmica com máscara de bits", "Programação dinâmica em árvore"] ["https://www.youtube.com/watch?v=IGBXQVZblxg"]
        ]
      )
    , ( "computacao-paralela"
      , [ Part "Pensar em paralelo" ["Trabalho, profundidade e aceleração", "Lei de Amdahl", "Dividir dados ou dividir tarefas"] ["https://www.youtube.com/watch?v=QApHDvt8Hm4"]
        , Part "Memória compartilhada" ["Laços paralelos com OpenMP", "Redução e regiões críticas", "Compartilhamento falso de cache"] ["https://www.youtube.com/watch?v=1JU931jZP2s", "https://www.youtube.com/watch?v=FJ5jSO9PJtc"]
        , Part "Troca de mensagens" ["Processos e comunicadores no MPI", "Enviar, receber e difundir", "Evitar deadlock entre processos"] ["https://www.youtube.com/watch?v=nYRc0UcT_YU"]
        , Part "Placas de vídeo" ["Por que uma GPU tem milhares de núcleos", "Escrever um kernel simples", "Custo de mover dados para a placa"] ["https://www.youtube.com/watch?v=OcRLGGMd-A4"]
        ]
      )
    , ( "arquitetura-de-computadores"
      , [ Part "Conjunto de instruções" ["Instruções aritméticas, de memória e de desvio", "Formatos e modos de endereçamento", "RISC e CISC"] ["https://www.youtube.com/watch?v=V5qE-u6jGo4", "https://www.youtube.com/watch?v=i01yuM5KyNg"]
        , Part "Pipeline" ["Estágios de uma instrução", "Conflitos de dados e de controle", "Previsão de desvios"] ["https://www.youtube.com/watch?v=QnpDwbLHOfY"]
        , Part "Hierarquia de memória" ["Linhas, conjuntos e associatividade da cache", "Taxa de acerto e tempo médio de acesso", "Políticas de escrita"] ["https://www.youtube.com/watch?v=7j7A88izk8E"]
        , Part "Entrada e saída" ["Barramentos e dispositivos", "Interrupções e acesso direto à memória", "Disco rígido e SSD"] ["https://www.youtube.com/watch?v=O2YILF5BfIE"]
        ]
      )
    , ( "programar-em-c"
      , [ Part "Do Python ao C" ["Tipos declarados e limites de int", "Compilar com avisos ligados", "printf, scanf e formatos"] ["https://www.youtube.com/watch?v=hPHm98pS4zo"]
        , Part "Funções e ponteiros" ["Passagem por valor", "Endereço e indireção", "Vetor como argumento de função"] ["https://www.youtube.com/watch?v=r3ooCq07dOA", "https://www.youtube.com/watch?v=9aRluvp7Nc8"]
        , Part "Textos e registros" ["Strings terminadas em zero", "Juntar dados com struct", "Ler e gravar arquivos com fopen"] ["https://www.youtube.com/watch?v=fac-pNtxsdM", "https://www.youtube.com/watch?v=-SgbvUL2UVc"]
        , Part "Programas maiores" ["Arquivos .h e .c", "Automatizar a compilação com make", "Tratar o erro de cada chamada"] ["https://www.youtube.com/watch?v=THTUPFpY-SU"]
        ]
      )
    , ( "sistemas-embarcados"
      , [ Part "Placa e pinos" ["Entrada e saída digital", "Leitura analógica e PWM", "Simular a placa antes de comprar"] ["https://www.youtube.com/watch?v=NSC_bW4vW0U", "https://www.youtube.com/watch?v=CrHJj4OQ6Sw", "https://www.youtube.com/watch?v=BZlPE8Fzeck"]
        , Part "Tempo" ["Interrupções", "Temporizadores no lugar de delay", "Máquina de estados"] ["https://www.youtube.com/watch?v=3IFcafUIkOM"]
        , Part "Conversar" ["Comunicação serial", "I2C e SPI", "Enviar leituras pela rede"] []
        , Part "Várias tarefas" ["Tarefas e prioridades em um RTOS", "Filas entre tarefas", "Economia de bateria"] ["https://www.youtube.com/watch?v=_PKJTS38HM8"]
        ]
      )
    , ( "paginas-web"
      , [ Part "Estrutura" ["Títulos, parágrafos, listas e links", "Imagens com texto alternativo", "Formulários e rótulos"] ["https://www.youtube.com/watch?v=E6CdIawPTh0"]
        , Part "Aparência" ["Seletores e cascata do CSS", "Modelo de caixa", "Cores, fontes e contraste"] ["https://www.youtube.com/watch?v=B4FU3NFRTDw"]
        , Part "Organizar a tela" ["Flexbox", "Grid", "Adaptar ao tamanho da tela"] ["https://www.youtube.com/watch?v=YeGn9nGies0", "https://www.youtube.com/watch?v=kZTmF63CyPc"]
        , Part "Para todo mundo" ["HTML semântico", "Navegar só com o teclado", "Página leve em internet lenta"] ["https://www.youtube.com/watch?v=zWARLxSSDHI"]
        ]
      )
    , ( "javascript-no-navegador"
      , [ Part "A linguagem" ["let, const e tipos", "Funções e funções de seta", "Objetos e métodos de lista"] ["https://www.youtube.com/watch?v=Vbabsye7mWo", "https://www.youtube.com/watch?v=mc3TKp2XzhI"]
        , Part "Mexer na página" ["Achar e mudar elementos", "Responder a eventos", "Validar um formulário"] ["https://www.youtube.com/watch?v=WWZX8RWLxIk", "https://www.youtube.com/watch?v=wWnBB-mZIvY"]
        , Part "Esperar sem travar" ["Laço de eventos", "Promessas, async e await", "Buscar dados com fetch"] ["https://www.youtube.com/watch?v=6lbBaM18X3g", "https://www.youtube.com/watch?v=q28lfkBd9F4"]
        , Part "Aplicação de verdade" ["Estado separado da tela", "Guardar dados no navegador", "Funcionar sem internet"] ["https://www.youtube.com/watch?v=zmuP_2qmWfE"]
        ]
      )
    , ( "interacao-humano-computador"
      , [ Part "Entender pessoas" ["Percepção, memória e atenção", "Observar e entrevistar quem vai usar", "Descrever uma tarefa do começo ao fim"] ["https://www.youtube.com/watch?v=cMdbD7PKCqc"]
        , Part "Desenhar" ["Rascunho no papel", "Protótipo navegável", "Consistência e retorno do sistema"] ["https://www.youtube.com/watch?v=Rzlx9WQ98c8"]
        , Part "Avaliar" ["Heurísticas de Nielsen", "Teste de usabilidade com cinco pessoas", "Medir tempo, erros e satisfação"] ["https://www.youtube.com/watch?v=1gBV5PmiQz4", "https://www.youtube.com/watch?v=HFAmiNVFuj4"]
        , Part "Incluir" ["Contraste e tamanho de toque", "Deficiências permanentes e situações passageiras", "Diretrizes WCAG e eMAG"] ["https://www.youtube.com/watch?v=JS13yObcBG8"]
        ]
      )
    , ( "computacao-grafica"
      , [ Part "Desenhar em 2D" ["Retas e triângulos pixel a pixel", "Transformações com matrizes", "Coordenadas homogêneas"] ["https://www.youtube.com/watch?v=birX8wltc8Y", "https://www.youtube.com/watch?v=HYRbRAc2eQI"]
        , Part "Da cena à tela" ["Câmera e projeção", "Recorte e buffer de profundidade", "Etapas do pipeline gráfico"] ["https://www.youtube.com/watch?v=x_6KiG8OocA"]
        , Part "Luz e material" ["Iluminação difusa e especular", "Texturas", "Programar um shader"] []
        , Part "Traçado de raios" ["Interseção de raio com esfera", "Sombras e reflexos", "Estruturas para acelerar a busca"] ["https://www.youtube.com/watch?v=gGhDYWJUiYY", "https://www.youtube.com/watch?v=LlNaI6upK94"]
        ]
      )
    , ( "jogos-digitais"
      , [ Part "O coração do jogo" ["Laço principal e tempo entre quadros", "Ler teclado, toque e controle", "Cenas e objetos"] ["https://www.youtube.com/watch?v=RO_DD1U1KWg", "https://www.youtube.com/watch?v=0RPU8eTF4q4"]
        , Part "Movimento" ["Velocidade e aceleração", "Detecção de colisão", "Câmera que segue o jogador"] ["https://www.youtube.com/watch?v=PKLyW3_yGUI", "https://www.youtube.com/watch?v=gkwpFS9zNBU"]
        , Part "Comportamento" ["Máquina de estados do inimigo", "Achar caminho no mapa", "Sortear sem frustrar"] []
        , Part "Regras e sensação" ["Mecânica, meta e risco", "Balancear a dificuldade", "Som e retorno visual"] ["https://www.youtube.com/watch?v=V_2n4fOG8wg", "https://www.youtube.com/watch?v=hLzqN9J40yE"]
        ]
      )
    , ( "testes-e-refatoracao"
      , [ Part "Primeiros testes" ["Arrumar, agir e conferir", "Testar casos de borda", "Rodar tudo com um comando"] ["https://www.youtube.com/watch?v=HcDJdKfm5nA", "https://www.youtube.com/watch?v=pZvhZ-Lr-PE"]
        , Part "O que testar" ["Unidade, integração e ponta a ponta", "Trocar rede e relógio por dublês", "Testes que geram entradas ao acaso"] ["https://www.youtube.com/watch?v=5HBS5M97wXo"]
        , Part "Testar antes" ["Ciclo vermelho, verde e refatorar", "Transformar um bug em teste", "O que a cobertura mostra e o que esconde"] ["https://www.youtube.com/watch?v=bLdEypr2e-8"]
        , Part "Melhorar sem mudar o efeito" ["Reconhecer código duplicado e função longa", "Extrair função e renomear", "Passos pequenos com commit a cada um"] ["https://www.youtube.com/watch?v=H__7Kx8Z7hE"]
        ]
      )
    , ( "servicos-web"
      , [ Part "Falar HTTP" ["Métodos, códigos de resposta e cabeçalhos", "Endereços que representam recursos", "JSON"] ["https://www.youtube.com/watch?v=ghTrp1x_1As"]
        , Part "Responder pedidos" ["Rotas e funções de resposta", "Validar a entrada", "Mensagens de erro úteis"] ["https://www.youtube.com/watch?v=FBLAV1SbJFk", "https://www.youtube.com/watch?v=JFJErxis_ZM"]
        , Part "Guardar" ["Conectar ao banco de dados", "Migrações do esquema", "Consultas com parâmetros"] []
        , Part "Saber quem é" ["Guardar senha com hash e sal", "Sessão, cookie e token", "Permissões por pessoa"] ["https://www.youtube.com/watch?v=3UQkw1JLS4w"]
        ]
      )
    , ( "engenharia-de-software"
      , [ Part "Descobrir o que fazer" ["Conversar com quem tem o problema", "Histórias de usuário e critérios de aceite", "Requisitos não funcionais"] ["https://www.youtube.com/watch?v=AJmCNoi9NTI", "https://www.youtube.com/watch?v=yG6GUqrje1k"]
        , Part "Trabalhar em equipe" ["Ciclos curtos e entrega contínua", "Quadro de tarefas e limite de trabalho aberto", "Estimar e renegociar o escopo"] ["https://www.youtube.com/watch?v=i5WR9xFKg70"]
        , Part "Código de muita gente" ["Fluxo de branches", "Revisar e receber revisão", "Integração contínua"] ["https://www.youtube.com/watch?v=oweffeS8TRc", "https://www.youtube.com/watch?v=IMerCpaT_zM", "https://www.youtube.com/watch?v=IKjcdYQvcDo"]
        , Part "Manter" ["Registrar decisões e motivos", "Dívida técnica", "Versões e notas de lançamento"] []
        ]
      )
    , ( "etica-e-privacidade"
      , [ Part "Privacidade na lei" ["Dado pessoal e dado sensível", "Bases legais, finalidade e necessidade", "Direitos da pessoa e papel da ANPD"] ["https://www.youtube.com/watch?v=So9Lhgbq2sk"]
        , Part "Internet e obra" ["Marco Civil e neutralidade da rede", "Licenças livres e direito autoral", "Responsabilidade por conteúdo de terceiros"] ["https://www.youtube.com/watch?v=L0mKvO27n_g", "https://www.youtube.com/watch?v=fPfzp6ov2bQ"]
        , Part "Decisões automáticas" ["Viés nos dados e no uso", "Explicar uma decisão para quem foi afetado", "Vigilância e reconhecimento facial"] ["https://www.youtube.com/watch?v=GqeaDEMp_PY", "https://www.youtube.com/watch?v=p4QwU2Y5JGE"]
        , Part "Profissão" ["Códigos de conduta da área", "Denunciar um risco", "Impacto ambiental do software"] ["https://www.youtube.com/watch?v=gtO20bGQgbY"]
        ]
      )
    , ( "arquitetura-de-software"
      , [ Part "Módulos" ["Coesão e acoplamento", "Esconder decisões atrás de uma interface", "Direção das dependências"] ["https://www.youtube.com/watch?v=6SfrO3D4dHM"]
        , Part "Formas conhecidas" ["Camadas", "Portas e adaptadores", "Eventos e filas"] ["https://www.youtube.com/watch?v=LHhm1gzIzOE"]
        , Part "Padrões de projeto" ["Strategy e Observer", "Adapter e Decorator", "Quando um padrão só atrapalha"] ["https://www.youtube.com/watch?v=DzlXwgsc_AU", "https://www.youtube.com/watch?v=iMV1aHaijhQ"]
        , Part "Escolher" ["Monolito e microsserviços", "Custo de uma decisão difícil de desfazer", "Diagramas que outra pessoa entende"] ["https://www.youtube.com/watch?v=ooJjxNsQnK4"]
        ]
      )
    , ( "nuvem-e-conteineres"
      , [ Part "Servidor" ["Acesso por SSH com chave", "Serviço que volta depois de reiniciar", "Proxy reverso e certificado"] ["https://www.youtube.com/watch?v=VX3phETfmZ8"]
        , Part "Contêineres" ["Imagem, camada e contêiner", "Escrever um Dockerfile enxuto", "Volumes e redes"] ["https://www.youtube.com/watch?v=ntbpIfS44Gw", "https://www.youtube.com/watch?v=85k8se4Zo70"]
        , Part "Automatizar" ["Infraestrutura descrita em arquivo", "Publicar sem tirar do ar", "Orquestração com Kubernetes"] ["https://www.youtube.com/watch?v=mVL0nOM3AGo"]
        , Part "Operar" ["Logs, métricas e rastros", "Alertas que merecem acordar alguém", "Cópia de segurança testada"] ["https://www.youtube.com/watch?v=qffRr6b908w"]
        ]
      )
    , ( "projeto-final"
      , [ Part "Escolher" ["Problema de alguém que você conhece", "Ler o que já existe", "Proposta de uma página com o que fica de fora"] ["https://www.youtube.com/watch?v=1nvDIeR8mr4", "https://www.youtube.com/watch?v=i6nWH7STrb4"]
        , Part "Construir" ["Primeira versão inteira, mesmo que simples", "Diário de decisões", "Testes e entrega a cada semana"] []
        , Part "Avaliar" ["Medir se resolveu o problema", "Testar com gente de fora", "Limites e riscos"] []
        , Part "Mostrar" ["Código aberto com instruções", "Relatório com referências", "Apresentação de quinze minutos"] ["https://www.youtube.com/watch?v=k4Rsy8GbKE0", "https://www.youtube.com/watch?v=L3tZAUAu23I"]
        ]
      )
    , ( "modelagem-e-sql"
      , [ Part "Modelar" ["Modelo relacional", "Normalização", "Chaves e restrições"] ["https://www.youtube.com/watch?v=IpFn-KsWPW0", "https://www.youtube.com/watch?v=TOFZQ5wm1UI"]
        , Part "SQL" ["Consultas e filtros", "Joins", "Agregações e janelas"] ["https://www.youtube.com/watch?v=GaOlyL3Uv9M", "https://www.youtube.com/watch?v=165r4qUvp8Q", "https://www.youtube.com/watch?v=VRPsBvN4hyY"]
        , Part "Mudar e proteger" ["Inserir, alterar e apagar com cuidado", "Índices em termos simples", "Usar o banco a partir de um programa"] ["https://www.youtube.com/watch?v=lb1eN-D5v9Y"]
        ]
      )
    , ( "inteligencia-artificial"
      , [ Part "Procurar" ["Modelar estados, ações e custo", "Busca em largura e de custo uniforme", "A* e heurística admissível"] ["https://www.youtube.com/watch?v=nwvGg94ivac", "https://www.youtube.com/watch?v=Y9Rs90WBZb8"]
        , Part "Jogar" ["Minimax", "Poda alfa-beta", "Função de avaliação"] ["https://www.youtube.com/watch?v=ceU9sNFaSM8"]
        , Part "Restringir" ["Variáveis, domínios e restrições", "Retrocesso com propagação", "Busca local"] ["https://www.youtube.com/watch?v=hdMZxZkhV_s"]
        , Part "Decidir sem certeza" ["Redes bayesianas", "Processos de decisão de Markov", "Aprendizado por reforço"] ["https://www.youtube.com/watch?v=GiPXPvk3OKc"]
        ]
      )
    , ( "recuperacao-de-informacao"
      , [ Part "Indexar" ["Separar palavras e radicais", "Índice invertido", "Consultas com E, OU e frase exata"] ["https://www.youtube.com/watch?v=dRQYShH-Nxw"]
        , Part "Ordenar" ["Peso TF-IDF", "Similaridade do cosseno", "BM25"] ["https://www.youtube.com/watch?v=RVx_QYZPGaU", "https://www.youtube.com/watch?v=pRyuk8u2vT0"]
        , Part "Entender o sentido" ["Vetores de palavras e de frases", "Vizinhos mais próximos aproximados", "Juntar busca por palavra e por sentido"] ["https://www.youtube.com/watch?v=ygRurMXa5uw"]
        , Part "Medir" ["Precisão nos primeiros resultados", "Coleções com julgamento humano", "Viés de posição nos cliques"] []
        ]
      )
    , ( "paradigmas-de-programacao"
      , [ Part "Comparar" ["Estado e sequência de comandos", "Tipagem estática e dinâmica", "Escopo e tempo de vida"] ["https://www.youtube.com/watch?v=UubmwhIbHUY", "https://www.youtube.com/watch?v=7R6CIDND87Y"]
        , Part "Objetos" ["Encapsulamento", "Polimorfismo", "Composição no lugar de herança"] ["https://www.youtube.com/watch?v=cmxIBX44Uws"]
        , Part "Funções como valor" ["Funções puras e imutabilidade", "map, filter e reduce", "Closures na prática"] ["https://www.youtube.com/watch?v=hdXsufVSB7o"]
        , Part "Regras e consultas" ["Fatos e regras em Prolog", "Unificação e retrocesso", "SQL como linguagem declarativa"] ["https://www.youtube.com/watch?v=omLANiMqbuY"]
        ]
      )
    , ( "criptografia"
      , [ Part "Segredo compartilhado" ["Segurança perfeita e cifra de uso único", "Cifras de bloco e modos de operação", "Cifra autenticada"] []
        , Part "Números primos" ["Aritmética modular e inverso", "Troca de chaves Diffie-Hellman", "RSA e por que fatorar é difícil"] ["https://www.youtube.com/watch?v=y4v8tdU7nmk", "https://www.youtube.com/watch?v=yqo3Xa06tZc"]
        , Part "Curvas e assinaturas" ["Soma de pontos em uma curva elíptica", "Assinatura digital", "Certificados e cadeia de confiança"] ["https://www.youtube.com/watch?v=AEVrpvaObdI"]
        , Part "Provar sem revelar" ["Definição de segurança como jogo", "Prova de conhecimento zero", "Criptografia resistente a computador quântico"] []
        ]
      )
    , ( "orientacao-a-objetos"
      , [ Part "Classes e objetos" ["Classe, objeto e instância", "Atributos e métodos", "Construtores"] ["https://www.youtube.com/watch?v=yhEqroz32Nk", "https://www.youtube.com/watch?v=GHLFEhdk7Ys", "https://www.youtube.com/watch?v=BQsv_BkoBCU"]
        , Part "Encapsulamento" ["Visibilidade pública e privada", "Getters, setters e invariantes", "Responsabilidade de cada classe"] []
        , Part "Herança e polimorfismo" ["Herança e sobrescrita de métodos", "Polimorfismo na prática", "Classes abstratas"] ["https://www.youtube.com/watch?v=cmxIBX44Uws"]
        , Part "Interfaces e composição" ["Interfaces como contrato", "Composição em vez de herança", "Quando não usar classes"] ["https://www.youtube.com/watch?v=r1lGZiuys3Y"]
        ]
      )
    , ( "logica-para-computacao"
      , [ Part "Proposições" ["Conectivos e fórmulas", "Tabela-verdade", "Tautologia e contradição", "Equivalências lógicas"] ["https://www.youtube.com/watch?v=_yMyiFxJ10U", "https://www.youtube.com/watch?v=Ln2pvEPVTK0"]
        , Part "Predicados" ["Predicados e variáveis", "Quantificadores universal e existencial", "Negação de quantificadores"] ["https://www.youtube.com/watch?v=StciiySWah4"]
        , Part "Dedução natural" ["Regras de introdução e eliminação", "Prova por contradição", "Correção e completude"] ["https://www.youtube.com/watch?v=NeZvpg2ek4o"]
        , Part "SAT" ["Forma normal conjuntiva", "Problema SAT e NP-completude", "Resolvedores SAT"] ["https://www.youtube.com/watch?v=lG6dcDy66gM"]
        ]
      )
    , ( "teoria-dos-numeros"
      , [ Part "Divisibilidade" ["Algoritmo da divisão", "Máximo divisor comum", "Algoritmo de Euclides estendido"] ["https://www.youtube.com/watch?v=dEq81ItGcKg"]
        , Part "Primos" ["Teorema fundamental da aritmética", "Crivo de Eratóstenes", "Infinitude dos primos"] ["https://www.youtube.com/watch?v=krJI7EC9KqA"]
        , Part "Aritmética modular" ["Congruências e suas propriedades", "Inverso modular", "Exponenciação rápida", "Pequeno teorema de Fermat"] ["https://www.youtube.com/watch?v=Xqwix_DePvA", "https://www.youtube.com/watch?v=aXAMQ8ASEhI"]
        , Part "Criptografia" ["Função phi de Euler", "Chaves do RSA", "Cifrar e decifrar com RSA"] ["https://www.youtube.com/watch?v=MKK0mib7H2w"]
        ]
      )
    , ( "calculo-varias-variaveis"
      , [ Part "Funções" ["Domínio e gráfico", "Curvas de nível"] ["https://www.youtube.com/watch?v=v90QbOma17I"]
        , Part "Derivadas parciais" ["Derivada parcial", "Regra da cadeia com várias variáveis", "Plano tangente"] ["https://www.youtube.com/watch?v=BVLf9XjKC2U", "https://www.youtube.com/watch?v=DOgVKMGQ_Jg"]
        , Part "Gradiente e otimização" ["Derivada direcional e gradiente", "Máximos e mínimos locais", "Multiplicadores de Lagrange"] ["https://www.youtube.com/watch?v=3ktGwOYFwQk", "https://www.youtube.com/watch?v=wRsfMnbxH2A"]
        , Part "Integrais múltiplas" ["Integral dupla", "Teorema de Fubini", "Integral tripla e volume"] ["https://www.youtube.com/watch?v=8mBTfk7s63s"]
        ]
      )
    , ( "otimizacao"
      , [ Part "Modelagem" ["Variáveis de decisão", "Função objetivo e restrições", "Método gráfico"] ["https://www.youtube.com/watch?v=cq5DKvDEBzE", "https://www.youtube.com/watch?v=jG9SNO8aKjk"]
        , Part "Programação linear" ["Método simplex", "Dualidade", "Resolvedores de PL"] ["https://www.youtube.com/watch?v=qf1mAyDv61E"]
        , Part "Programação inteira" ["Variáveis inteiras e binárias", "Relaxação linear", "Branch and bound"] ["https://www.youtube.com/watch?v=FKFdCXNWJis", "https://www.youtube.com/watch?v=SpaYPsKXbEA"]
        , Part "Heurísticas" ["Heurísticas construtivas", "Busca local", "Metaheurísticas"] ["https://www.youtube.com/watch?v=cmlJnxPAuKw"]
        ]
      )
    , ( "algoritmos-em-grafos"
      , [ Part "Buscas" ["Representação por lista de adjacência", "Busca em largura", "Busca em profundidade", "Ordenação topológica"] ["https://www.youtube.com/watch?v=RNJxSV3BmcI", "https://www.youtube.com/watch?v=5ifa_TgUVh0"]
        , Part "Caminhos mínimos" ["Algoritmo de Dijkstra", "Bellman-Ford e pesos negativos", "Floyd-Warshall"] ["https://www.youtube.com/watch?v=ovkITlgyJ2s"]
        , Part "Árvores geradoras" ["Algoritmo de Kruskal", "Algoritmo de Prim", "Union-find"] ["https://www.youtube.com/watch?v=OUAf-RmK59g", "https://www.youtube.com/watch?v=I9cc2NTBs60"]
        , Part "Fluxo" ["Rede de fluxo e capacidade", "Ford-Fulkerson", "Corte mínimo"] ["https://www.youtube.com/watch?v=XjacgrrGZNQ"]
        ]
      )
    , ( "desempenho"
      , [ Part "Medir" ["Medir antes de otimizar", "Benchmark com aquecimento e repetições", "Média, mediana e variação"] ["https://www.youtube.com/watch?v=HtVfT4_7rME"]
        , Part "Profiling" ["Profiler por amostragem e por instrumentação", "cProfile e timeit no Python", "Leitura de flame graph"] ["https://www.youtube.com/watch?v=JZSY64PMybI", "https://www.youtube.com/watch?v=VMpTU15rIZY"]
        , Part "Memória e cache" ["Hierarquia de memória", "Localidade espacial e temporal", "Percorrer matriz por linha ou coluna"] ["https://www.youtube.com/watch?v=7j7A88izk8E"]
        , Part "Otimizar" ["Trocar o algoritmo antes do código", "Cache de resultados", "Menos idas ao disco e à rede"] ["https://www.youtube.com/watch?v=KyqFXVVgvIs"]
        ]
      )
    , ( "seguranca-web"
      , [ Part "Mapa de riscos" ["OWASP Top 10", "Modelagem de ameaças simples", "Nunca confiar na entrada do usuário"] ["https://www.youtube.com/watch?v=n8nI_IsH7rM"]
        , Part "Injeção" ["SQL injection", "Consultas parametrizadas", "Injeção de comandos no sistema"] ["https://www.youtube.com/watch?v=jN8QGOxdhvM"]
        , Part "Navegador" ["XSS e escape de saída", "CSRF e cookies SameSite", "Content Security Policy"] ["https://www.youtube.com/watch?v=2LYPyUk-L0k", "https://www.youtube.com/watch?v=H5mU_TX7THQ"]
        , Part "Contas e sessões" ["Hash de senhas com bcrypt ou Argon2", "Cookies de sessão seguros", "Controle de acesso e IDOR"] ["https://www.youtube.com/watch?v=dJ_ve06Y3ow", "https://www.youtube.com/watch?v=WfFr0vbDUys"]
        ]
      )
    , ( "hacking-etico"
      , [ Part "Ética e CTF" ["Autorização e escopo antes de tudo", "Categorias de CTF", "Divulgação responsável de falhas"] ["https://www.youtube.com/watch?v=lx7qJWwrBKo"]
        , Part "Linha de comando" ["Wargame Bandit do OverTheWire", "Ferramentas file, strings e grep", "Permissões e processos no Linux"] ["https://www.youtube.com/watch?v=ff2Au8BIy_A"]
        , Part "Engenharia reversa" ["Formato de executáveis ELF", "Assembly x86 básico", "Depuração com GDB"] ["https://www.youtube.com/watch?v=IkUfXfnnKH4", "https://www.youtube.com/watch?v=b-oFTSZo-jY"]
        , Part "Exploração" ["Estouro de buffer na pilha", "Canary, NX e ASLR", "Como corrigir o código vulnerável"] ["https://www.youtube.com/watch?v=0kS-EpPOX7c"]
        ]
      )
    , ( "engenharia-de-dados"
      , [ Part "Pipelines" ["ETL e ELT", "Ingestão de APIs e arquivos CSV", "Checagens de qualidade de dados"] ["https://www.youtube.com/watch?v=wyFOVkQaHtI"]
        , Part "Armazenamento" ["Data warehouse e data lake", "Modelo estrela com fatos e dimensões", "Formato colunar Parquet"] ["https://www.youtube.com/watch?v=V07Pk4de-5M", "https://www.youtube.com/watch?v=Osgqqt-VOV0"]
        , Part "Orquestração" ["DAGs no Airflow", "Tarefas idempotentes", "Agendamento e reprocessamento"] ["https://www.youtube.com/watch?v=4DGRqMoyrPk"]
        , Part "Lote e fluxo" ["Processamento em lote com Spark", "Eventos e tópicos no Kafka", "Quando usar lote ou fluxo"] ["https://www.youtube.com/watch?v=4TE6AGQ0IzI", "https://www.youtube.com/watch?v=qOqXz5Qv_-8"]
        ]
      )
    , ( "visualizacao-de-dados"
      , [ Part "Escolher o gráfico" ["Tipos de variáveis e de gráficos", "Codificação por posição, cor e tamanho"] ["https://www.youtube.com/watch?v=4g2rBbexgpU"]
        , Part "Percepção" ["Atributos pré-atentivos", "Paletas acessíveis para daltonismo"] ["https://www.youtube.com/watch?v=rLVyiLUOMGY"]
        , Part "Honestidade" ["Eixo truncado e escala enganosa", "Proporção de áreas e volumes", "Contexto e fonte dos dados"] ["https://www.youtube.com/watch?v=gdVimBJswak"]
        , Part "Contar e publicar" ["Título que diz a conclusão", "Destaque e anotação", "Gráficos com Matplotlib", "Gráficos na web com Chart.js"] ["https://www.youtube.com/watch?v=1pp6Ycpuuyg", "https://www.youtube.com/watch?v=unEdvkCjL8U", "https://www.youtube.com/watch?v=chWW55Y85Rs"]
        ]
      )
    , ( "visao-computacional"
      , [ Part "Pixels" ["Imagem como matriz", "Canais de cor RGB", "Brilho e contraste"] ["https://www.youtube.com/watch?v=T9V_axU6jU8", "https://www.youtube.com/watch?v=xumhbN3bOb8"]
        , Part "Filtros" ["Convolução com kernel", "Desfoque e nitidez", "Detecção de bordas"] ["https://www.youtube.com/watch?v=YVAM_xzVknA"]
        , Part "Redes convolucionais" ["Camadas de convolução", "Pooling", "Classificação de imagens"] ["https://www.youtube.com/watch?v=jYmwMKAXrB8"]
        , Part "Detecção e segmentação" ["Caixas delimitadoras", "Detecção com YOLO", "Segmentação por limiar", "Segmentação semântica"] ["https://www.youtube.com/watch?v=eOrBkDDWpIA", "https://www.youtube.com/watch?v=sH-zuu-RVKo"]
        ]
      )
    , ( "processamento-de-linguagem-natural"
      , [ Part "Texto e tokens" ["Limpeza de texto", "Tokenização", "Stemming e lematização"] ["https://www.youtube.com/watch?v=-TD6g2jffpI", "https://www.youtube.com/watch?v=JfJJIrOhWwQ"]
        , Part "Representação" ["Saco de palavras", "TF-IDF", "Word embeddings", "Similaridade de cosseno"] ["https://www.youtube.com/watch?v=oMT1ohKN238"]
        , Part "Classificação" ["Análise de sentimento", "Treino e teste", "Precisão e revocação"] ["https://www.youtube.com/watch?v=RB3vG8fcDX0"]
        , Part "Tradução e atenção" ["Modelos sequência a sequência", "Mecanismo de atenção", "Transformers"] ["https://www.youtube.com/watch?v=1g2dG8L8Igc", "https://www.youtube.com/watch?v=9pEUkg_VHqg"]
        ]
      )
    , ( "aprendizado-por-reforco"
      , [ Part "Agente e ambiente" ["Estado, ação e recompensa", "Episódios e retorno", "Exploração e aproveitamento"] ["https://www.youtube.com/watch?v=5TIxUEqWc2A", "https://www.youtube.com/watch?v=2uXUK_4_JH4"]
        , Part "MDPs" ["Processo de decisão de Markov", "Fator de desconto", "Equação de Bellman", "Iteração de valor"] ["https://www.youtube.com/watch?v=GiPXPvk3OKc"]
        , Part "Q-learning" ["Tabela Q", "Política epsilon-gulosa", "Taxa de aprendizado"] ["https://www.youtube.com/watch?v=_gszQfBHid0"]
        , Part "Políticas e redes" ["Deep Q-Network", "Gradiente de política"] ["https://www.youtube.com/watch?v=H5cBWL94y3c", "https://www.youtube.com/watch?v=5P7I-xPq8u8"]
        ]
      )
    , ( "modelos-de-linguagem"
      , [ Part "Como funcionam" ["Tokens e janela de contexto", "Previsão da próxima palavra", "Temperatura e amostragem"] ["https://www.youtube.com/watch?v=dqTZCknuctk", "https://www.youtube.com/watch?v=_cLTcLQN88Q"]
        , Part "Prompts" ["Instruções claras", "Exemplos no prompt", "Saída estruturada em JSON"] ["https://www.youtube.com/watch?v=ATp4Q4UD-c8", "https://www.youtube.com/watch?v=abJe_kV1cJU"]
        , Part "RAG" ["Embeddings de documentos", "Busca por similaridade", "Montagem do contexto"] ["https://www.youtube.com/watch?v=CuPKOGdA46Q"]
        , Part "Avaliação e limites" ["Alucinações", "Conjunto de testes", "Custo e privacidade"] []
        ]
      )
    , ( "integracao-continua"
      , [ Part "Fundamentos" ["Integrar pouco e com frequência", "Testes automáticos a cada commit", "Branch principal sempre verde"] ["https://www.youtube.com/watch?v=d_-GPwL7Ckw", "https://www.youtube.com/watch?v=bwO8EZf0gLI"]
        , Part "Pipeline" ["Workflow no GitHub Actions", "Etapas de lint, teste e build", "Cache de dependências"] ["https://www.youtube.com/watch?v=F51HlrEeedw"]
        , Part "Builds reproduzíveis" ["Versões travadas com lockfile", "Containers com Docker", "Artefatos versionados"] ["https://www.youtube.com/watch?v=-pUZBovqRcU"]
        , Part "Entrega" ["Ambientes de homologação e produção", "Deploy canary e blue-green", "Rollback rápido", "Segredos fora do código"] ["https://www.youtube.com/watch?v=nGXZmqovUmg"]
        ]
      )
    , ( "aplicacoes-front-end"
      , [ Part "Componentes" ["JSX", "Props", "Listas e chaves"] ["https://www.youtube.com/watch?v=00nfvN2UTZc", "https://www.youtube.com/watch?v=ZLtBdpwg8tI"]
        , Part "Estado e efeitos" ["useState", "Eventos e formulários", "useEffect e busca de dados"] ["https://www.youtube.com/watch?v=keEUn64Ceig", "https://www.youtube.com/watch?v=L6raE_UfweY"]
        , Part "Rotas" ["Páginas com React Router", "Parâmetros na URL", "Links e navegação"] ["https://www.youtube.com/watch?v=7b42lVMdEjE"]
        , Part "Publicação" ["Build com Vite", "Deploy gratuito"] ["https://www.youtube.com/watch?v=e_92Fz99q18"]
        ]
      )
    , ( "apps-para-celular"
      , [ Part "Primeiros passos" ["Nativo ou multiplataforma", "Ambiente com Expo", "Primeiro app rodando"] ["https://www.youtube.com/watch?v=2xIpIwil3-I", "https://www.youtube.com/watch?v=FULK2o5TRiM"]
        , Part "Telas e layout" ["Componentes de tela", "Navegação entre telas", "Layout com flexbox"] ["https://www.youtube.com/watch?v=J4BVaXkwmM8", "https://www.youtube.com/watch?v=WKz8SpPxZKk"]
        , Part "Testes no aparelho" ["Teste no celular real", "Geração do APK"] ["https://www.youtube.com/watch?v=9yhYKiq8RW4"]
        , Part "Publicação" ["Ícone e nome do app", "Conta na Google Play", "Envio para revisão"] ["https://www.youtube.com/watch?v=9wNp4CUJAGk"]
        ]
      )
    , ( "rust"
      , [ Part "Primeiros passos" ["Cargo e projeto novo", "Variáveis imutáveis e mut", "Structs e enums", "Match e padrões"] ["https://www.youtube.com/watch?v=FCuL3BrVdds"]
        , Part "Posse" ["Regras de ownership", "Move e Copy", "Referências e empréstimo", "Slices"] ["https://www.youtube.com/watch?v=0gmJARCCPO8"]
        , Part "Tempos de vida" ["Anotações de lifetime", "Referências pendentes", "Elisão de lifetimes"] ["https://www.youtube.com/watch?v=fOkW1sl8-zs"]
        , Part "Erros e traits" ["Option e Result", "Operador ?", "Traits e generics"] ["https://www.youtube.com/watch?v=IgOrxvzHmGE", "https://www.youtube.com/watch?v=1DJVTUTz9JM"]
        ]
      )
    , ( "programacao-logica"
      , [ Part "Fatos e regras" ["Fatos, regras e consultas", "Variáveis lógicas", "Instalar o SWI-Prolog"] ["https://www.youtube.com/watch?v=kX0UKwoD-cM", "https://www.youtube.com/watch?v=Qn1KKsaPD80"]
        , Part "Unificação" ["Unificação de termos", "Busca com retrocesso", "Árvore de prova"] ["https://www.youtube.com/watch?v=aY_a61HUJhg"]
        , Part "Recursão e listas" ["Predicados recursivos", "Cabeça e cauda de lista", "Append e member"] ["https://www.youtube.com/watch?v=wXUOCDTWR9A", "https://www.youtube.com/watch?v=1KfhlylEcLI"]
        , Part "Controle" ["Corte (!)", "Negação por falha", "Ordem das cláusulas"] ["https://www.youtube.com/watch?v=IjrSlcYZZqU"]
        ]
      )
    , ( "computacao-quantica"
      , [ Part "Qubits" ["Superposição", "Esfera de Bloch", "Medição e probabilidade"] ["https://www.youtube.com/watch?v=SUTKLyJ-5bo", "https://www.youtube.com/watch?v=n1wQxA68Cws"]
        , Part "Portas e emaranhamento" ["Portas de Pauli e Hadamard", "Porta CNOT", "Estados de Bell", "Teletransporte quântico"] ["https://www.youtube.com/watch?v=1nBTY_f-KAA"]
        , Part "Primeiros algoritmos" ["Oráculo quântico", "Algoritmo de Deutsch", "Busca de Grover"] ["https://www.youtube.com/watch?v=Sb5WRs8XUuU", "https://www.youtube.com/watch?v=RQWpF2Gb-gU"]
        , Part "Shor" ["Achar o período de uma função", "Transformada quântica de Fourier", "Ameaça ao RSA"] ["https://www.youtube.com/watch?v=jA2FxG95iU8"]
        ]
      )
    , ( "codigo-aberto"
      , [ Part "Achar projeto" ["README e CONTRIBUTING", "Issues good first issue", "Comunicação na issue"] ["https://www.youtube.com/watch?v=TZN8aYmbLdA"]
        , Part "Fork e PR" ["Fork e clone", "Branch por mudança", "Abrir pull request", "Sincronizar com o upstream"] ["https://www.youtube.com/watch?v=n_GEGPuNNRA", "https://www.youtube.com/watch?v=cdL_F3FiSWI"]
        , Part "Revisão" ["Responder comentários de revisão", "Revisar código de outra pessoa", "Mensagens de commit claras"] ["https://www.youtube.com/watch?v=_7W9pqWPyfc"]
        , Part "Licenças" ["MIT e Apache", "GPL e copyleft", "Escolher licença para seu projeto"] ["https://www.youtube.com/watch?v=fPfzp6ov2bQ"]
        ]
      )
    , ( "carreira-e-entrevistas"
      , [ Part "Portfólio" ["GitHub com README de perfil", "Site grátis no GitHub Pages", "Projetos que resolvem problemas reais"] ["https://www.youtube.com/watch?v=q3vsAtijvgA"]
        , Part "Currículo e LinkedIn" ["Currículo de uma página", "Perfil do LinkedIn", "Descrever projetos com resultados"] ["https://www.youtube.com/watch?v=Gx1H330JOgQ", "https://www.youtube.com/watch?v=1VArcBQGTZw"]
        , Part "Estágio" ["Onde achar vagas de estágio", "Programas de estágio e bolsas", "Contato com recrutadores"] ["https://www.youtube.com/watch?v=_OULi2CrSh4"]
        , Part "Entrevistas" ["Treino no LeetCode e Beecrowd", "Pensar em voz alta", "Perguntas comportamentais", "Entrevista simulada com colegas"] ["https://www.youtube.com/watch?v=koD6CbitGrY", "https://www.youtube.com/watch?v=9qo7Gu1mfvM"]
        ]
      )
    , ( "iniciacao-cientifica"
      , [ Part "Ler artigos" ["Bolsa PIBIC e orientador", "Busca no Google Acadêmico", "Leitura em três passadas", "Fichamento de leitura"] ["https://www.youtube.com/watch?v=2j33N2u3NAA", "https://www.youtube.com/watch?v=AX7nQt-eLZY", "https://www.youtube.com/watch?v=B8bw8gWvOGM"]
        , Part "Pergunta e método" ["Pergunta de pesquisa testável", "Hipótese e variáveis", "Experimento reproduzível"] ["https://www.youtube.com/watch?v=hCg8qfqXQOM"]
        , Part "LaTeX" ["Documento no Overleaf", "Seções, figuras e tabelas", "Equações", "Referências com BibTeX"] ["https://www.youtube.com/watch?v=Y1vdXYttLSA"]
        , Part "Apresentar" ["Slides de apresentação", "Pôster para evento", "Resumo para congresso"] ["https://www.youtube.com/watch?v=QgZc-zmKAzY"]
        ]
      )
    ]
