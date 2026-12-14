module Lainbit.Enem
  ( enem
  ) where

import Lainbit.Roadmap (Resource (..), Topic (..), Track (..))

enem :: [Topic]
enem =
  concat [writing, portuguese, schoolMath, physics, chemistry, biology, history, geography, society]

writing :: [Topic]
writing =
  [ Topic
      { slug = "redacao-dissertacao"
      , title = "Dissertação argumentativa"
      , track = Writing
      , prereqs = []
      , summary = "Tese, dois argumentos e uma conclusão que fecha a ideia."
      , goals =
          [ "Escrever uma tese que responde ao tema em uma frase"
          , "Montar um parágrafo com tópico frasal, explicação e exemplo"
          , "Explicar o que cada uma das cinco competências avalia"
          ]
      , resources =
          [ Resource "Dissertação (Brasil Escola)" "https://brasilescola.uol.com.br/redacao/dissertacao.htm"
          , Resource
              "Provas e gabaritos (Inep)"
              "https://www.gov.br/inep/pt-br/areas-de-atuacao/avaliacao-e-exames-educacionais/enem/provas-e-gabaritos"
          ]
      , project = "Pegue um tema de prova antiga e escreva só a introdução, em três versões."
      }
  , Topic
      { slug = "redacao-coesao"
      , title = "Coesão e conectivos"
      , track = Writing
      , prereqs = ["redacao-dissertacao"]
      , summary = "As palavras que costuram uma ideia na outra."
      , goals =
          [ "Escolher o conectivo certo para causa, contraste e conclusão"
          , "Retomar uma ideia sem repetir a mesma palavra"
          , "Ligar um parágrafo ao seguinte"
          ]
      , resources = []
      , project = "Reescreva um parágrafo seu trocando todas as repetições e conectivos."
      }
  , Topic
      { slug = "redacao-repertorio"
      , title = "Repertório sociocultural"
      , track = Writing
      , prereqs = ["redacao-dissertacao"]
      , summary = "Livros, filmes, leis e fatos que sustentam o argumento."
      , goals =
          [ "Ligar um repertório ao argumento sem forçar"
          , "Citar uma lei, um livro e um fato histórico para o mesmo tema"
          , "Evitar citações prontas que servem para qualquer tema"
          ]
      , resources =
          [ Resource
              "Repertório sociocultural (Brasil Escola)"
              "https://brasilescola.uol.com.br/redacao/repertorio-sociocultural.htm"
          ]
      , project = "Monte um cartão para cada repertório que você já domina e revise toda semana."
      }
  , Topic
      { slug = "redacao-intervencao"
      , title = "Proposta de intervenção"
      , track = Writing
      , prereqs = ["redacao-dissertacao"]
      , summary = "Os cinco elementos que a quinta competência pede."
      , goals =
          [ "Escrever agente, ação, meio, finalidade e detalhamento"
          , "Propor uma solução ligada ao problema que você discutiu"
          , "Respeitar os direitos humanos na proposta"
          ]
      , resources = [Resource "Redação (Brasil Escola)" "https://brasilescola.uol.com.br/redacao"]
      , project = "Escreva propostas para cinco temas antigos, com os cinco elementos em cada uma."
      }
  , Topic
      { slug = "redacao-completa"
      , title = "Redação completa no tempo"
      , track = Writing
      , prereqs = ["redacao-repertorio", "redacao-intervencao"]
      , summary = "Do tema à folha final, com o relógio correndo."
      , goals =
          [ "Planejar o texto em dez minutos antes de escrever"
          , "Fechar uma redação de até 30 linhas em uma hora"
          , "Corrigir o próprio texto pelas cinco competências"
          ]
      , resources =
          [ Resource
              "Provas e gabaritos (Inep)"
              "https://www.gov.br/inep/pt-br/areas-de-atuacao/avaliacao-e-exames-educacionais/enem/provas-e-gabaritos"
          ]
      , project = "Escreva uma redação por semana durante um mês e compare a primeira com a última."
      }
  ]

portuguese :: [Topic]
portuguese =
  [ Topic
      { slug = "interpretacao-textos"
      , title = "Interpretação de textos"
      , track = Portuguese
      , prereqs = []
      , summary = "A habilidade que aparece na prova inteira."
      , goals =
          [ "Separar o que o texto diz do que você acha"
          , "Reconhecer ironia, crítica e intenção do autor"
          , "Ler charges, tirinhas e campanhas como texto"
          ]
      , resources =
          [ Resource "Gramática e texto (Brasil Escola)" "https://brasilescola.uol.com.br/gramatica"
          , Resource
              "Provas e gabaritos (Inep)"
              "https://www.gov.br/inep/pt-br/areas-de-atuacao/avaliacao-e-exames-educacionais/enem/provas-e-gabaritos"
          ]
      , project = "Resolva 20 questões antigas e anote por que cada alternativa errada está errada."
      }
  , Topic
      { slug = "gramatica"
      , title = "Gramática"
      , track = Portuguese
      , prereqs = ["interpretacao-textos"]
      , summary = "As regras que mudam o sentido da frase e tiram pontos da redação."
      , goals =
          [ "Explicar o que muda no sentido quando a vírgula muda de lugar"
          , "Achar e corrigir cinco desvios em um texto seu"
          ]
      , resources = []
      , project = "Pegue uma redação sua e marque cada vírgula com o motivo de ela estar ali."
      }
  , Topic
      { slug = "generos-textuais"
      , title = "Gêneros textuais e digitais"
      , track = Portuguese
      , prereqs = ["interpretacao-textos"]
      , summary = "Notícia, crônica, charge, meme: cada texto tem um jeito e um objetivo."
      , goals =
          [ "Reconhecer o gênero pela forma e pela intenção"
          , "Ler charge, tirinha e propaganda juntando imagem e texto"
          , "Explicar como a internet muda a forma de escrever"
          ]
      , resources = []
      , project = "Junte cinco textos do seu dia e escreva o gênero e o objetivo de cada um."
      }
  , Topic
      { slug = "funcoes-figuras"
      , title = "Funções e figuras de linguagem"
      , track = Portuguese
      , prereqs = ["interpretacao-textos"]
      , summary = "O que o texto quer fazer com você e os recursos que ele usa."
      , goals =
          [ "Identificar as seis funções da linguagem"
          , "Reconhecer metáfora, ironia, hipérbole e metonímia"
          , "Explicar o efeito de uma figura dentro do texto"
          ]
      , resources = []
      , project = "Ache uma figura de linguagem em três músicas que você gosta."
      }
  , Topic
      { slug = "variacao-linguistica"
      , title = "Variação linguística e gramática"
      , track = Portuguese
      , prereqs = ["interpretacao-textos"]
      , summary = "A língua muda com o lugar, o tempo e a situação."
      , goals =
          [ "Diferenciar variação regional, social e histórica"
          , "Explicar o efeito de sentido de um conectivo"
          , "Reconhecer as funções da linguagem"
          ]
      , resources =
          [ Resource
              "Variações linguísticas (Brasil Escola)"
              "https://brasilescola.uol.com.br/gramatica/variacoes-linguisticas.htm"
          ]
      , project = "Reescreva a mesma mensagem para um amigo, um professor e um jornal."
      }
  , Topic
      { slug = "literatura-brasileira"
      , title = "Literatura brasileira"
      , track = Portuguese
      , prereqs = ["interpretacao-textos"]
      , summary = "Do Barroco ao Modernismo, lendo os textos."
      , goals =
          [ "Colocar as escolas literárias na linha do tempo"
          , "Reconhecer o Modernismo por um trecho"
          , "Relacionar uma obra com a época em que foi escrita"
          ]
      , resources =
          [ Resource "Modernismo (Brasil Escola)" "https://brasilescola.uol.com.br/literatura/modernismo.htm"
          , Resource "Literatura (Brasil Escola)" "https://brasilescola.uol.com.br/literatura"
          ]
      , project = "Faça uma página para cada escola, com um trecho e o que ele mostra da época."
      }
  , Topic
      { slug = "artes-vanguardas"
      , title = "Artes e vanguardas"
      , track = Portuguese
      , prereqs = ["literatura-brasileira"]
      , summary = "Pintura, música, teatro e o que cada época quis dizer."
      , goals =
          [ "Reconhecer cubismo, surrealismo, dadaísmo e expressionismo"
          , "Explicar a Semana de Arte Moderna de 1922"
          , "Ligar uma obra ao momento em que foi feita"
          ]
      , resources = []
      , project = "Escolha uma obra e descreva o que vê, quando foi feita e o que ela critica."
      }
  , Topic
      { slug = "praticas-corporais"
      , title = "Corpo, esporte e dança"
      , track = Portuguese
      , prereqs = []
      , summary = "A parte de Educação Física da prova: corpo, saúde e cultura."
      , goals =
          [ "Explicar a dança, a luta e o jogo como cultura"
          , "Discutir padrões de beleza e saúde"
          , "Diferenciar esporte, jogo e exercício físico"
          ]
      , resources = []
      , project = "Escreva sobre uma dança, luta ou brincadeira da sua região e de onde ela veio."
      }
  , Topic
      { slug = "lingua-estrangeira"
      , title = "Inglês para a prova"
      , track = Portuguese
      , prereqs = ["interpretacao-textos"]
      , summary = "Ler o suficiente para achar a resposta."
      , goals =
          [ "Usar cognatos e contexto para entender um texto"
          , "Ler a pergunta antes do texto"
          , "Reconhecer falsos cognatos comuns"
          ]
      , resources = [Resource "Inglês (Brasil Escola)" "https://brasilescola.uol.com.br/ingles"]
      , project = "Leia uma notícia curta em inglês por dia e faça cartões com cinco palavras novas."
      }
  ]

schoolMath :: [Topic]
schoolMath =
  [ Topic
      { slug = "matematica-basica"
      , title = "Matemática básica"
      , track = SchoolMath
      , prereqs = []
      , summary = "Contas, frações, potências e equações sem medo."
      , goals =
          [ "Fazer conta com fração, decimal e potência"
          , "Resolver uma equação do primeiro grau"
          , "Converter unidades de medida"
          ]
      , resources = []
      , project = "Refaça dez contas da sua última prova sem calculadora e anote onde travou."
      }
  , Topic
      { slug = "razao-porcentagem"
      , title = "Razão, proporção e porcentagem"
      , track = SchoolMath
      , prereqs = ["matematica-basica"]
      , summary = "A base de boa parte da prova de matemática."
      , goals =
          [ "Resolver regra de três direta e inversa"
          , "Calcular aumentos e descontos seguidos"
          , "Trabalhar com escala e unidades de medida"
          ]
      , resources =
          [ Resource "Porcentagem (Brasil Escola)" "https://brasilescola.uol.com.br/matematica/porcentagem.htm"
          , Resource
              "Regra de três (Brasil Escola)"
              "https://brasilescola.uol.com.br/matematica/regra-tres-simples.htm"
          ]
      , project = "Compare o preço por quilo de dez produtos do mercado."
      }
  , Topic
      { slug = "funcoes-graficos"
      , title = "Funções e gráficos"
      , track = SchoolMath
      , prereqs = ["razao-porcentagem"]
      , summary = "Primeiro grau, segundo grau, exponencial e logaritmo."
      , goals =
          [ "Montar uma função a partir de um texto"
          , "Achar o máximo ou mínimo de uma parábola"
          , "Ler crescimento e variação em um gráfico"
          ]
      , resources =
          [Resource "Funções (Brasil Escola)" "https://brasilescola.uol.com.br/matematica/funcoes.htm"]
      , project = "Modele a conta de luz ou o plano do celular como função e desenhe o gráfico."
      }
  , Topic
      { slug = "exponencial-logaritmo"
      , title = "Exponencial e logaritmo"
      , track = SchoolMath
      , prereqs = ["funcoes-graficos"]
      , summary = "Crescimento rápido, juros, terremotos e bactérias."
      , goals =
          [ "Reconhecer crescimento exponencial em um gráfico"
          , "Usar as propriedades do logaritmo"
          , "Resolver um problema de juros compostos"
          ]
      , resources = []
      , project = "Calcule em quanto tempo uma dívida dobra com juros de 10% ao mês."
      }
  , Topic
      { slug = "sequencias"
      , title = "Sequências e progressões"
      , track = SchoolMath
      , prereqs = ["funcoes-graficos"]
      , summary = "Padrões que somam ou multiplicam: PA e PG."
      , goals =
          [ "Achar o termo geral de uma PA"
          , "Achar o termo geral de uma PG"
          , "Somar os termos de uma progressão"
          ]
      , resources = []
      , project = "Monte um plano de guardar dinheiro em PA e outro em PG e compare."
      }
  , Topic
      { slug = "geometria"
      , title = "Geometria plana"
      , track = SchoolMath
      , prereqs = ["razao-porcentagem"]
      , summary = "Áreas, ângulos, triângulos e escalas."
      , goals =
          [ "Calcular a área de figuras compostas"
          , "Usar semelhança de triângulos e Tales"
          , "Aplicar Pitágoras em um problema real"
          ]
      , resources =
          [ Resource
              "Geometria plana (Brasil Escola)"
              "https://brasilescola.uol.com.br/matematica/geometria-plana.htm"
          ]
      , project = "Meça um cômodo, desenhe em escala e calcule a área do piso."
      }
  , Topic
      { slug = "geometria-espacial"
      , title = "Geometria espacial"
      , track = SchoolMath
      , prereqs = ["geometria"]
      , summary = "Caixas, cilindros, cones e o volume que cabe neles."
      , goals =
          [ "Calcular o volume de prismas e cilindros"
          , "Comparar cone, pirâmide e esfera"
          , "Imaginar a planificação e a projeção de um sólido"
          ]
      , resources = []
      , project = "Meça uma lata e confira se o volume bate com o rótulo."
      }
  , Topic
      { slug = "trigonometria"
      , title = "Trigonometria"
      , track = SchoolMath
      , prereqs = ["geometria"]
      , summary = "Seno, cosseno e tangente para medir o que não dá para alcançar."
      , goals =
          [ "Usar seno, cosseno e tangente no triângulo retângulo"
          , "Ler o ciclo trigonométrico"
          , "Interpretar uma função que se repete"
          ]
      , resources = []
      , project = "Meça a altura de um poste usando a sombra e um ângulo."
      }
  , Topic
      { slug = "matrizes-sistemas"
      , title = "Matrizes e sistemas"
      , track = SchoolMath
      , prereqs = ["funcoes-graficos"]
      , summary = "Tabelas de números que resolvem várias equações de uma vez."
      , goals =
          [ "Montar o sistema de um problema com três incógnitas"
          , "Dizer se um sistema tem uma, nenhuma ou infinitas soluções"
          ]
      , resources = []
      , project = "Descubra o preço de três lanches usando só o total de três pedidos diferentes."
      }
  , Topic
      { slug = "polinomios-complexos"
      , title = "Polinômios e números complexos"
      , track = SchoolMath
      , prereqs = ["matrizes-sistemas", "trigonometria"]
      , summary = "Cai na Fuvest e na Unicamp. No ENEM quase não aparece."
      , goals =
          [ "Achar todas as raízes de um polinômio conhecendo uma"
          , "Desenhar um número complexo no plano"
          ]
      , resources = []
      , project = "Escolha três raízes, monte o polinômio e peça para alguém achar as raízes de volta."
      }
  , Topic
      { slug = "geometria-analitica"
      , title = "Geometria analítica"
      , track = SchoolMath
      , prereqs = ["funcoes-graficos", "geometria"]
      , summary = "Retas e circunferências dentro do plano cartesiano."
      , goals =
          [ "Achar a distância entre dois pontos"
          , "Escrever a equação de uma reta"
          , "Reconhecer a equação da circunferência"
          ]
      , resources = []
      , project = "Desenhe um mapa do seu bairro no plano e calcule duas distâncias."
      }
  , Topic
      { slug = "estatistica-probabilidade"
      , title = "Estatística"
      , track = SchoolMath
      , prereqs = ["razao-porcentagem"]
      , summary = "Média, moda, mediana e gráficos que aparecem todo ano."
      , goals =
          [ "Calcular média, moda e mediana"
          , "Ler gráficos e tabelas sem cair em pegadinha"
          , "Explicar o que o desvio padrão mede"
          ]
      , resources =
          [ Resource
              "Probabilidade (Brasil Escola)"
              "https://brasilescola.uol.com.br/matematica/probabilidade.htm"
          ]
      , project = "Anote seu tempo de estudo por sete dias e calcule média e mediana."
      }
  , Topic
      { slug = "contagem-probabilidade"
      , title = "Contagem e probabilidade"
      , track = SchoolMath
      , prereqs = ["matematica-basica"]
      , summary = "De quantos jeitos pode dar certo e qual a chance."
      , goals =
          [ "Usar o princípio multiplicativo"
          , "Diferenciar arranjo, permutação e combinação"
          , "Calcular a probabilidade de eventos juntos"
          ]
      , resources = []
      , project = "Calcule a chance de acertar três questões seguidas no chute."
      }
  ]

physics :: [Topic]
physics =
  [ Topic
      { slug = "mecanica"
      , title = "Movimento"
      , track = Physics
      , prereqs = ["razao-porcentagem"]
      , summary = "Velocidade, aceleração e os gráficos que contam a viagem."
      , goals =
          [ "Calcular velocidade média em um trajeto real"
          , "Ler gráficos de posição e de velocidade"
          , "Diferenciar movimento uniforme e acelerado"
          ]
      , resources =
          [Resource "Mecânica (Brasil Escola)" "https://brasilescola.uol.com.br/fisica/mecanica.htm"]
      , project = "Cronometre uma caminhada e faça o gráfico da posição."
      }
  , Topic
      { slug = "leis-newton"
      , title = "Leis de Newton"
      , track = Physics
      , prereqs = ["mecanica"]
      , summary = "Por que as coisas andam, param e empurram de volta."
      , goals =
          [ "Explicar as três leis com exemplos do ônibus"
          , "Desenhar as forças que agem em um corpo"
          , "Calcular a aceleração com atrito"
          ]
      , resources = []
      , project = "Desenhe as forças em uma geladeira sendo empurrada."
      }
  , Topic
      { slug = "energia-trabalho"
      , title = "Energia e potência"
      , track = Physics
      , prereqs = ["leis-newton"]
      , summary = "A energia muda de forma, mas a conta sempre fecha."
      , goals =
          [ "Calcular energia cinética e potencial"
          , "Usar a conservação de energia em um problema"
          , "Diferenciar energia, trabalho e potência"
          ]
      , resources = []
      , project = "Calcule a energia que você gasta para subir a escada de casa."
      }
  , Topic
      { slug = "impulso-colisoes"
      , title = "Impulso e colisões"
      , track = Physics
      , prereqs = ["energia-trabalho"]
      , summary = "O que muda quando dois corpos se chocam."
      , goals =
          [ "Explicar por que o airbag protege"
          , "Comparar uma batida elástica e uma inelástica"
          ]
      , resources = []
      , project = "Filme duas bolinhas batendo e compare as velocidades antes e depois."
      }
  , Topic
      { slug = "equilibrio-corpos"
      , title = "Equilíbrio e alavancas"
      , track = Physics
      , prereqs = ["leis-newton"]
      , summary = "Quando as forças e os giros se anulam."
      , goals =
          [ "Achar onde apoiar uma barra para ela não girar"
          , "Reconhecer alavancas em objetos de casa"
          ]
      , resources = []
      , project = "Equilibre uma régua com moedas e confira a conta do torque."
      }
  , Topic
      { slug = "hidrostatica"
      , title = "Pressão e empuxo"
      , track = Physics
      , prereqs = ["leis-newton"]
      , summary = "Por que o navio boia e a caixa d'água fica no alto."
      , goals =
          [ "Calcular a pressão da água pela profundidade"
          , "Explicar o elevador hidráulico com Pascal"
          , "Prever se um objeto boia ou afunda"
          ]
      , resources = []
      , project = "Teste cinco objetos na água e explique o resultado com densidade."
      }
  , Topic
      { slug = "gravitacao"
      , title = "Gravitação"
      , track = Physics
      , prereqs = ["leis-newton"]
      , summary = "Planetas, satélites e marés."
      , goals =
          [ "Explicar as três leis de Kepler"
          , "Relacionar distância e força da gravidade"
          , "Explicar por que os astronautas flutuam"
          ]
      , resources = []
      , project = "Observe a Lua por uma semana e anote a fase e o horário."
      }
  , Topic
      { slug = "termologia"
      , title = "Calor e temperatura"
      , track = Physics
      , prereqs = ["mecanica"]
      , summary = "Trocas de calor, dilatação e máquinas térmicas."
      , goals =
          [ "Diferenciar calor de temperatura"
          , "Calcular trocas de calor com calor específico"
          , "Explicar condução, convecção e radiação"
          ]
      , resources =
          [Resource "Termologia (Brasil Escola)" "https://brasilescola.uol.com.br/fisica/termologia.htm"]
      , project = "Compare o esfriamento da água em três recipientes e explique a diferença."
      }
  , Topic
      { slug = "gases-maquinas"
      , title = "Gases e máquinas térmicas"
      , track = Physics
      , prereqs = ["termologia"]
      , summary = "Como o calor vira movimento, e por que nunca vira todo."
      , goals =
          [ "Ler um gráfico de pressão por volume"
          , "Explicar por que nenhum motor aproveita todo o calor"
          ]
      , resources = []
      , project = "Explique com um desenho como funciona a geladeira da sua casa."
      }
  , Topic
      { slug = "eletricidade"
      , title = "Eletricidade"
      , track = Physics
      , prereqs = ["energia-trabalho"]
      , summary = "Circuitos, potência e a conta de luz."
      , goals =
          [ "Aplicar a lei de Ohm em circuitos simples"
          , "Calcular o consumo em kWh de um aparelho"
          , "Comparar associação em série e em paralelo"
          ]
      , resources =
          [Resource "Eletricidade (Brasil Escola)" "https://brasilescola.uol.com.br/fisica/eletricidade.htm"]
      , project = "Calcule o custo mensal de cada aparelho da sua casa."
      }
  , Topic
      { slug = "magnetismo"
      , title = "Magnetismo"
      , track = Physics
      , prereqs = ["eletricidade"]
      , summary = "Ímãs, motores e de onde vem a energia da tomada."
      , goals =
          [ "Desenhar o campo de um ímã"
          , "Explicar como a corrente cria campo magnético"
          , "Explicar como funciona um gerador"
          ]
      , resources = []
      , project = "Monte um eletroímã com prego, fio e pilha."
      }
  , Topic
      { slug = "ondas-optica"
      , title = "Ondas e som"
      , track = Physics
      , prereqs = ["mecanica"]
      , summary = "Som, rádio, micro-ondas e tudo que vibra."
      , goals =
          [ "Relacionar velocidade, frequência e comprimento de onda"
          , "Diferenciar altura, intensidade e timbre"
          , "Explicar eco, ressonância e efeito Doppler"
          ]
      , resources =
          [ Resource "Ondas (Brasil Escola)" "https://brasilescola.uol.com.br/fisica/ondas.htm"
          , Resource "Óptica (Brasil Escola)" "https://brasilescola.uol.com.br/fisica/optica.htm"
          ]
      , project = "Grave dois sons e compare qual é mais agudo e qual é mais forte."
      }
  , Topic
      { slug = "optica"
      , title = "Luz, espelhos e lentes"
      , track = Physics
      , prereqs = ["ondas-optica"]
      , summary = "Como a imagem se forma no espelho, na câmera e no olho."
      , goals =
          [ "Desenhar a reflexão e a refração da luz"
          , "Prever a imagem em espelhos e lentes"
          , "Explicar miopia e hipermetropia"
          ]
      , resources = []
      , project = "Use uma colher como espelho e explique as duas imagens."
      }
  , Topic
      { slug = "fisica-moderna"
      , title = "Física moderna"
      , track = Physics
      , prereqs = ["optica", "eletricidade"]
      , summary = "Luz em pacotes e tempo que estica. Pesa mais na Fuvest do que no ENEM."
      , goals =
          [ "Explicar o efeito fotoelétrico com um painel solar"
          , "Contar por que o GPS precisa corrigir o relógio"
          ]
      , resources = []
      , project = "Escreva um parágrafo explicando a relatividade do tempo para alguém de 12 anos."
      }
  ]

chemistry :: [Topic]
chemistry =
  [ Topic
      { slug = "misturas"
      , title = "Matéria e misturas"
      , track = Chemistry
      , prereqs = []
      , summary = "Do que as coisas são feitas e como separar tudo."
      , goals =
          [ "Diferenciar substância pura e mistura"
          , "Escolher o método certo para separar uma mistura"
          , "Ler um gráfico de mudança de estado"
          ]
      , resources = []
      , project = "Separe areia, sal e água com o que tiver na cozinha."
      }
  , Topic
      { slug = "atomos-ligacoes"
      , title = "Átomos e ligações"
      , track = Chemistry
      , prereqs = []
      , summary = "Da tabela periódica às moléculas."
      , goals =
          [ "Prever o tipo de ligação pela posição na tabela"
          , "Explicar polaridade e solubilidade"
          , "Relacionar forças intermoleculares e ponto de ebulição"
          ]
      , resources =
          [ Resource
              "Ligações químicas (Brasil Escola)"
              "https://brasilescola.uol.com.br/quimica/ligacoes-quimicas.htm"
          ]
      , project = "Explique com polaridade por que o sabão limpa gordura."
      }
  , Topic
      { slug = "acidos-bases"
      , title = "Ácidos, bases, sais e óxidos"
      , track = Chemistry
      , prereqs = ["atomos-ligacoes"]
      , summary = "Do limão ao sabão, passando pela chuva ácida."
      , goals =
          [ "Reconhecer cada função pela fórmula"
          , "Escrever uma reação de neutralização"
          , "Explicar como um óxido vira chuva ácida"
          ]
      , resources = []
      , project = "Faça um indicador com repolho roxo e teste cinco produtos de casa."
      }
  , Topic
      { slug = "estequiometria"
      , title = "Estequiometria"
      , track = Chemistry
      , prereqs = ["atomos-ligacoes", "razao-porcentagem"]
      , summary = "A regra de três das reações."
      , goals =
          [ "Balancear uma equação"
          , "Converter entre massa, mol e número de moléculas"
          , "Considerar rendimento e pureza"
          ]
      , resources =
          [ Resource
              "Estequiometria (Brasil Escola)"
              "https://brasilescola.uol.com.br/quimica/estequiometria.htm"
          ]
      , project = "Calcule quanto de CO₂ um litro de etanol libera ao queimar."
      }
  , Topic
      { slug = "solucoes-equilibrio"
      , title = "Soluções e concentração"
      , track = Chemistry
      , prereqs = ["estequiometria"]
      , summary = "Quanto tem de cada coisa dentro da água."
      , goals =
          [ "Calcular concentração em g/L e mol/L"
          , "Resolver um problema de diluição"
          , "Ler uma curva de solubilidade"
          ]
      , resources =
          [ Resource "Soluções (Brasil Escola)" "https://brasilescola.uol.com.br/quimica/solucoes.htm"
          , Resource
              "Equilíbrio químico (Brasil Escola)"
              "https://brasilescola.uol.com.br/quimica/equilibrio-quimico.htm"
          ]
      , project = "Leia o rótulo do soro fisiológico e calcule o sal em um litro."
      }
  , Topic
      { slug = "termoquimica"
      , title = "Termoquímica"
      , track = Chemistry
      , prereqs = ["estequiometria"]
      , summary = "Reações que esquentam e que esfriam."
      , goals =
          [ "Diferenciar reação exotérmica e endotérmica"
          , "Calcular o calor de uma reação"
          , "Usar a lei de Hess"
          ]
      , resources = []
      , project = "Compare a energia de três combustíveis por litro e por real."
      }
  , Topic
      { slug = "cinetica-equilibrio"
      , title = "Velocidade, equilíbrio e pH"
      , track = Chemistry
      , prereqs = ["solucoes-equilibrio"]
      , summary = "Por que a comida estraga devagar na geladeira."
      , goals =
          [ "Explicar o que acelera uma reação"
          , "Prever para onde o equilíbrio se desloca"
          , "Calcular e interpretar o pH"
          ]
      , resources = []
      , project = "Dissolva um antiácido em água fria e quente e cronometre."
      }
  , Topic
      { slug = "eletroquimica"
      , title = "Pilhas e eletrólise"
      , track = Chemistry
      , prereqs = ["acidos-bases"]
      , summary = "Trocar elétrons para gerar energia ou separar metais."
      , goals =
          [ "Dizer quem oxida e quem reduz"
          , "Explicar como a pilha gera corrente"
          , "Diferenciar pilha e eletrólise"
          ]
      , resources = []
      , project = "Monte uma pilha de limão e explique cada parte."
      }
  , Topic
      { slug = "radioatividade"
      , title = "Radioatividade"
      , track = Chemistry
      , prereqs = ["atomos-ligacoes"]
      , summary = "Núcleos que mudam: usina, exame médico e idade de fóssil."
      , goals =
          [ "Diferenciar radiação alfa, beta e gama"
          , "Usar a meia-vida em um problema"
          , "Comparar fissão e fusão nuclear"
          ]
      , resources = []
      , project = "Pesquise o acidente de Goiânia e explique o que aconteceu com o césio."
      }
  , Topic
      { slug = "quimica-organica"
      , title = "Química orgânica"
      , track = Chemistry
      , prereqs = ["atomos-ligacoes"]
      , summary = "Cadeias de carbono, combustíveis e remédios."
      , goals =
          [ "Reconhecer as principais funções orgânicas"
          , "Identificar isomeria em uma estrutura"
          , "Comparar combustíveis fósseis e renováveis"
          ]
      , resources =
          [ Resource
              "Química orgânica (Brasil Escola)"
              "https://brasilescola.uol.com.br/quimica/quimica-organica.htm"
          ]
      , project = "Escolha três rótulos e encontre as funções orgânicas dos ingredientes."
      }
  , Topic
      { slug = "quimica-ambiental"
      , title = "Química e meio ambiente"
      , track = Chemistry
      , prereqs = ["acidos-bases"]
      , summary = "Combustíveis, tratamento de água, lixo e ar."
      , goals =
          [ "Explicar efeito estufa, chuva ácida e camada de ozônio"
          , "Descrever as etapas do tratamento da água"
          , "Comparar combustível fóssil e biocombustível"
          ]
      , resources = []
      , project = "Descubra de onde vem a água da sua casa e como ela é tratada."
      }
  ]

biology :: [Topic]
biology =
  [ Topic
      { slug = "celulas"
      , title = "Células e metabolismo"
      , track = Biology
      , prereqs = []
      , summary = "A menor unidade viva e como ela obtém energia."
      , goals =
          [ "Diferenciar célula procarionte e eucarionte"
          , "Explicar respiração celular e fotossíntese"
          , "Dizer o papel das principais organelas"
          ]
      , resources =
          [Resource "Célula (Brasil Escola)" "https://brasilescola.uol.com.br/biologia/celula.htm"]
      , project = "Desenhe uma célula de memória e depois corrija pelo livro."
      }
  , Topic
      { slug = "dna-biotecnologia"
      , title = "DNA e biotecnologia"
      , track = Biology
      , prereqs = ["celulas"]
      , summary = "Do código da vida ao transgênico e ao teste de paternidade."
      , goals =
          [ "Explicar como o DNA vira proteína"
          , "Descrever transgênico, clonagem e célula-tronco"
          , "Discutir um dilema ético da biotecnologia"
          ]
      , resources = []
      , project = "Extraia o DNA de um morango com detergente, sal e álcool."
      }
  , Topic
      { slug = "genetica"
      , title = "Genética"
      , track = Biology
      , prereqs = ["celulas"]
      , summary = "Como as características passam adiante."
      , goals =
          [ "Resolver cruzamentos com uma e duas características"
          , "Explicar o caminho do DNA até a proteína"
          , "Interpretar um heredograma"
          ]
      , resources =
          [Resource "Genética (Brasil Escola)" "https://brasilescola.uol.com.br/biologia/genetica.htm"]
      , project = "Monte o heredograma de uma característica da sua família."
      }
  , Topic
      { slug = "evolucao"
      , title = "Evolução"
      , track = Biology
      , prereqs = ["genetica"]
      , summary = "Seleção natural, adaptação e parentesco."
      , goals =
          [ "Explicar seleção natural sem dizer que o ser vivo quis mudar"
          , "Diferenciar Lamarck e Darwin"
          , "Ler uma árvore filogenética"
          ]
      , resources =
          [Resource "Evolução (Brasil Escola)" "https://brasilescola.uol.com.br/biologia/evolucao.htm"]
      , project = "Explique a resistência de bactérias a antibióticos em um parágrafo."
      }
  , Topic
      { slug = "seres-vivos"
      , title = "Seres vivos"
      , track = Biology
      , prereqs = ["celulas"]
      , summary = "Vírus, bactérias, fungos, animais e o lugar de cada um."
      , goals =
          [ "Diferenciar vírus, bactéria, protozoário e fungo"
          , "Ler uma árvore de parentesco"
          , "Comparar os grupos de animais"
          ]
      , resources = []
      , project = "Fotografe dez seres vivos perto de casa e separe por grupo."
      }
  , Topic
      { slug = "plantas"
      , title = "Plantas"
      , track = Biology
      , prereqs = ["celulas"]
      , summary = "Raiz, folha, flor e como a planta se vira sem sair do lugar."
      , goals =
          [ "Comparar musgos, samambaias, pinheiros e plantas com flor"
          , "Explicar a fotossíntese e a transpiração"
          , "Explicar o papel da flor e do fruto"
          ]
      , resources = []
      , project = "Plante um feijão e anote o que muda a cada dois dias."
      }
  , Topic
      { slug = "corpo-saude"
      , title = "Corpo humano"
      , track = Biology
      , prereqs = ["celulas"]
      , summary = "Digestão, circulação, respiração, nervos e defesa."
      , goals =
          [ "Explicar o caminho do alimento e do oxigênio"
          , "Relacionar hormônios e sistema nervoso"
          , "Explicar como vacina e soro protegem"
          ]
      , resources =
          [ Resource "Corpo humano (Brasil Escola)" "https://brasilescola.uol.com.br/biologia/corpo-humano.htm"
          ]
      , project = "Meça seu pulso parado e depois de correr e explique a diferença."
      }
  , Topic
      { slug = "doencas"
      , title = "Doenças e prevenção"
      , track = Biology
      , prereqs = ["seres-vivos"]
      , summary = "Dengue, ISTs, verminoses e o que evita cada uma."
      , goals =
          [ "Ligar cada doença ao causador e à forma de contágio"
          , "Explicar por que antibiótico não serve para vírus"
          , "Relacionar saneamento e saúde"
          ]
      , resources = []
      , project = "Faça um mapa dos focos de dengue possíveis na sua rua."
      }
  , Topic
      { slug = "ecologia"
      , title = "Ecologia"
      , track = Biology
      , prereqs = []
      , summary = "Cadeias, ciclos, biomas e impactos."
      , goals =
          [ "Montar uma teia alimentar e prever o efeito de uma perda"
          , "Explicar os ciclos do carbono e do nitrogênio"
          , "Comparar os biomas brasileiros"
          ]
      , resources =
          [Resource "Ecologia (Brasil Escola)" "https://brasilescola.uol.com.br/biologia/ecologia.htm"]
      , project = "Pesquise um problema ambiental da sua região e ligue a um ciclo natural."
      }
  , Topic
      { slug = "impactos-ambientais"
      , title = "Problemas ambientais"
      , track = Biology
      , prereqs = ["ecologia"]
      , summary = "Desmatamento, aquecimento, lixo e o que dá para fazer."
      , goals =
          [ "Explicar eutrofização, bioacumulação e efeito estufa"
          , "Comparar os biomas brasileiros e suas ameaças"
          , "Avaliar uma solução ambiental"
          ]
      , resources = []
      , project = "Anote o lixo de casa por três dias e proponha uma redução."
      }
  ]

history :: [Topic]
history =
  [ Topic
      { slug = "antiguidade-media"
      , title = "Antiguidade e Idade Média"
      , track = History
      , prereqs = []
      , summary = "Grécia, Roma e feudalismo: de onde vieram muitas ideias."
      , goals =
          [ "Comparar a democracia grega com a atual"
          , "Explicar a escravidão antiga e a república romana"
          , "Descrever o feudalismo"
          ]
      , resources = []
      , project = "Faça uma linha do tempo com dez fatos da Antiguidade à Idade Média."
      }
  , Topic
      { slug = "revolucoes"
      , title = "Revoluções Industrial e Francesa"
      , track = History
      , prereqs = ["antiguidade-media"]
      , summary = "O mundo das fábricas e dos direitos começa aqui."
      , goals =
          [ "Explicar por que a Revolução Industrial começou na Inglaterra"
          , "Resumir causas e fases da Revolução Francesa"
          , "Ligar o Iluminismo às independências na América"
          ]
      , resources = []
      , project = "Compare a jornada de trabalho de 1800 com a de hoje."
      }
  , Topic
      { slug = "africa-indigenas"
      , title = "Povos indígenas e africanos"
      , track = History
      , prereqs = []
      , summary = "As histórias que formaram o Brasil e a resistência de quem foi escravizado."
      , goals =
          [ "Descrever sociedades africanas antes da colonização"
          , "Explicar quilombos e outras formas de resistência"
          , "Discutir a luta indígena por terra e direitos"
          ]
      , resources = []
      , project = "Pesquise um povo indígena ou quilombo do seu estado."
      }
  , Topic
      { slug = "brasil-colonia"
      , title = "Brasil Colônia"
      , track = History
      , prereqs = []
      , summary = "Açúcar, ouro, escravidão e revoltas."
      , goals =
          [ "Explicar o ciclo do açúcar e o da mineração"
          , "Descrever o trabalho escravizado na colônia"
          , "Comparar a Inconfidência Mineira e a Conjuração Baiana"
          ]
      , resources =
          [ Resource
              "Brasil Colônia (Brasil Escola)"
              "https://brasilescola.uol.com.br/historiab/brasil-colonia.htm"
          , Resource "História do Brasil (Brasil Escola)" "https://brasilescola.uol.com.br/historiab"
          ]
      , project = "Monte uma linha do tempo da colônia com dez acontecimentos."
      }
  , Topic
      { slug = "brasil-imperio"
      , title = "Brasil Império"
      , track = History
      , prereqs = ["brasil-colonia"]
      , summary = "Da Independência à Abolição."
      , goals =
          [ "Explicar como a Independência aconteceu"
          , "Comparar as revoltas da Regência"
          , "Relacionar café, imigração e abolição"
          ]
      , resources = []
      , project = "Escreva um texto curto: a Abolição resolveu o quê e deixou o quê?"
      }
  , Topic
      { slug = "brasil-republica"
      , title = "Brasil República"
      , track = History
      , prereqs = ["brasil-imperio"]
      , summary = "De 1889 à Constituição de 1988."
      , goals =
          [ "Explicar a política da Primeira República"
          , "Comparar os períodos da Era Vargas"
          , "Descrever a ditadura militar e a redemocratização"
          ]
      , resources =
          [ Resource
              "Brasil República (Brasil Escola)"
              "https://brasilescola.uol.com.br/historiab/brasil-republica.htm"
          , Resource "Era Vargas (Brasil Escola)" "https://brasilescola.uol.com.br/historiab/era-vargas.htm"
          ]
      , project = "Entreviste alguém que viveu os anos 1980 e relacione com o período."
      }
  , Topic
      { slug = "era-vargas"
      , title = "Era Vargas"
      , track = History
      , prereqs = ["brasil-republica"]
      , summary = "Leis do trabalho, rádio, censura e Estado Novo."
      , goals =
          [ "Separar as três fases do governo Vargas"
          , "Explicar a CLT e o trabalhismo"
          , "Analisar a propaganda do Estado Novo"
          ]
      , resources = []
      , project = "Analise um cartaz do Estado Novo: o que ele quer que você pense?"
      }
  , Topic
      { slug = "ditadura-militar"
      , title = "Ditadura militar"
      , track = History
      , prereqs = ["era-vargas"]
      , summary = "De 1964 à volta da democracia."
      , goals =
          [ "Explicar o contexto do golpe de 1964"
          , "Descrever censura, AI-5 e resistência"
          , "Explicar as Diretas Já e a Constituição de 1988"
          ]
      , resources = []
      , project = "Escolha uma música censurada e explique o que incomodava."
      }
  , Topic
      { slug = "mundo-contemporaneo"
      , title = "Guerras mundiais e Guerra Fria"
      , track = History
      , prereqs = ["revolucoes"]
      , summary = "Revoluções, guerras e Guerra Fria."
      , goals =
          [ "Ligar a Revolução Industrial às mudanças no trabalho"
          , "Explicar as causas das duas guerras mundiais"
          , "Dar exemplos da Guerra Fria fora da Europa"
          ]
      , resources =
          [ Resource
              "Segunda Guerra Mundial (Brasil Escola)"
              "https://brasilescola.uol.com.br/historiag/segunda-guerra-mundial.htm"
          , Resource "Guerra Fria (Brasil Escola)" "https://brasilescola.uol.com.br/guerras/guerra-fria.htm"
          ]
      , project = "Compare dois cartazes de propaganda de lados opostos."
      }
  ]

geography :: [Topic]
geography =
  [ Topic
      { slug = "cartografia-clima"
      , title = "Mapas e escalas"
      , track = Geography
      , prereqs = []
      , summary = "Escala, projeção, fuso e leitura de mapa."
      , goals =
          [ "Calcular uma distância real pela escala"
          , "Explicar por que todo mapa distorce"
          , "Calcular a hora em outro fuso"
          ]
      , resources =
          [Resource "Cartografia (Brasil Escola)" "https://brasilescola.uol.com.br/geografia/cartografia.htm"]
      , project = "Meça um caminho no mapa do seu bairro e confira andando."
      }
  , Topic
      { slug = "relevo-solo"
      , title = "Relevo e solo"
      , track = Geography
      , prereqs = ["cartografia-clima"]
      , summary = "Placas, erosão e o chão em que a gente pisa."
      , goals =
          [ "Explicar placas tectônicas, vulcões e terremotos"
          , "Diferenciar erosão, intemperismo e sedimentação"
          , "Comparar planalto, planície e depressão"
          ]
      , resources = []
      , project = "Observe um barranco ou rio perto de casa e descreva a erosão."
      }
  , Topic
      { slug = "clima-vegetacao"
      , title = "Clima e vegetação"
      , track = Geography
      , prereqs = ["cartografia-clima"]
      , summary = "Por que chove aqui, seca ali e o que cresce em cada lugar."
      , goals =
          [ "Ler um climograma"
          , "Explicar massas de ar, El Niño e ilha de calor"
          , "Relacionar clima e domínios do Brasil"
          ]
      , resources = []
      , project = "Anote temperatura e chuva por uma semana e compare com a previsão."
      }
  , Topic
      { slug = "agua-energia"
      , title = "Água e energia"
      , track = Geography
      , prereqs = ["relevo-solo"]
      , summary = "Rios, petróleo, vento e sol movendo o país."
      , goals =
          [ "Explicar o caminho da água em uma bacia"
          , "Comparar as fontes de energia do Brasil"
          , "Discutir o impacto de uma hidrelétrica"
          ]
      , resources = []
      , project = "Leia a conta de luz da sua casa e descubra o que mais gasta."
      }
  , Topic
      { slug = "populacao"
      , title = "População e migração"
      , track = Geography
      , prereqs = []
      , summary = "Quem somos, quantos somos e para onde vamos."
      , goals =
          [ "Ler uma pirâmide etária"
          , "Explicar a transição demográfica"
          , "Explicar as migrações dentro do Brasil"
          ]
      , resources = []
      , project = "Pergunte à sua família de onde vieram os avós e desenhe o mapa."
      }
  , Topic
      { slug = "urbanizacao"
      , title = "Cidades"
      , track = Geography
      , prereqs = ["populacao"]
      , summary = "Como o Brasil virou um país urbano."
      , goals =
          [ "Explicar o êxodo rural e suas causas"
          , "Ler uma pirâmide etária"
          , "Relacionar moradia, transporte e desigualdade"
          ]
      , resources =
          [Resource "Urbanização (Brasil Escola)" "https://brasilescola.uol.com.br/brasil/urbanizacao.htm"]
      , project = "Compare duas pirâmides etárias do Brasil e escreva o que mudou."
      }
  , Topic
      { slug = "campo-ambiente"
      , title = "Campo e agricultura"
      , track = Geography
      , prereqs = ["populacao"]
      , summary = "Terra, produção e impactos."
      , goals =
          [ "Comparar agronegócio e agricultura familiar"
          , "Explicar desmatamento e erosão do solo"
          , "Discutir fontes de energia e seus impactos"
          ]
      , resources = [Resource "Geografia (Brasil Escola)" "https://brasilescola.uol.com.br/geografia"]
      , project = "Rastreie de onde vem um alimento da sua geladeira."
      }
  , Topic
      { slug = "globalizacao"
      , title = "Globalização e geopolítica"
      , track = Geography
      , prereqs = ["urbanizacao"]
      , summary = "Comércio, fronteiras, conflitos e migrações."
      , goals =
          [ "Explicar a globalização com um produto"
          , "Dizer o papel dos blocos econômicos"
          , "Analisar as causas de um conflito atual"
          ]
      , resources =
          [ Resource "Globalização (Brasil Escola)" "https://brasilescola.uol.com.br/geografia/globalizacao.htm"
          , Resource "Geopolítica (Brasil Escola)" "https://brasilescola.uol.com.br/geografia/geopolitica.htm"
          ]
      , project = "Siga uma notícia internacional por uma semana e explique com um mapa."
      }
  ]

society :: [Topic]
society =
  [ Topic
      { slug = "filosofia-antiga"
      , title = "Filosofia grega"
      , track = Society
      , prereqs = []
      , summary = "Sócrates, Platão e Aristóteles ainda caem na prova."
      , goals =
          [ "Explicar o método de Sócrates"
          , "Contar o mito da caverna com suas palavras"
          , "Comparar Platão e Aristóteles"
          ]
      , resources = []
      , project = "Reescreva o mito da caverna usando o celular no lugar da parede."
      }
  , Topic
      { slug = "filosofia-moderna"
      , title = "Razão e conhecimento"
      , track = Society
      , prereqs = ["filosofia-antiga"]
      , summary = "Como a gente sabe o que sabe: Descartes, Hume e Kant."
      , goals =
          [ "Comparar racionalismo e empirismo"
          , "Explicar a dúvida de Descartes"
          , "Explicar a ideia de esclarecimento em Kant"
          ]
      , resources = []
      , project = "Liste três certezas suas e diga como você sabe cada uma."
      }
  , Topic
      { slug = "filosofia-etica-politica"
      , title = "Ética e política"
      , track = Society
      , prereqs = ["filosofia-antiga"]
      , summary = "De Sócrates aos contratualistas."
      , goals =
          [ "Comparar a ética de Aristóteles e a de Kant"
          , "Diferenciar Hobbes, Locke e Rousseau"
          , "Reconhecer a ideia de um filósofo em um trecho"
          ]
      , resources =
          [ Resource
              "Filosofia política (Brasil Escola)"
              "https://brasilescola.uol.com.br/filosofia/filosofia-politica.htm"
          ]
      , project = "Escreva como Kant e Aristóteles julgariam a mesma situação."
      }
  , Topic
      { slug = "sociologia-classica"
      , title = "Marx, Weber e Durkheim"
      , track = Society
      , prereqs = []
      , summary = "Três jeitos de explicar a sociedade."
      , goals =
          [ "Explicar fato social em Durkheim"
          , "Explicar classe e mais-valia em Marx"
          , "Explicar ação social em Weber"
          ]
      , resources = []
      , project = "Explique uma fila de banco do jeito de cada um dos três."
      }
  , Topic
      { slug = "sociologia-cultura-trabalho"
      , title = "Cultura e identidade"
      , track = Society
      , prereqs = []
      , summary = "O que é cultura, quem decide e quem fica de fora."
      , goals =
          [ "Explicar etnocentrismo e relativismo"
          , "Analisar a indústria cultural"
          , "Discutir racismo, gênero e identidade"
          ]
      , resources =
          [ Resource "Cultura (Brasil Escola)" "https://brasilescola.uol.com.br/sociologia/cultura-1.htm"
          , Resource "Sociologia (Brasil Escola)" "https://brasilescola.uol.com.br/sociologia"
          ]
      , project = "Analise uma propaganda: quem aparece, quem não aparece e por quê?"
      }
  , Topic
      { slug = "trabalho-desigualdade"
      , title = "Trabalho e desigualdade"
      , track = Society
      , prereqs = ["sociologia-classica"]
      , summary = "Da fábrica ao aplicativo de entrega."
      , goals =
          [ "Comparar fordismo, taylorismo e toyotismo"
          , "Explicar o trabalho por aplicativo"
          , "Discutir desigualdade com um dado real"
          ]
      , resources = []
      , project = "Entreviste alguém sobre a rotina de trabalho e ligue a um conceito."
      }
  , Topic
      { slug = "cidadania-direitos"
      , title = "Cidadania e direitos"
      , track = Society
      , prereqs = ["filosofia-etica-politica"]
      , summary = "Constituição, democracia e movimentos sociais."
      , goals =
          [ "Diferenciar direitos civis, políticos e sociais"
          , "Explicar o papel dos três poderes"
          , "Relacionar um movimento social com uma conquista"
          ]
      , resources = [Resource "Sociologia (Brasil Escola)" "https://brasilescola.uol.com.br/sociologia"]
      , project = "Leia o artigo 5º da Constituição e faça cartões com cinco direitos."
      }
  ]
