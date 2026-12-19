module Lainbit.CivilService
  ( civilService
  ) where

import Lainbit.Roadmap (Resource (..), Topic (..), Track (..))

civilService :: [Topic]
civilService =
  concat [core, courts, police, revenue, banking, socialSecurity, education]

core :: [Topic]
core =
  [ Topic
      { slug = "portugues-concursos"
      , title = "Língua Portuguesa"
      , track = Core
      , prereqs = []
      , summary =
          "Gramática completa para concursos, da fonologia à crase, com semântica, coesão e questões de bancas."
      , goals =
          [ "Aplicar as regras de ortografia, acentuação e hífen"
          , "Analisar a sintaxe da oração e do período"
          , "Resolver questões de concordância, regência, crase e pontuação"
          , "Interpretar sentidos, figuras de linguagem e coesão textual"
          ]
      , resources =
          [ Resource
              "Curso completo no YouTube (Português com Letícia)"
              "https://www.youtube.com/playlist?list=PLonj8APB8U2gpcVuB0dULMCHpaZQrCpvg"
          , Resource
              "Vocabulário Ortográfico da Língua Portuguesa (Academia Brasileira de Letras)"
              "https://www.academia.org.br/nossa-lingua/busca-no-vocabulario"
          ]
      , project =
          "Resolver 40 questões de português de provas antigas da FGV, Cebraspe e Vunesp. Anotar cada erro com a regra certa e montar um resumo de crase, vírgula e concordância."
      }
  , Topic
      { slug = "raciocinio-logico"
      , title = "Raciocínio Lógico"
      , track = Core
      , prereqs = []
      , summary =
          "Lógica proposicional, tabela-verdade, equivalências, argumentos, diagramas e sequências como caem nos concursos."
      , goals =
          [ "Montar tabelas-verdade e reconhecer tautologias"
          , "Negar e transformar proposições com equivalências"
          , "Validar argumentos e resolver diagramas lógicos"
          , "Resolver problemas de associação, verdades e mentiras e sequências"
          ]
      , resources =
          [ Resource
              "Curso completo no YouTube (Bizutemática, Prof. Julio Cesar)"
              "https://www.youtube.com/playlist?list=PLXtRQkFOjLFDdc7J8hjxIaZ9jJVGWsuP3"
          , Resource "Provas anteriores para treinar (PCI Concursos)" "https://www.pciconcursos.com.br/provas/"
          ]
      , project =
          "Resolver 30 questões de raciocínio lógico de provas antigas do Cebraspe e da FGV. Montar uma folha com as negações e equivalências que mais apareceram."
      }
  , Topic
      { slug = "matematica-concursos"
      , title = "Matemática"
      , track = Core
      , prereqs = []
      , summary =
          "Matemática básica de concurso, com frações, porcentagem, regra de três, juros, medidas, geometria e equações."
      , goals =
          [ "Calcular com frações, decimais e potências sem medo"
          , "Resolver porcentagem, razão, proporção e regra de três"
          , "Aplicar juros simples e compostos e médias"
          , "Resolver problemas de medidas, geometria e equações do 1º grau"
          ]
      , resources =
          [ Resource
              "Curso completo no YouTube (Escola de Concursados, Mario Tossan)"
              "https://www.youtube.com/playlist?list=PLbuo_BUvjP3OPP-j3TMw8WHueTo_vCEvk"
          , Resource "Portal da Matemática para revisar a base (OBMEP)" "https://portaldaobmep.impa.br/"
          ]
      , project =
          "Resolver 30 questões de matemática de provas antigas da Cesgranrio e da Vunesp. Separar os erros por assunto e refazer as questões de porcentagem e regra de três."
      }
  , Topic
      { slug = "informatica-concursos"
      , title = "Informática"
      , track = Core
      , prereqs = []
      , summary =
          "Hardware, Windows, redes, internet, segurança, e-mail, navegadores, Word e Excel como as bancas cobram."
      , goals =
          [ "Explicar hardware, memórias e periféricos com segurança"
          , "Usar Windows, Word e Excel nas situações que caem em prova"
          , "Reconhecer redes, protocolos, navegadores e correio eletrônico"
          , "Identificar ameaças digitais e as defesas certas para cada uma"
          ]
      , resources =
          [ Resource
              "Curso completo no YouTube (Clica ali!)"
              "https://www.youtube.com/playlist?list=PLoV8oI6--TjWuz-V2c3JoWOD6Se35hGNk"
          , Resource "Cartilha de Segurança para Internet (CERT.br)" "https://cartilha.cert.br/"
          , Resource "Ajuda e treinamento do Excel (Microsoft)" "https://support.microsoft.com/pt-br/excel"
          , Resource "Ajuda e treinamento do Word (Microsoft)" "https://support.microsoft.com/pt-br/word"
          ]
      , project =
          "Resolva 40 questões de informática de provas antigas da Vunesp e do Cebraspe, 10 de Windows, 10 de Excel, 10 de redes e 10 de segurança. Anote cada atalho e conceito que errou numa página de revisão."
      }
  , Topic
      { slug = "direito-constitucional"
      , title = "Direito Constitucional"
      , track = Core
      , prereqs = []
      , summary = "A Constituição de 1988 do começo ao fim, da teoria ao controle de constitucionalidade."
      , goals =
          [ "Explicar conceito, classificação, poder constituinte e eficácia das normas"
          , "Aplicar direitos e garantias fundamentais e os remédios constitucionais"
          , "Descrever a organização do Estado e o funcionamento dos três Poderes"
          , "Resolver questões de controle de constitucionalidade"
          ]
      , resources =
          [ Resource
              "Curso completo no YouTube (TecConcursos)"
              "https://www.youtube.com/playlist?list=PLX-4skTGVrWUz1C9RfjsfliVCf94wbJOw"
          , Resource
              "Constituição Federal (Senado Federal)"
              "https://www.senado.leg.br/atividade/const/constituicao-federal.asp"
          ]
      , project =
          "Leia os artigos 1 a 17 da Constituição e resolva 30 questões do Cebraspe e da FGV sobre direitos fundamentais e organização do Estado. Monte um quadro com os remédios constitucionais, quem pode propor e quando cabe cada um."
      }
  , Topic
      { slug = "direito-administrativo"
      , title = "Direito Administrativo"
      , track = Core
      , prereqs = ["direito-constitucional"]
      , summary =
          "Princípios, atos, poderes, organização, servidores, licitações pela Lei 14.133 e controle da administração."
      , goals =
          [ "Explicar os princípios e o regime jurídico administrativo"
          , "Analisar atos administrativos, poderes e organização da administração"
          , "Aplicar a Lei 8.112, a Lei 9.784 e a Lei de Improbidade em casos de prova"
          , "Descrever licitações e contratos pela Lei 14.133"
          ]
      , resources =
          [ Resource
              "Curso completo no YouTube (TecConcursos)"
              "https://www.youtube.com/playlist?list=PLX-4skTGVrWXgb1TlLGExnF9MoIVjSH0M"
          , Resource
              "Lei 8.112, regime dos servidores federais (Normas.leg.br)"
              "https://normas.leg.br/?urn=urn:lex:br:federal:lei:1990-12-11;8112"
          , Resource
              "Lei 14.133, licitações e contratos (Normas.leg.br)"
              "https://normas.leg.br/?urn=urn:lex:br:federal:lei:2021-04-01;14133"
          , Resource
              "Lei 9.784, processo administrativo (Normas.leg.br)"
              "https://normas.leg.br/?urn=urn:lex:br:federal:lei:1999-01-29;9784"
          , Resource
              "Lei 8.429, improbidade administrativa (Normas.leg.br)"
              "https://normas.leg.br/?urn=urn:lex:br:federal:lei:1992-06-02;8429"
          ]
      , project =
          "Resolva 40 questões do Cebraspe e da FCC sobre atos administrativos, Lei 8.112 e Lei 14.133. Depois escreva um resumo de uma página comparando as modalidades de licitação e os casos de dispensa e inexigibilidade."
      }
  , Topic
      { slug = "administracao-publica"
      , title = "Administração Pública"
      , track = Core
      , prereqs = []
      , summary =
          "Administração geral e pública, dos modelos de Estado ao planejamento, gestão de pessoas, processos e qualidade."
      , goals =
          [ "Explicar as teorias da administração e as funções de planejar, organizar, dirigir e controlar"
          , "Comparar os modelos patrimonialista, burocrático e gerencial no Brasil"
          , "Aplicar ferramentas de planejamento, qualidade e gestão por processos"
          , "Descrever governança, gestão de pessoas e gestão por competências no setor público"
          ]
      , resources =
          [ Resource
              "Curso completo no YouTube (TecConcursos)"
              "https://www.youtube.com/playlist?list=PLX-4skTGVrWUar9j5gRdSbb_cAUJxFP1b"
          , Resource
              "Decreto 9.203, política de governança federal (Normas.leg.br)"
              "https://normas.leg.br/?urn=urn:lex:br:federal:decreto:2017-11-22;9203"
          , Resource
              "Cursos gratuitos de gestão pública (Escola Virtual de Governo, Enap)"
              "https://www.escolavirtual.gov.br/"
          ]
      , project =
          "Resolva 30 questões da FGV e do Cebraspe sobre modelos de administração pública, planejamento e qualidade. Depois monte uma linha do tempo com as reformas administrativas do Brasil e uma matriz SWOT de um órgão público que você conhece."
      }
  , Topic
      { slug = "redacao-concursos"
      , title = "Redação discursiva"
      , track = Core
      , prereqs = ["portugues-concursos"]
      , summary =
          "Texto dissertativo para concursos, do planejamento ao parágrafo, com coesão e estrutura que as bancas cobram."
      , goals =
          [ "Planejar um texto dissertativo a partir do tema e do comando"
          , "Escrever introdução, desenvolvimento e conclusão bem ligados"
          , "Usar coesão, paralelismo e vocabulário adequado"
          , "Revisar o texto com os critérios de correção das bancas"
          ]
      , resources =
          [ Resource
              "Curso completo no YouTube (JC Concursos)"
              "https://www.youtube.com/playlist?list=PL-4cMc9KcAt4f2xAkwZ6UbB7EE-0BhZ-T"
          , Resource
              "Provas e padrões de resposta das discursivas (Cebraspe)"
              "https://www.cebraspe.org.br/concursos"
          ]
      , project =
          "Escrever 4 redações de 30 linhas com temas de provas antigas do Cebraspe e da FCC. Comparar cada uma com o padrão de resposta e reescrever a pior."
      }
  ]

courts :: [Topic]
courts =
  [ Topic
      { slug = "direito-civil"
      , title = "Direito Civil"
      , track = Courts
      , prereqs = ["direito-constitucional"]
      , summary =
          "Parte geral do Código Civil, obrigações, contratos, responsabilidade civil, posse, família e sucessões."
      , goals =
          [ "Aplicar a LINDB e as regras sobre pessoas, bens e fatos jurídicos"
          , "Distinguir prescrição de decadência e invalidade do negócio jurídico"
          , "Resolver questões de obrigações, contratos e responsabilidade civil"
          , "Explicar as bases de posse, família e sucessões"
          ]
      , resources =
          [ Resource
              "Curso completo no YouTube (Trino Concursos)"
              "https://www.youtube.com/playlist?list=PLteA4-nZEewGZh4w--lUkW1v5XpIwbI2d"
          , Resource
              "Código Civil atualizado (Câmara dos Deputados)"
              "https://www2.camara.leg.br/legin/fed/lei/2002/lei-10406-10-janeiro-2002-432893-normaatualizada-pl.html"
          , Resource
              "LINDB atualizada (Câmara dos Deputados)"
              "https://www2.camara.leg.br/legin/fed/declei/1940-1949/decreto-lei-4657-4-setembro-1942-414605-normaatualizada-pe.html"
          ]
      , project =
          "Resolva 40 questões de provas antigas de tribunais da FCC e da FGV sobre parte geral, contratos e responsabilidade civil. Depois escreva um resumo de uma página com os prazos de prescrição que mais caíram."
      }
  , Topic
      { slug = "processo-civil"
      , title = "Processo Civil"
      , track = Courts
      , prereqs = ["direito-civil"]
      , summary = "O CPC de 2015 do começo ao fim, da jurisdição aos recursos nos tribunais superiores."
      , goals =
          [ "Explicar as normas fundamentais, a jurisdição, a ação e a competência"
          , "Acompanhar o procedimento comum da petição inicial à sentença"
          , "Aplicar as regras de tutela provisória, cumprimento de sentença e execução"
          , "Identificar o recurso cabível e seus requisitos"
          ]
      , resources =
          [ Resource
              "Curso completo no YouTube (Prof. Erick Vidigal)"
              "https://www.youtube.com/playlist?list=PLPb1GhQTr0qXr_Cfo5BpPJ6Lb_BaR0wen"
          , Resource
              "Código de Processo Civil atualizado (Câmara dos Deputados)"
              "https://www2.camara.leg.br/legin/fed/lei/2015/lei-13105-16-marco-2015-780273-normaatualizada-pl.html"
          ]
      , project =
          "Monte uma linha do tempo do procedimento comum com os prazos do CPC, da petição inicial até a apelação. Depois resolva 40 questões de provas antigas de tribunais da FCC e da Cebraspe sobre competência, tutela provisória e recursos."
      }
  , Topic
      { slug = "direito-do-trabalho"
      , title = "Direito do Trabalho"
      , track = Courts
      , prereqs = ["direito-constitucional"]
      , summary = "Direito individual e coletivo do trabalho com a CLT atualizada pela Reforma Trabalhista."
      , goals =
          [ "Explicar os princípios, as fontes e os direitos constitucionais do trabalhador"
          , "Identificar a relação de emprego e as regras do contrato de trabalho"
          , "Calcular jornada, salário, férias e verbas da rescisão"
          , "Aplicar as mudanças da Reforma Trabalhista de 2017"
          ]
      , resources =
          [ Resource
              "Curso completo no YouTube (Prof. Acaz Priviat)"
              "https://www.youtube.com/playlist?list=PLQ4w23RQwzGhtSNbL3XdNf2PQJ8TBK9FJ"
          , Resource
              "CLT atualizada (Câmara dos Deputados)"
              "https://www2.camara.leg.br/legin/fed/declei/1940-1949/decreto-lei-5452-1-maio-1943-415500-normaatualizada-pe.html"
          , Resource
              "Lei da Reforma Trabalhista (Câmara dos Deputados)"
              "https://www2.camara.leg.br/legin/fed/lei/2017/lei-13467-13-julho-2017-785204-publicacaooriginal-153369-pl.html"
          , Resource "Súmulas e orientações do TST" "https://www.tst.jus.br/sumulas"
          ]
      , project =
          "Simule a rescisão de um empregado demitido sem justa causa após três anos e calcule aviso prévio, férias e décimo terceiro. Depois resolva 40 questões de provas antigas de TRTs da FCC e da FGV sobre jornada, salário e extinção do contrato."
      }
  , Topic
      { slug = "processo-do-trabalho"
      , title = "Processo do Trabalho"
      , track = Courts
      , prereqs = ["direito-do-trabalho", "processo-civil"]
      , summary = "Organização da Justiça do Trabalho, reclamação trabalhista, provas, recursos e execução."
      , goals =
          [ "Explicar a organização e a competência da Justiça do Trabalho"
          , "Acompanhar a reclamação trabalhista da petição inicial à defesa"
          , "Identificar os recursos trabalhistas e seus requisitos"
          , "Explicar a execução trabalhista e a desconsideração da personalidade jurídica"
          ]
      , resources =
          [ Resource
              "Curso completo no YouTube (Kultivi, profa. Debora da Rocha)"
              "https://www.youtube.com/playlist?list=PL8vXuI6zmpdiUdKYB4fI89MnKd6FWYeJq"
          , Resource
              "CLT atualizada (Câmara dos Deputados)"
              "https://www2.camara.leg.br/legin/fed/declei/1940-1949/decreto-lei-5452-1-maio-1943-415500-normaatualizada-pe.html"
          , Resource "Súmulas e orientações do TST" "https://www.tst.jus.br/sumulas"
          ]
      , project =
          "Monte uma tabela com cada recurso trabalhista, seu prazo, o tribunal que julga e se exige depósito recursal. Depois resolva 30 questões de provas antigas de TRTs da FCC e da FGV sobre competência, audiência e recursos."
      }
  ]

police :: [Topic]
police =
  [ Topic
      { slug = "direito-penal"
      , title = "Direito Penal"
      , track = Police
      , prereqs = ["direito-constitucional"]
      , summary = "Parte geral do Código Penal e os crimes em espécie mais cobrados em provas policiais."
      , goals =
          [ "Explicar os princípios penais e a aplicação da lei penal no tempo e no espaço"
          , "Analisar um fato pela teoria do crime, com tipicidade, ilicitude e culpabilidade"
          , "Calcular a pena e reconhecer as causas de extinção da punibilidade"
          , "Diferenciar os crimes contra a pessoa, o patrimônio e a fé pública"
          ]
      , resources =
          [ Resource
              "Curso completo no YouTube (Levy Moscovits, TecConcursos)"
              "https://www.youtube.com/playlist?list=PLX-4skTGVrWX9mbkaa08rifqp5rWzpp57"
          , Resource
              "Código Penal atualizado (Câmara dos Deputados)"
              "https://www2.camara.leg.br/legin/fed/declei/1940-1949/decreto-lei-2848-7-dezembro-1940-412868-normaatualizada-pe.html"
          ]
      , project =
          "Resolva 40 questões de provas antigas da Cebraspe sobre teoria do crime e crimes contra o patrimônio. Depois monte um resumo de uma página com os erros que mais apareceram."
      }
  , Topic
      { slug = "processo-penal"
      , title = "Processo Penal"
      , track = Police
      , prereqs = ["direito-penal"]
      , summary =
          "Do inquérito policial aos recursos, com prisões, provas e as mudanças do Pacote Anticrime."
      , goals =
          [ "Descrever o inquérito policial e as formas de ação penal"
          , "Definir a competência de um caso concreto"
          , "Distinguir as prisões cautelares e as medidas alternativas"
          , "Reconhecer os procedimentos, recursos e acordos do processo penal"
          ]
      , resources =
          [ Resource
              "Curso completo no YouTube (Fábio Roque Araújo)"
              "https://www.youtube.com/playlist?list=PLlcBAGSoN8MrP3cE3jz_fCOy4zhvTxnzV"
          , Resource
              "Código de Processo Penal atualizado (Câmara dos Deputados)"
              "https://www2.camara.leg.br/legin/fed/declei/1940-1949/decreto-lei-3689-3-outubro-1941-322206-normaatualizada-pe.html"
          ]
      , project =
          "Monte uma linha do tempo de um caso fictício, do flagrante até a sentença, citando o artigo do CPP em cada etapa. Depois resolva 30 questões da Cebraspe sobre inquérito e prisões."
      }
  , Topic
      { slug = "legislacao-penal-especial"
      , title = "Legislação Penal Especial"
      , track = Police
      , prereqs = ["direito-penal"]
      , summary = "As leis penais fora do Código Penal que mais caem em concursos policiais."
      , goals =
          [ "Aplicar a Lei de Drogas e a Lei de Crimes Hediondos a casos concretos"
          , "Explicar os crimes do Estatuto do Desarmamento e do Código de Trânsito"
          , "Reconhecer as medidas protetivas da Lei Maria da Penha"
          , "Descrever os meios de obtenção de prova contra organizações criminosas"
          ]
      , resources =
          [ Resource
              "Curso completo no YouTube (Fábio Roque Araújo)"
              "https://www.youtube.com/playlist?list=PLlcBAGSoN8MrIA4q20Typ8eYGiFWQyA0G"
          , Resource
              "Lei de Drogas atualizada (Câmara dos Deputados)"
              "https://www2.camara.leg.br/legin/fed/lei/2006/lei-11343-23-agosto-2006-545399-normaatualizada-pl.html"
          , Resource
              "Lei de Abuso de Autoridade (Câmara dos Deputados)"
              "https://www2.camara.leg.br/legin/fed/lei/2019/lei-13869-5-setembro-2019-789094-normaatualizada-pl.html"
          ]
      , project =
          "Crie uma tabela com cada lei estudada, seus crimes principais e as penas. Depois resolva 40 questões de provas de PC e PRF sobre Lei de Drogas, desarmamento e Maria da Penha."
      }
  , Topic
      { slug = "direitos-humanos"
      , title = "Direitos Humanos"
      , track = Police
      , prereqs = ["direito-constitucional"]
      , summary = "Teoria geral dos direitos humanos e os sistemas de proteção da ONU e interamericano."
      , goals =
          [ "Explicar o conceito, as características e as gerações dos direitos humanos"
          , "Descrever como um tratado de direitos humanos entra no direito brasileiro"
          , "Comparar o sistema global da ONU com o sistema interamericano"
          , "Reconhecer os direitos da Convenção Americana e o papel da Corte"
          ]
      , resources =
          [ Resource
              "Curso completo no YouTube (Rafael Barretto)"
              "https://www.youtube.com/playlist?list=PLXGYBI5Sg6cQTjhFssDisYKG0FZ3p8dwA"
          , Resource
              "Convenção Americana sobre Direitos Humanos, Decreto 678 de 1992 (Câmara dos Deputados)"
              "https://www2.camara.leg.br/legin/fed/decret/1992/decreto-678-6-novembro-1992-449028-norma-pe.html"
          , Resource
              "Declaração Universal dos Direitos Humanos (UNICEF)"
              "https://www.unicef.org/brazil/declaracao-universal-dos-direitos-humanos"
          ]
      , project =
          "Leia a Declaração Universal e o Pacto de San José e marque cinco direitos que aparecem nos dois. Depois resolva 30 questões de provas policiais sobre teoria geral e sistema interamericano."
      }
  ]

revenue :: [Topic]
revenue =
  [ Topic
      { slug = "contabilidade-geral"
      , title = "Contabilidade Geral"
      , track = Revenue
      , prereqs = ["matematica-concursos"]
      , summary =
          "Patrimônio, contas, escrituração por partidas dobradas, estoques e ativo como as bancas fiscais cobram."
      , goals =
          [ "Explicar patrimônio, situações patrimoniais e a equação fundamental"
          , "Registrar fatos contábeis com débito e crédito no diário e no razão"
          , "Montar balancete e balanço patrimonial classificando cada conta"
          , "Calcular custo de mercadorias por PEPS, UEPS e média ponderada e a depreciação"
          ]
      , resources =
          [ Resource
              "Curso completo no YouTube (JC Concursos)"
              "https://www.youtube.com/playlist?list=PL-4cMc9KcAt4RIAnVyfJLmeT1BijFyxKL"
          , Resource
              "Lei das Sociedades por Ações, Lei 6.404 (Normas.leg.br)"
              "https://normas.leg.br/?urn=urn:lex:br:federal:lei:1976-12-15;6404"
          , Resource "Pronunciamentos técnicos do CPC" "https://www.cpc.org.br/"
          ]
      , project =
          "Resolva 40 questões de provas antigas da FCC e da FGV sobre lançamentos e estoques. Depois monte o balanço de uma empresa fictícia com dez fatos contábeis."
      }
  , Topic
      { slug = "direito-tributario"
      , title = "Direito Tributário"
      , track = Revenue
      , prereqs = ["direito-constitucional"]
      , summary =
          "Sistema tributário nacional, limitações ao poder de tributar e o CTN do fato gerador à extinção do crédito."
      , goals =
          [ "Diferenciar as espécies tributárias e a competência de cada ente"
          , "Aplicar princípios e imunidades em casos concretos"
          , "Explicar obrigação, responsabilidade e lançamento segundo o CTN"
          , "Identificar hipóteses de suspensão, extinção e exclusão do crédito"
          ]
      , resources =
          [ Resource
              "Curso completo no YouTube (TecConcursos)"
              "https://www.youtube.com/playlist?list=PLX-4skTGVrWUg5RAl07SMOX46PfZGXMGM"
          , Resource
              "Código Tributário Nacional (Normas.leg.br)"
              "https://normas.leg.br/?urn=urn:lex:br:federal:lei:1966-10-25;5172"
          , Resource
              "Constituição Federal (Senado Federal)"
              "https://www.senado.leg.br/atividade/const/constituicao-federal.asp"
          , Resource
              "Reforma Tributária, Emenda Constitucional 132 (Normas.leg.br)"
              "https://normas.leg.br/?urn=urn:lex:br:federal:emenda.constitucional:2023-12-20;132"
          ]
      , project =
          "Resolva 50 questões do Cebraspe e da FGV sobre crédito tributário. Depois escreva um resumo de uma página comparando suspensão, extinção e exclusão."
      }
  , Topic
      { slug = "estatistica-concursos"
      , title = "Estatística"
      , track = Revenue
      , prereqs = ["matematica-concursos"]
      , summary =
          "Estatística descritiva, probabilidade, variáveis aleatórias e as principais distribuições cobradas em provas fiscais."
      , goals =
          [ "Calcular medidas de posição e de dispersão para dados agrupados ou não"
          , "Resolver problemas de probabilidade condicional e teorema de Bayes"
          , "Encontrar esperança e variância de variáveis aleatórias"
          , "Usar as distribuições binomial, Poisson e normal em questões de prova"
          ]
      , resources =
          [ Resource
              "Curso completo no YouTube (TecConcursos)"
              "https://www.youtube.com/playlist?list=PLX-4skTGVrWUNh2VGFIyoWVGEVRQq3gkB"
          , Resource
              "Estatística e probabilidade (Khan Academy)"
              "https://pt.khanacademy.org/math/statistics-probability"
          ]
      , project =
          "Resolva 40 questões de estatística da FGV e do Cebraspe de provas da Receita e das Sefaz. Depois monte uma folha de fórmulas com média, variância e as distribuições."
      }
  ]

banking :: [Topic]
banking =
  [ Topic
      { slug = "conhecimentos-bancarios"
      , title = "Conhecimentos Bancários"
      , track = Banking
      , prereqs = []
      , summary =
          "O Sistema Financeiro Nacional, os produtos bancários e os mercados financeiro, de capitais e de câmbio, como cobrados nos concursos do Banco do Brasil e da Caixa."
      , goals =
          [ "Explicar a estrutura do Sistema Financeiro Nacional e o papel do CMN, do Bacen e da CVM"
          , "Diferenciar os principais produtos e serviços bancários, do crédito aos seguros"
          , "Interpretar política monetária, Selic, câmbio e títulos públicos"
          , "Resolver questões da Cesgranrio sobre bancos digitais, Pix, garantias e programas sociais"
          ]
      , resources =
          [ Resource
              "Curso completo no YouTube (Retorno Interno, prof. Renan Duarte)"
              "https://www.youtube.com/playlist?list=PLSkeYJRHX0Ylqs3nT-f-9CWApS4D2XqSN"
          , Resource
              "Sistema Financeiro Nacional (Banco Central)"
              "https://www.bcb.gov.br/estabilidadefinanceira/sfn"
          , Resource "Pix (Banco Central)" "https://www.bcb.gov.br/estabilidadefinanceira/pix"
          , Resource "Cidadania financeira (Banco Central)" "https://www.bcb.gov.br/cidadaniafinanceira"
          , Resource "Prevenção à lavagem de dinheiro (Coaf)" "https://www.gov.br/coaf/pt-br"
          ]
      , project =
          "Resolver 40 questões da Cesgranrio das provas do Banco do Brasil e da Caixa sobre o SFN e produtos bancários. Depois montar um mapa das instituições do SFN com o papel de cada uma."
      }
  , Topic
      { slug = "matematica-financeira"
      , title = "Matemática Financeira"
      , track = Banking
      , prereqs = ["matematica-concursos"]
      , summary =
          "Juros, descontos, taxas, rendas, sistemas de amortização e análise de investimentos, do básico às questões de concursos bancários."
      , goals =
          [ "Calcular juros simples e compostos, montantes e descontos"
          , "Converter taxas proporcionais, equivalentes, nominais, efetivas e reais"
          , "Montar tabelas de amortização nos sistemas SAC e Price"
          , "Avaliar investimentos com VPL, TIR e payback"
          ]
      , resources =
          [ Resource
              "Curso completo no YouTube (TecConcursos, prof. Vitor)"
              "https://www.youtube.com/playlist?list=PLX-4skTGVrWWTbH72P6u7d_VtgMcxk7dn"
          , Resource
              "Calculadora do Cidadão (Banco Central)"
              "https://www.bcb.gov.br/cidadaniafinanceira/calculadoracidadao"
          , Resource
              "Simulador de financiamento com prestações fixas (Banco Central)"
              "https://www3.bcb.gov.br/CALCIDADAO/publico/exibirFormFinanciamentoPrestacoesFixas.do?method=exibirFormFinanciamentoPrestacoesFixas"
          ]
      , project =
          "Montar à mão a tabela de um financiamento de 12 meses nos sistemas SAC e Price e conferir na Calculadora do Cidadão. Depois resolver 30 questões da Cesgranrio sobre juros, taxas e amortização."
      }
  , Topic
      { slug = "vendas-negociacao"
      , title = "Vendas e Negociação"
      , track = Banking
      , prereqs = []
      , summary =
          "Estratégia, marketing, técnicas de vendas, atendimento, ética e as normas de relacionamento com o cliente cobradas no Banco do Brasil e na Caixa."
      , goals =
          [ "Explicar estratégia empresarial, segmentação de mercado e posicionamento"
          , "Aplicar técnicas de vendas da pré-abordagem ao pós-venda"
          , "Reconhecer padrões de qualidade e ética no atendimento bancário"
          , "Aplicar o CDC, a Lei de Inclusão e as normas de ouvidoria ao atendimento"
          ]
      , resources =
          [ Resource
              "Curso completo no YouTube (Retorno Interno, prof. Renan Duarte)"
              "https://www.youtube.com/playlist?list=PLSkeYJRHX0YlvJG9Xgr8Y1KVtCaV4a-6m"
          , Resource
              "Código de Defesa do Consumidor (Câmara dos Deputados)"
              "https://www2.camara.leg.br/legin/fed/lei/1990/lei-8078-11-setembro-1990-365086-normaatualizada-pl.html"
          , Resource
              "Ouvidorias das instituições financeiras (Banco Central)"
              "https://www.bcb.gov.br/estabilidadefinanceira/ouvidorias"
          , Resource "Consumidor.gov.br" "https://www.consumidor.gov.br"
          ]
      , project =
          "Escrever o roteiro de uma venda de um produto bancário, da pré-abordagem ao pós-venda, citando um direito do CDC que o atendente precisa respeitar. Depois resolver 30 questões da Cesgranrio de Vendas e Negociação."
      }
  ]

socialSecurity :: [Topic]
socialSecurity =
  [ Topic
      { slug = "direito-previdenciario"
      , title = "Direito Previdenciário"
      , track = SocialSecurity
      , prereqs = ["direito-constitucional"]
      , summary =
          "Seguridade social, segurados, custeio e benefícios do RGPS com as regras da EC 103/2019, o centro da prova do INSS."
      , goals =
          [ "Explicar os princípios e a organização da seguridade social"
          , "Classificar segurados e dependentes do RGPS"
          , "Calcular contribuições e salário de contribuição pela Lei 8.212"
          , "Aplicar as regras de cada benefício e as transições da EC 103/2019"
          ]
      , resources =
          [ Resource
              "Curso completo no YouTube (Prof. Eduardo Tanaka)"
              "https://www.youtube.com/playlist?list=PLbQeIXJbBuGInjNk7tdUG6EiA3rDGVuBE"
          , Resource
              "Lei de Benefícios, Lei 8.213 (Normas.leg.br)"
              "https://normas.leg.br/?urn=urn:lex:br:federal:lei:1991-07-24;8213"
          , Resource
              "Lei de Custeio, Lei 8.212 (Normas.leg.br)"
              "https://normas.leg.br/?urn=urn:lex:br:federal:lei:1991-07-24;8212"
          , Resource
              "Reforma da Previdência, Emenda Constitucional 103 (Normas.leg.br)"
              "https://normas.leg.br/?urn=urn:lex:br:federal:emenda.constitucional:2019-11-12;103"
          ]
      , project =
          "Resolva 60 questões do Cebraspe de provas do INSS sobre segurados e benefícios. Depois monte uma tabela com carência, renda e regra de transição de cada aposentadoria."
      }
  ]

education :: [Topic]
education =
  [ Topic
      { slug = "didatica"
      , title = "Didática"
      , track = Education
      , prereqs = []
      , summary =
          "O que é ensinar e aprender, a relação pedagógica, o planejamento, as estratégias de ensino e a avaliação, como cobrados nas provas para professor e pedagogo."
      , goals =
          [ "Explicar o papel da didática e da relação entre professor, aluno e saber"
          , "Planejar aulas com objetivos, conteúdos, estratégias e recursos coerentes"
          , "Diferenciar avaliação diagnóstica, formativa e somativa"
          , "Resolver questões sobre planejamento, ensino e avaliação"
          ]
      , resources =
          [ Resource
              "Curso completo no YouTube (UNIVESP)"
              "https://www.youtube.com/playlist?list=PLxI8Can9yAHei7tKvUD6agO9yBYjfuzrA"
          , Resource
              "LDB atualizada, Lei 9.394 de 1996 (Câmara dos Deputados)"
              "https://www2.camara.leg.br/legin/fed/lei/1996/lei-9394-20-dezembro-1996-362578-normaatualizada-pl.html"
          , Resource
              "BNCC da Educação Infantil e do Ensino Fundamental em PDF (MEC)"
              "http://basenacionalcomum.mec.gov.br/images/BNCC_EI_EF_110518_versaofinal_site.pdf"
          ]
      , project =
          "Resolver cerca de 30 questões de didática em provas para professor da FGV ou do Cebraspe. Depois escrever um plano de aula completo, com objetivo, conteúdo, estratégia e avaliação."
      }
  , Topic
      { slug = "psicologia-educacao"
      , title = "Psicologia da Educação"
      , track = Education
      , prereqs = []
      , summary =
          "Como a criança se desenvolve e aprende segundo Piaget, Vygotsky e Wallon, com o papel da afetividade e do professor, tema certo nas provas para professor e pedagogo."
      , goals =
          [ "Comparar as teorias de Piaget, Vygotsky e Wallon"
          , "Relacionar desenvolvimento, aprendizagem e mediação docente"
          , "Explicar o papel da afetividade na sala de aula"
          , "Resolver questões sobre teorias da aprendizagem"
          ]
      , resources =
          [ Resource
              "Curso completo no YouTube (UNIVESP)"
              "https://www.youtube.com/playlist?list=PLxI8Can9yAHcHWGaIXTP48g6_VKEKf_do"
          , Resource
              "ECA atualizado, Lei 8.069 de 1990 (Câmara dos Deputados)"
              "https://www2.camara.leg.br/legin/fed/lei/1990/lei-8069-13-julho-1990-372211-normaatualizada-pl.html"
          , Resource
              "BNCC da Educação Infantil e do Ensino Fundamental em PDF (MEC)"
              "http://basenacionalcomum.mec.gov.br/images/BNCC_EI_EF_110518_versaofinal_site.pdf"
          ]
      , project =
          "Resolver cerca de 30 questões sobre Piaget, Vygotsky e Wallon em provas para professor da FGV ou do Cebraspe. Depois escrever um quadro comparativo dos três autores com um exemplo de sala de aula para cada um."
      }
  , Topic
      { slug = "curriculo-escolar"
      , title = "Currículo e Tendências Pedagógicas"
      , track = Education
      , prereqs = ["didatica"]
      , summary =
          "As teorias tradicionais, críticas e pós-críticas do currículo, as tendências pedagógicas, os documentos curriculares e o projeto político-pedagógico cobrados nas provas para professor e pedagogo."
      , goals =
          [ "Diferenciar teorias tradicionais, críticas e pós-críticas do currículo"
          , "Reconhecer as tendências pedagógicas e seus autores"
          , "Explicar o papel dos documentos curriculares e do projeto político-pedagógico"
          , "Resolver questões sobre currículo e tendências pedagógicas"
          ]
      , resources =
          [ Resource
              "Curso completo no YouTube (UNIVESP)"
              "https://www.youtube.com/playlist?list=PLxI8Can9yAHdOz83XuTSFkSWYi1YkpP8P"
          , Resource
              "BNCC da Educação Infantil e do Ensino Fundamental em PDF (MEC)"
              "http://basenacionalcomum.mec.gov.br/images/BNCC_EI_EF_110518_versaofinal_site.pdf"
          , Resource
              "LDB atualizada, Lei 9.394 de 1996 (Câmara dos Deputados)"
              "https://www2.camara.leg.br/legin/fed/lei/1996/lei-9394-20-dezembro-1996-362578-normaatualizada-pl.html"
          , Resource "Conselho Nacional de Educação (MEC)" "https://www.gov.br/mec/pt-br/cne"
          ]
      , project =
          "Resolver cerca de 30 questões sobre currículo e tendências pedagógicas em provas para professor da FGV ou do Cebraspe. Depois escrever uma tabela com cada tendência, o papel do professor, o papel do aluno e um autor de referência."
      }
  , Topic
      { slug = "legislacao-educacional"
      , title = "Legislação Educacional"
      , track = Education
      , prereqs = []
      , summary =
          "A LDB com as mudanças recentes, o ECA, a Lei Brasileira de Inclusão, as Diretrizes Curriculares, a BNCC e o novo Plano Nacional de Educação, a base legal das provas para professor e pedagogo."
      , goals =
          [ "Explicar a organização da educação nacional segundo a LDB"
          , "Reconhecer os direitos garantidos pelo ECA e pela Lei Brasileira de Inclusão"
          , "Diferenciar as Diretrizes Curriculares, a BNCC e o Plano Nacional de Educação"
          , "Resolver questões de legislação educacional com a lei atualizada"
          ]
      , resources =
          [ Resource
              "Curso completo no YouTube (Michelle Carvalho)"
              "https://www.youtube.com/playlist?list=PLzz4FSIJFAxtByDaWHqW9etadJJed7sL0"
          , Resource
              "LDB atualizada, Lei 9.394 de 1996 (Câmara dos Deputados)"
              "https://www2.camara.leg.br/legin/fed/lei/1996/lei-9394-20-dezembro-1996-362578-normaatualizada-pl.html"
          , Resource
              "ECA atualizado, Lei 8.069 de 1990 (Câmara dos Deputados)"
              "https://www2.camara.leg.br/legin/fed/lei/1990/lei-8069-13-julho-1990-372211-normaatualizada-pl.html"
          , Resource
              "Plano Nacional de Educação, Lei 15.388 de 2026 (Câmara dos Deputados)"
              "https://www2.camara.leg.br/legin/fed/lei/2026/lei-15388-14-abril-2026-798950-normaatualizada-pl.html"
          ]
      , project =
          "Resolver cerca de 30 questões de legislação em provas para professor da FGV ou do Cebraspe. Depois escrever um resumo de uma página da LDB com os deveres do Estado, as etapas da educação básica e a carga horária mínima."
      }
  , Topic
      { slug = "educacao-inclusiva"
      , title = "Educação Especial e Inclusiva"
      , track = Education
      , prereqs = ["didatica"]
      , summary =
          "A história e a legislação da inclusão, o atendimento educacional especializado, as dificuldades de aprendizagem e a acessibilidade na escola, como cobrados nas provas para professor e pedagogo."
      , goals =
          [ "Explicar a passagem da exclusão para a educação inclusiva"
          , "Reconhecer os direitos do estudante com deficiência e o papel do atendimento especializado"
          , "Planejar aulas e materiais acessíveis"
          , "Resolver questões sobre educação especial e inclusiva"
          ]
      , resources =
          [ Resource
              "Curso completo no YouTube (UNIVESP)"
              "https://www.youtube.com/playlist?list=PLxI8Can9yAHdNMHdD4vKxA8H97hdhP8VU"
          , Resource
              "Lei Brasileira de Inclusão atualizada, Lei 13.146 de 2015 (Câmara dos Deputados)"
              "https://www2.camara.leg.br/legin/fed/lei/2015/lei-13146-6-julho-2015-781174-normaatualizada-pl.html"
          , Resource
              "LDB atualizada, Lei 9.394 de 1996 (Câmara dos Deputados)"
              "https://www2.camara.leg.br/legin/fed/lei/1996/lei-9394-20-dezembro-1996-362578-normaatualizada-pl.html"
          ]
      , project =
          "Resolver cerca de 30 questões sobre educação especial e inclusiva em provas para professor da FGV ou do Cebraspe. Depois escrever a adaptação de uma atividade comum para um estudante com deficiência e explicar cada escolha."
      }
  , Topic
      { slug = "alfabetizacao-letramento"
      , title = "Alfabetização e Letramento"
      , track = Education
      , prereqs = ["psicologia-educacao"]
      , summary =
          "A psicogênese da língua escrita, a visão histórico-cultural, as contribuições da linguística, os métodos e a diferença entre alfabetizar e letrar, como cobrados nas provas para professor e pedagogo."
      , goals =
          [ "Explicar a psicogênese da língua escrita"
          , "Diferenciar alfabetização e letramento"
          , "Comparar perspectivas e métodos de alfabetização"
          , "Resolver questões sobre aquisição da leitura e da escrita"
          ]
      , resources =
          [ Resource
              "Curso completo no YouTube (UNIVESP)"
              "https://www.youtube.com/playlist?list=PLxI8Can9yAHfUxG3Wd0-0yV-8Sx7sKduc"
          , Resource
              "BNCC da Educação Infantil e do Ensino Fundamental em PDF (MEC)"
              "http://basenacionalcomum.mec.gov.br/images/BNCC_EI_EF_110518_versaofinal_site.pdf"
          , Resource
              "Compromisso Nacional Criança Alfabetizada (MEC)"
              "https://www.gov.br/mec/pt-br/crianca-alfabetizada"
          ]
      , project =
          "Resolver cerca de 30 questões sobre alfabetização e letramento em provas para professor da FGV ou do Cebraspe. Depois escrever uma sequência didática curta para uma turma de 1º ano a partir de uma parlenda."
      }
  , Topic
      { slug = "gestao-escolar"
      , title = "Gestão Escolar"
      , track = Education
      , prereqs = ["legislacao-educacional"]
      , summary =
          "As concepções de gestão, a gestão democrática e participativa, a formação docente, as avaliações em larga escala e os recursos da escola, como cobrados nas provas para professor, pedagogo e diretor."
      , goals =
          [ "Comparar as concepções de gestão escolar"
          , "Explicar a gestão democrática e os espaços de participação na escola"
          , "Interpretar indicadores educacionais e avaliações em larga escala"
          , "Resolver questões sobre gestão, formação docente e recursos da escola"
          ]
      , resources =
          [ Resource
              "Curso completo no YouTube (UNIVESP)"
              "https://www.youtube.com/playlist?list=PLxI8Can9yAHcr81PeRofmgvMw-3hx0r0F"
          , Resource
              "LDB atualizada, Lei 9.394 de 1996 (Câmara dos Deputados)"
              "https://www2.camara.leg.br/legin/fed/lei/1996/lei-9394-20-dezembro-1996-362578-normaatualizada-pl.html"
          , Resource
              "Ideb (Inep)"
              "https://www.gov.br/inep/pt-br/areas-de-atuacao/pesquisas-estatisticas-e-indicadores/ideb"
          , Resource
              "Programa Dinheiro Direto na Escola (FNDE)"
              "https://www.gov.br/fnde/pt-br/acesso-a-informacao/acoes-e-programas/programas/pdde"
          ]
      , project =
          "Resolver cerca de 30 questões sobre gestão escolar em provas para professor ou pedagogo da FGV ou do Cebraspe. Depois escrever um plano de ação de uma página para aumentar a participação das famílias no conselho escolar."
      }
  ]
