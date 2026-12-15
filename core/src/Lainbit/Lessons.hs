module Lainbit.Lessons
  ( lessonsOf
  ) where

import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map

import Lainbit.Roadmap (Lesson (..), Slug)

lessonsOf :: Slug -> [Lesson]
lessonsOf slug = Map.findWithDefault [] slug lessons

lessons :: Map Slug [Lesson]
lessons =
  Map.fromList
    [ ( "redacao-dissertacao"
      , [ Lesson "Débora Aladim" "Como fazer redação modelo ENEM" "https://www.youtube.com/watch?v=PYGzF4b0Kbk" 21
        , Lesson "Professora Pamba" "Estrutura da redação completa: Texto dissertativo - Aula 2" "https://www.youtube.com/watch?v=IWSpgkX79oE" 21
        , Lesson "Professor Noslen" "Como fazer introdução redação ENEM" "https://www.youtube.com/watch?v=WfP2bl5xb5E" 9
        , Lesson "Luma e Ponto" "Redação Dissertativo-Argumentativa passo a passo" "https://www.youtube.com/watch?v=8ezNML5T92Q" 8
        , Lesson "Curso Enem Gratuito" "Estrutura da redação do ENEM: que ordem seguir?" "https://www.youtube.com/watch?v=PFvHe7qzc-o" 9
        , Lesson "Professor Ferretto" "Entenda as 5 competências da redação do ENEM" "https://www.youtube.com/watch?v=xh2dZTWTOWo" 6
        , Lesson "Professor Noslen" "Dissertação-Argumentativa" "https://www.youtube.com/watch?v=nEImAvz96EI" 9
        , Lesson "Professor Noslen" "Entenda a estrutura da redação do ENEM" "https://www.youtube.com/watch?v=CjUCTZstyK8" 13
        , Lesson "Professor Noslen" "Tipos de Introdução para Redações Dissertativas · Argumentativas" "https://www.youtube.com/watch?v=m01EJtAnW3Q" 15
        ]
      )
    , ( "redacao-coesao"
      , [ Lesson "Professora Pamba" "Coesão e coerência: Aprenda agora - Aula 15" "https://www.youtube.com/watch?v=voO8FT-9q6Y" 29
        , Lesson "Professor Noslen" "Coesão e coerência" "https://www.youtube.com/watch?v=IIU6i3UXyi0" 5
        , Lesson "Luma e Ponto" "Nota máxima na competência 4! Coesão e coerência na redação ENEM 2026" "https://www.youtube.com/watch?v=mTpoEtaeb8o" 11
        , Lesson "Curso Enem Gratuito" "Técnicas de coesão na redação do ENEM: ligando os parágrafos" "https://www.youtube.com/watch?v=eITV7loenek" 11
        , Lesson "Descomplica" "Conectivos para a redação do ENEM: como garantir a nota máxima na competência 4" "https://www.youtube.com/watch?v=ay1YpMwMng4" 11
        , Lesson "Professora Pamba" "Quiz de conectivos com resolução comentada" "https://www.youtube.com/watch?v=rNZKU2yalkc" 15
        , Lesson "Professor Noslen" "Anáfora x Catáfora" "https://www.youtube.com/watch?v=iIQU2sb8GZU" 8
        , Lesson "Professor Noslen" "Paralelismo Sintático" "https://www.youtube.com/watch?v=lAPl67ZbAnQ" 12
        ]
      )
    , ( "redacao-repertorio"
      , [ Lesson "Débora Aladim" "5 filmes para citar em qualquer tema de redação!" "https://www.youtube.com/watch?v=g6jWfb-6T34" 10
        , Lesson "Professora Pamba" "Citação na redação: Como fazer? - Técnicas" "https://www.youtube.com/watch?v=RVj115UsBZw" 10
        , Lesson "Professor Noslen" "Repertório produtivo na redação do ENEM: Como amarrar ao tema?" "https://www.youtube.com/watch?v=C69nh5k77oQ" 32
        , Lesson "Luma e Ponto" "Repertórios por eixo temático para redação nota 1000 no ENEM 2026" "https://www.youtube.com/watch?v=AgsmYsZq2fU" 12
        , Lesson "Professor Ferretto" "Repertórios por eixo temático para a redação do ENEM 2026" "https://www.youtube.com/watch?v=iwlaFSpbLAM" 9
        , Lesson "Curso Enem Gratuito" "Repertório na redação: como usar" "https://www.youtube.com/watch?v=ki2zLqZqc7w" 8
        , Lesson "Professor Noslen" "Como adquirir repertório para a redação do ENEM?" "https://www.youtube.com/watch?v=3ateJmPqh80" 1
        , Lesson "Professor Noslen" "Faltou repertório coringa no ENEM?" "https://www.youtube.com/watch?v=29l3rTMunHQ" 8
        ]
      )
    , ( "redacao-intervencao"
      , [ Lesson "Professora Pamba" "O que fazer na conclusão da redação: Técnicas completas (concursos públicos, ENEM e vestibulares)" "https://www.youtube.com/watch?v=Xeo8_o_n-m0" 7
        , Lesson "Professor Noslen" "Proposta de intervenção do ENEM completa" "https://www.youtube.com/watch?v=1mlMoLJpZmM" 10
        , Lesson "Luma e Ponto" "Conclusão nota 1000 no ENEM" "https://www.youtube.com/watch?v=bU9Pd_SuUxU" 15
        , Lesson "Débora Aladim" "Agora ficou mais fácil finalizar sua redação do ENEM" "https://www.youtube.com/watch?v=tiXKhzhI3K0" 20
        , Lesson "Curso Enem Gratuito" "Como detalhar a proposta de intervenção" "https://www.youtube.com/watch?v=4hKqqyh9pqM" 10
        , Lesson "Descomplica" "200 pontos na proposta de intervenção" "https://www.youtube.com/watch?v=Zib3Xu75Dbo" 13
        , Lesson "Professor Noslen" "Competência 5 da Redação Enem" "https://www.youtube.com/watch?v=caiqJbCHni4" 16
        , Lesson "Professor Noslen" "Como fazer conclusão redação ENEM" "https://www.youtube.com/watch?v=LcTBcoKjk7U" 15
        ]
      )
    , ( "redacao-completa"
      , [ Lesson "Professora Pamba" "Aprenda a fazer uma redação nota 1000 em 1 vídeo: introdução, desenvolvimento e conclusão" "https://www.youtube.com/watch?v=BeLS-z-JKqY" 41
        , Lesson "Professor Noslen" "8 passos para uma Redação Nota 1000!" "https://www.youtube.com/watch?v=eI8R8Eyv9vQ" 10
        , Lesson "Luma e Ponto" "Aulão de redação ENEM 2026: Do zero à nota 1000" "https://www.youtube.com/watch?v=sHH_CMGRrqQ" 35
        , Lesson "Débora Aladim" "Como escrever redação sem saber nada sobre o tema" "https://www.youtube.com/watch?v=4abKDAVR06I" 16
        , Lesson "Professor Ferretto" "Tudo para ter 900+ na redação do ENEM 2026 (completo)" "https://www.youtube.com/watch?v=rdiBY_2puOc" 73
        , Lesson "Professor Noslen" "Competência 1 da Redação Enem" "https://www.youtube.com/watch?v=AMbFB_cFYek" 13
        , Lesson "Professor Noslen" "Gramática no Enem" "https://www.youtube.com/watch?v=X61lboe5_pM" 18
        , Lesson "Professor Noslen" "Dissertação argumentativa, Como fazer?" "https://www.youtube.com/watch?v=jN1PzHGxom0" 9
        , Lesson "Professor Noslen" "Como fazer desenvolvimento redação ENEM" "https://www.youtube.com/watch?v=tDwcYr_-j0g" 10
        , Lesson "Professor Noslen" "Como argumentar bem na sua redação do ENEM?" "https://www.youtube.com/watch?v=IGmZHrihXN8" 13
        ]
      )
    , ( "interpretacao-textos"
      , [ Lesson "Professor Noslen" "Compreensão e Interpretação de Texto – Revisão ENEM" "https://www.youtube.com/watch?v=XsN0e_xPyNI" 33
        , Lesson "Português com Letícia" "Interpretação de texto com questões do ENEM" "https://www.youtube.com/watch?v=7jzag7crug4" 20
        , Lesson "Descomplica" "Interpretação de Texto ENEM 2026: Questões de Linguagens do Fácil ao Difícil" "https://www.youtube.com/watch?v=y73i2mvW0JU" 60
        , Lesson "Professor Noslen" "ENEM: a diferença entre compreensão e interpretação de texto" "https://www.youtube.com/watch?v=K0CNZ4BUpfE" 27
        , Lesson "Professor Noslen" "Charge, cartum, tira e meme são textos?" "https://www.youtube.com/watch?v=i5NSReCImb4" 16
        , Lesson "Curso Enem Gratuito" "Interpretação de textos: Cortes dos aulões ENEM 2025" "https://www.youtube.com/watch?v=KurQS5Kfu04" 11
        , Lesson "Professor Noslen" "Interpretação vs Compreensão de texto" "https://www.youtube.com/watch?v=alAXSk8ly-o" 5
        , Lesson "Professor Noslen" "Pressupostos e Subentendidos" "https://www.youtube.com/watch?v=IRe1duamo0M" 11
        ]
      )
    , ( "generos-textuais"
      , [ Lesson "Professor Noslen" "Tipos e Gêneros Textuais – Revisão ENEM com Prof. Noslen" "https://www.youtube.com/watch?v=51Vj6uzsdaA" 34
        , Lesson "Português com Letícia" "Questões de tipos e gêneros textuais" "https://www.youtube.com/watch?v=27emEPrXi44" 17
        , Lesson "Lauro Interpreta" "Sempre cai no ENEM: Características dos gêneros textuais" "https://www.youtube.com/watch?v=mFYcqZMD8KM" 13
        , Lesson "Descomplica" "Gêneros Textuais" "https://www.youtube.com/watch?v=d5ksTAZNJIg" 8
        , Lesson "Curso Enem Gratuito" "Textos multimodais: Resumo de português para o ENEM" "https://www.youtube.com/watch?v=p9F3q2VR2jM" 11
        ]
      )
    , ( "funcoes-figuras"
      , [ Lesson "Professor Noslen" "Funções da Linguagem – Revisão ENEM com Prof. Noslen" "https://www.youtube.com/watch?v=d6kS7zj8p2Q" 52
        , Lesson "Português com Letícia" "Figuras de linguagem" "https://www.youtube.com/watch?v=DZq92F2xg6c" 11
        , Lesson "Lauro Interpreta" "Multiverso Linguagens - Conheça as funções da linguagem (parte 1)" "https://www.youtube.com/watch?v=uXjDHL2pcBg" 15
        , Lesson "Descomplica" "Funções da linguagem - Resumo para provas e concursos" "https://www.youtube.com/watch?v=Fed2zHk7Ja0" 4
        , Lesson "Curso Enem Gratuito" "Funções da linguagem: Cortes dos aulões ENEM 2025" "https://www.youtube.com/watch?v=9mbroHjR1qY" 10
        , Lesson "Curso Enem Gratuito" "Figuras de linguagem: Resumo para o ENEM" "https://www.youtube.com/watch?v=wp0yyCn4WHI" 13
        , Lesson "Professor Noslen" "Funções da Linguagem · Metalinguagem, Fática e Poética" "https://www.youtube.com/watch?v=iwyZbcC9pU0" 8
        , Lesson "Professor Noslen" "Gêneros Textuais" "https://www.youtube.com/watch?v=Ucjv4LT8CSg" 12
        , Lesson "Professor Noslen" "Charge, Cartum, Tira e meme são textos?" "https://www.youtube.com/watch?v=i5NSReCImb4" 16
        , Lesson "Professor Noslen" "Passo a passo para entender as figuras de linguagem!" "https://www.youtube.com/watch?v=n0e75nRstcU" 15
        , Lesson "Professor Noslen" "Figuras de Linguagem · Aula 02" "https://www.youtube.com/watch?v=Hi-2LNNg4SE" 13
        , Lesson "Professor Noslen" "Resolvendo questões de figuras de linguagem" "https://www.youtube.com/watch?v=glPhVO3NbM4" 12
        ]
      )
    , ( "variacao-linguistica"
      , [ Lesson "Professor Noslen" "Variação Linguística Exercícios" "https://www.youtube.com/watch?v=_uUCIUQmlHQ" 10
        , Lesson "Português com Letícia" "Variação linguística: Histórica, regional, social e estilística" "https://www.youtube.com/watch?v=OWkrebsp8Ng" 11
        , Lesson "Descomplica" "Variação Linguística" "https://www.youtube.com/watch?v=6l4hMURDjvk" 4
        , Lesson "Curso Enem Gratuito" "Variação linguística: Cortes dos aulões ENEM 2025" "https://www.youtube.com/watch?v=l4zA0CAy4bM" 10
        , Lesson "Proenem" "Resumão: Variação linguística" "https://www.youtube.com/watch?v=omB93c3MJnA" 11
        , Lesson "Curso Enem Gratuito" "Conjunções e locuções conjuntivas (coesão): Resumo para o ENEM" "https://www.youtube.com/watch?v=dgIefk0zJ4E" 12
        ]
      )
    , ( "literatura-brasileira"
      , [ Lesson "Professor Noslen" "Introdução à Literatura - Linha do Tempo das Escolas Literárias" "https://www.youtube.com/watch?v=WGZFBePibF0" 22
        , Lesson "Descomplica" "500 anos de literatura: Uma super linha do tempo!" "https://www.youtube.com/watch?v=phBpDbJ6uwI" 19
        , Lesson "Literatura com Alencar" "O que são e quais são as escolas literárias? Resumo da linha do tempo" "https://www.youtube.com/watch?v=4DyqFAIUHg4" 8
        , Lesson "Professor Noslen" "As 5 principais escolas literárias que caem no ENEM" "https://www.youtube.com/watch?v=nzNytK7yVD4" 15
        , Lesson "Curso Enem Gratuito" "Primeira fase do Modernismo no Brasil" "https://www.youtube.com/watch?v=0mHFkR4ccig" 12
        , Lesson "Curso Enem Gratuito" "2ª e 3ª fase do Modernismo: Cortes dos aulões ENEM 2025" "https://www.youtube.com/watch?v=Iv56CJBtip4" 11
        , Lesson "Professor Noslen" "Trovadorismo · Contexto Histórico" "https://www.youtube.com/watch?v=N8aCwmWgVyA" 13
        , Lesson "Professor Noslen" "Barroco no Brasil" "https://www.youtube.com/watch?v=1FN2jCxgnt0" 12
        , Lesson "Professor Noslen" "Arcadismo no Brasil" "https://www.youtube.com/watch?v=-ko2O_3gijM" 15
        , Lesson "Professor Noslen" "Romantismo · Contexto Histórico" "https://www.youtube.com/watch?v=PyUy_9mKGCk" 13
        , Lesson "Professor Noslen" "Romantismo Brasil · Poesia" "https://www.youtube.com/watch?v=M7okFxuX8fM" 20
        , Lesson "Professor Noslen" "Romantismo Brasil · Prosa" "https://www.youtube.com/watch?v=HoaCn9VnY2w" 20
        , Lesson "Professor Noslen" "Realismo Brasil" "https://www.youtube.com/watch?v=iCXp_ic4p_E" 18
        , Lesson "Professor Noslen" "Naturalismo Brasil" "https://www.youtube.com/watch?v=0ca0bBqnxE4" 9
        , Lesson "Professor Noslen" "Parnasianismo Brasil" "https://www.youtube.com/watch?v=JKmrUc1PhuE" 11
        , Lesson "Professor Noslen" "Simbolismo Brasil" "https://www.youtube.com/watch?v=rVjVUTXHocQ" 12
        , Lesson "Professor Noslen" "Pré-Modernismo" "https://www.youtube.com/watch?v=UBxq1C4jVLE" 12
        , Lesson "Professor Noslen" "Modernismo 1ª geração" "https://www.youtube.com/watch?v=WmOICqpg4Rg" 15
        , Lesson "Professor Noslen" "Modernismo 2ª Geração (Poesia)" "https://www.youtube.com/watch?v=PyojY1qM9pU" 9
        , Lesson "Professor Noslen" "Literatura Contemporânea" "https://www.youtube.com/watch?v=dWmGwQCl32s" 15
        ]
      )
    , ( "artes-vanguardas"
      , [ Lesson "Professor Noslen" "Vanguardas Europeias" "https://www.youtube.com/watch?v=3xUjHZO0yXw" 28
        , Lesson "Descomplica" "Semana de arte moderna" "https://www.youtube.com/watch?v=02n2j7vRMuE" 5
        , Lesson "Literatura com Alencar" "O melhor vídeo sobre a semana de arte moderna que você verá!" "https://www.youtube.com/watch?v=Ya6ZO3oABUs" 13
        , Lesson "Curso Enem Gratuito" "Vanguardas europeias: O que são, características, obras" "https://www.youtube.com/watch?v=9JsuhknzdWs" 8
        , Lesson "Curso Enem Gratuito" "A Semana de Arte Moderna de 1922" "https://www.youtube.com/watch?v=7visAtzgZpM" 12
        ]
      )
    , ( "praticas-corporais"
      , [ Lesson "Curso Enem Gratuito" "A importância da atividade física" "https://www.youtube.com/watch?v=Sp-wY8ZbwS8" 11
        , Lesson "Kultivi" "Educação Física no ENEM: Danças I" "https://www.youtube.com/watch?v=-ULf1Isyy9M" 32
        , Lesson "Kultivi" "Educação Física no ENEM: Lutas" "https://www.youtube.com/watch?v=Be4taBYyrFA" 32
        , Lesson "Kultivi" "Educação Física no ENEM: Jogos I" "https://www.youtube.com/watch?v=UEWNxk0IylU" 32
        , Lesson "Kultivi" "Educação Física no ENEM: Padrão estético contemporâneo" "https://www.youtube.com/watch?v=MZ9vaoQfrZ0" 32
        , Lesson "Professor Noslen" "Respondendo o ENEM: Educação Física" "https://www.youtube.com/watch?v=FpWId03667E" 28
        ]
      )
    , ( "lingua-estrangeira"
      , [ Lesson "Professor Noslen" "Respondendo o ENEM - Inglês" "https://www.youtube.com/watch?v=v6aSkZNgMKY" 23
        , Lesson "Let's Go English" "Linking words: Because, however, although, since, so" "https://www.youtube.com/watch?v=aSayo14yYmw" 13
        , Lesson "Curso Enem Gratuito" "Como interpretar e resolver questões de inglês no ENEM" "https://www.youtube.com/watch?v=0Rxrvt34Rm8" 8
        , Lesson "Curso Enem Gratuito" "Aulão de inglês para o ENEM: Temas e técnicas essenciais" "https://www.youtube.com/watch?v=2mXyS6VFJh4" 25
        , Lesson "Professor Noslen" "Falsos cognatos: como não cair nessas pegadinhas na prova do ENEM" "https://www.youtube.com/watch?v=kgLfmFz2n0s" 9
        , Lesson "Curso Enem Gratuito" "Como usar skimming e scanning no ENEM: Interpretação de textos em inglês" "https://www.youtube.com/watch?v=YvmH7tTcDY4" 10
        , Lesson "Mairo Vergara" "Como não traduzir mentalmente no inglês" "https://www.youtube.com/watch?v=9CMcO-d54M8" 13
        , Lesson "Mairo Vergara" "A maneira mais fácil de montar frases em inglês" "https://www.youtube.com/watch?v=ZwwLcjoMlhg" 11
        , Lesson "Mairo Vergara" "Falsos cognatos em inglês · Vídeo 01" "https://www.youtube.com/watch?v=K8h7KVOKOPE" 1
        , Lesson "Mairo Vergara" "Falsos cognatos em inglês" "https://www.youtube.com/watch?v=tm146KlVzJw" 1
        , Lesson "Mairo Vergara" "Falsos cognatos em inglês que enganam todo mundo!" "https://www.youtube.com/watch?v=mlNIlqQUL3o" 1
        , Lesson "Mairo Vergara" "Present Perfect · Aprenda de vez essa joça" "https://www.youtube.com/watch?v=eIANSjdB53k" 8
        , Lesson "Mairo Vergara" "Verbos modais em inglês · Explicação fácil e rápida!" "https://www.youtube.com/watch?v=KNKl_xfdyJg" 16
        , Lesson "Mairo Vergara" "Voz ativa e voz passiva em inglês · Explicação completa + material de estudos gratuito!" "https://www.youtube.com/watch?v=VOMr4JRoJvc" 23
        ]
      )
    , ( "matematica-basica"
      , [ Lesson "Professor Ferretto" "Adição e subtração: Aprenda matemática do zero" "https://www.youtube.com/watch?v=e78_5WIssSU" 18
        , Lesson "Matemática Rio" "Divisão, algoritmo da divisão, divisão com números decimais" "https://www.youtube.com/watch?v=CW4j9TWqbhk" 17
        , Lesson "Gis com Giz" "Equação do 1º grau: Resolução de exercícios" "https://www.youtube.com/watch?v=j6dy4VrsFvA" 26
        , Lesson "Equaciona com Paulo Pereira" "Nunca mais erre frações" "https://www.youtube.com/watch?v=OGFpQuOLTFU" 6
        , Lesson "Professor Ferretto" "Frações (parte 2): Operações básicas" "https://www.youtube.com/watch?v=SgJpB78R7x0" 17
        , Lesson "Professor Ferretto" "Sistema métrico decimal: Transformação de unidades" "https://www.youtube.com/watch?v=epFmO0M8gDk" 26
        , Lesson "Professor Ferretto" "Conjuntos Numéricos: Números Naturais e Inteiros (Aula 1 de 4)" "https://www.youtube.com/watch?v=Y_mYgLkuEl4" 15
        , Lesson "Professor Ferretto" "Ferretto Prepara Conjuntos Numéricos (Replay)" "https://www.youtube.com/watch?v=A8rEk8cqsnM" 54
        , Lesson "Professor Ferretto" "Potenciação: Definição e Propriedades · Matemática Básica · Aula 6" "https://www.youtube.com/watch?v=4Vfw1XiHTpM" 34
        , Lesson "Professor Ferretto" "Radiciação: Definição e Propriedades · Matemática Básica · Aula 7" "https://www.youtube.com/watch?v=QmIjZgKhAEo" 37
        , Lesson "Professor Ferretto" "Produtos notáveis: Principais Casos · Matemática Básica · Aula 9" "https://www.youtube.com/watch?v=_3YQvVKbqn0" 20
        , Lesson "Professor Ferretto" "Fatoração de expressões algébricas: Simplificação de Frações · Matemática Básica · Aula 10" "https://www.youtube.com/watch?v=3amBZupsIdc" 28
        , Lesson "Professor Ferretto" "Equação do 1º grau: Teoria e Interpretação · Matemática Básica · Aula 14" "https://www.youtube.com/watch?v=Tu08PYjt-2Q" 29
        , Lesson "Professor Ferretto" "Inequação do Primeiro Grau: Conceitos Iniciais (Aula 1 de 4)" "https://www.youtube.com/watch?v=LsX-0I5w9UE" 17
        , Lesson "Professor Ferretto" "Equação do 2º grau (Parte 1): Bhaskara e Soma e Produto · Matemática Básica · Aula 16" "https://www.youtube.com/watch?v=toAaUBwitFE" 28
        , Lesson "Professor Ferretto" "Equação do 2º grau (Parte 2): Bhaskara e Soma e Produto · Matemática Básica · Aula 17" "https://www.youtube.com/watch?v=qYQllsg8ka8" 34
        ]
      )
    , ( "razao-porcentagem"
      , [ Lesson "Professor Ferretto" "Razão e proporção: Propriedades e conceitos" "https://www.youtube.com/watch?v=uIulBEk8gcM" 23
        , Lesson "Matemática Rio" "Razão, Proporção, Regra de Três e Porcentagem na Prova de Matemática do Encceja (Aula 4 de 5)" "https://www.youtube.com/watch?v=_QEsLci2UOo" 26
        , Lesson "Gis com Giz" "Razão e proporção" "https://www.youtube.com/watch?v=Kf_YzZ0CnIs" 18
        , Lesson "Equaciona com Paulo Pereira" "Razão e proporção" "https://www.youtube.com/watch?v=zXtC6PgE9uc" 17
        , Lesson "Professor Ferretto" "Regra de três composta: Macete matador" "https://www.youtube.com/watch?v=buYey1YGJhA" 25
        , Lesson "Professor Ferretto" "Aumentos e descontos: Matemática comercial e financeira (Aula 1)" "https://www.youtube.com/watch?v=NWXIZ9fmRMs" 17
        , Lesson "Professor Ferretto" "Regra de três simples: Grandezas Proporcionais · Matemática Básica · Aula 26" "https://www.youtube.com/watch?v=alLifth7gxE" 17
        , Lesson "Professor Ferretto" "Porcentagem: Teoria e Exemplos · Matemática Básica · Aula 29" "https://www.youtube.com/watch?v=CERiIwParX4" 39
        , Lesson "Professor Ferretto" "Juros simples: Teoria e Exemplos · Matemática Básica · Aula 30" "https://www.youtube.com/watch?v=N27xZJj1m-4" 25
        , Lesson "Professor Ferretto" "Juros compostos: Definição, Aplicação e Propriedades · Matemática Básica · Aula 31" "https://www.youtube.com/watch?v=790S9GR5bWU" 28
        ]
      )
    , ( "funcoes-graficos"
      , [ Lesson "Professor Ferretto" "Função do Primeiro Grau (Função Afim): Conceitos Iniciais (Aula 1 de 9)" "https://www.youtube.com/watch?v=hdMFlAv5GkU" 12
        , Lesson "Matemática Rio" "Função do Primeiro Grau: Introdução detalhada (Aula 1 de 6)" "https://www.youtube.com/watch?v=9yH6zCAgHmw" 49
        , Lesson "Equaciona com Paulo Pereira" "Função do 1º grau: Definição e gráfico" "https://www.youtube.com/watch?v=R8UZRBFWJXY" 12
        , Lesson "Gis com Giz" "Função do 1º grau: Função afim (Aula 1)" "https://www.youtube.com/watch?v=KbvcwmMnv7c" 29
        , Lesson "Professor Ferretto" "Função do Segundo Grau: Conceitos iniciais (Aula 1 de 9)" "https://www.youtube.com/watch?v=Z5aVW_Zgifk" 14
        , Lesson "Gis com Giz" "Resumão de função quadrática" "https://www.youtube.com/watch?v=hiuIUHRwI_o" 13
        , Lesson "Professor Ferretto" "Funções: Noções Básicas (Aula 1 de 15)" "https://www.youtube.com/watch?v=SPZqQ5qn3P0" 28
        , Lesson "Professor Ferretto" "ENEM 2020 · Aula" "https://www.youtube.com/watch?v=hvuFvG24FdQ" 76
        , Lesson "Professor Ferretto" "Ferretto Prepara Função Quadrática (Replay)" "https://www.youtube.com/watch?v=LvuwG4kEMZQ" 52
        , Lesson "Professor Ferretto" "Função Modular: Módulo de um Número Real (Aula 1 de 5)" "https://www.youtube.com/watch?v=sXFdCZXzRT8" 27
        , Lesson "Professor Ferretto" "Funções: Função Composta (Composição de Funções) (Aula 14 de 15)" "https://www.youtube.com/watch?v=V9yhPL87lGs" 24
        , Lesson "Professor Ferretto" "Funções: Função Inversa (Aula 15 de 15)" "https://www.youtube.com/watch?v=k-BPycvaZLA" 18
        ]
      )
    , ( "exponencial-logaritmo"
      , [ Lesson "Matemática Rio" "Logaritmos e potências: Qual a relação?" "https://www.youtube.com/watch?v=WCt4JGqHy18" 48
        , Lesson "Gis com Giz" "Equação exponencial" "https://www.youtube.com/watch?v=7EPKmS68KT0" 23
        , Lesson "Professor Ferretto" "Logaritmo: Introdução (Aula 1 de 14)" "https://www.youtube.com/watch?v=esdFuyG7zGs" 19
        , Lesson "Equaciona com Paulo Pereira" "Função exponencial: Definição e gráfico" "https://www.youtube.com/watch?v=3lR3guqfbUg" 11
        , Lesson "Professor Ferretto" "Logaritmo: Propriedades operatórias (Aula 5 de 14)" "https://www.youtube.com/watch?v=3gNGS4vzM_o" 29
        , Lesson "Professor Ferretto" "Juros compostos: Matemática comercial e financeira (Aula 5)" "https://www.youtube.com/watch?v=Riz-ii6WZKE" 18
        , Lesson "Professor Ferretto" "Função Exponencial: Revisão de Potenciação (Aula 1 de 7)" "https://www.youtube.com/watch?v=n5NRv2cWQIg" 29
        , Lesson "Professor Ferretto" "Ferretto Prepara Função Exponencial (Replay)" "https://www.youtube.com/watch?v=TTzCRMqadSk" 38
        , Lesson "Professor Ferretto" "Ferretto Prepara Logaritmos (Replay)" "https://www.youtube.com/watch?v=57GCmhQiriE" 44
        , Lesson "Professor Ferretto" "Função Logarítmica e Gráfico (Aula 11 de 14)" "https://www.youtube.com/watch?v=MkgfW2MMnHc" 29
        , Lesson "Professor Ferretto" "Inequações Logarítmicas (Aula 14 de 14)" "https://www.youtube.com/watch?v=Fdbc8x0bUT0" 44
        ]
      )
    , ( "sequencias"
      , [ Lesson "Professor Ferretto" "Progressão Aritmética PA: Introdução (aula 1 de 6)" "https://www.youtube.com/watch?v=TC2HcZV3mGo" 11
        , Lesson "Matemática Rio" "Progressão Aritmética PA" "https://www.youtube.com/watch?v=XeIohrmZtbA" 20
        , Lesson "Gis com Giz" "Progressão aritmética: Termos e razão de uma PA" "https://www.youtube.com/watch?v=waIXJzREyw8" 13
        , Lesson "Equaciona com Paulo Pereira" "P.A. Progressão aritmética: Conceitos iniciais" "https://www.youtube.com/watch?v=QE3GieQD-Ps" 5
        , Lesson "Professor Ferretto" "Progressão Geométrica PG: Termo geral (Aula 2 de 8)" "https://www.youtube.com/watch?v=0rRuhofRVuU" 15
        , Lesson "Equaciona com Paulo Pereira" "P.A. Progressão aritmética: Soma dos N primeiros termos" "https://www.youtube.com/watch?v=zgT8oQlUtZ8" 9
        , Lesson "Professor Ferretto" "Ferretto Prepara Progressão Aritmética (Replay)" "https://www.youtube.com/watch?v=c6YDcILFFDM" 46
        , Lesson "Professor Ferretto" "Progressão Geométrica PG: Introdução (Aula 1 de 8)" "https://www.youtube.com/watch?v=Jad_XG9bDCE" 17
        , Lesson "Professor Ferretto" "Progressão Geométrica PG: Soma dos Termos de uma PG Infinita (Aula 7 de 8)" "https://www.youtube.com/watch?v=N_EatIhGANo" 28
        ]
      )
    , ( "geometria"
      , [ Lesson "Professor Ferretto" "Geometria Plana: Área de triângulos" "https://www.youtube.com/watch?v=XlJEpO0K4b0" 37
        , Lesson "Gis com Giz" "Área de figuras planas" "https://www.youtube.com/watch?v=oQtjuoApc7c" 7
        , Lesson "Equaciona com Paulo Pereira" "Área do círculo e de suas partes" "https://www.youtube.com/watch?v=M2BTPluvjBQ" 15
        , Lesson "Matemática Rio" "Perímetro e área dos triângulos, com fórmulas" "https://www.youtube.com/watch?v=JPW5Fh7sNuU" 10
        , Lesson "Professor Ferretto" "Geometria Plana: Semelhança de triângulos (Aula 9)" "https://www.youtube.com/watch?v=LxFlnxS6iMg" 41
        , Lesson "Matemática Rio" "Teorema de Pitágoras com exemplos e exercícios" "https://www.youtube.com/watch?v=JcX2mtRDtCc" 10
        , Lesson "Professor Ferretto" "Geometria Plana: Introdução · Ângulos (Aula 1)" "https://www.youtube.com/watch?v=0CnUdzmpO8E" 35
        , Lesson "Professor Ferretto" "Geometria Plana: Polígonos (Aula 3)" "https://www.youtube.com/watch?v=cooNCC78aBI" 25
        , Lesson "Professor Ferretto" "Geometria Plana: Triângulo Retângulo · Relações Métricas (Aula 10)" "https://www.youtube.com/watch?v=f4JBVvr72MQ" 40
        , Lesson "Professor Ferretto" "Geometria Plana: Pontos Notáveis do Triângulo (Aula 7)" "https://www.youtube.com/watch?v=dAZ-mUZbA-A" 33
        , Lesson "Professor Ferretto" "Geometria Plana: Ângulos na Circunferência · Parte 1 (Aula 23)" "https://www.youtube.com/watch?v=NKEPE99XOkQ" 27
        , Lesson "Professor Ferretto" "Geometria Plana: Ângulos na Circunferência · Parte 2 (Aula 24)" "https://www.youtube.com/watch?v=JphuTOv_kE8" 31
        , Lesson "Professor Ferretto" "Geometria Plana: Circunferência · Potência de Ponto (Aula 22)" "https://www.youtube.com/watch?v=qKyE7Q8rr1I" 23
        , Lesson "Professor Ferretto" "Ferretto Prepara Geometria Plana (Replay)" "https://www.youtube.com/watch?v=Xff30CYiCk4" 58
        , Lesson "Professor Ferretto" "ENEM 2020 · Aula" "https://www.youtube.com/watch?v=obCjrsfuBJ0" 55
        ]
      )
    , ( "geometria-espacial"
      , [ Lesson "Professor Ferretto" "Sólidos de Revolução - Geometria Espacial" "https://www.youtube.com/watch?v=GMWEiRH0PLI" 35
        , Lesson "Matemática Rio" "Introdução à Geometria Espacial - Sólidos Geométricos e Planificação" "https://www.youtube.com/watch?v=K4ErqN8fMSU" 16
        , Lesson "Gis com Giz" "Volume de sólidos geométricos - Prisma, paralelepípedo, cubo, pirâmide, cilindro e esfera" "https://www.youtube.com/watch?v=RGlCdaZJrI4" 22
        , Lesson "Equaciona com Paulo Pereira" "Prismas: Áreas e volumes (aula 7/16)" "https://www.youtube.com/watch?v=_sKcgx590J4" 10
        , Lesson "Professor Ferretto" "Cilindros: Geometria espacial" "https://www.youtube.com/watch?v=DR2WZkAQmG4" 23
        , Lesson "Equaciona com Paulo Pereira" "Pirâmide" "https://www.youtube.com/watch?v=U2Ip283DZiM" 15
        , Lesson "Curso Enem Gratuito" "Projeção ortogonal: o que é e exemplos" "https://www.youtube.com/watch?v=dub7K_ialEc" 5
        , Lesson "Professor Ferretto" "Ferretto Prepara Geometria Espacial (Replay)" "https://www.youtube.com/watch?v=n_ahun94Wgw" 44
        , Lesson "Professor Ferretto" "ENEM 2020 · Aula" "https://www.youtube.com/watch?v=0m9jKXagtD4" 49
        , Lesson "Professor Ferretto" "Questão 1" "https://www.youtube.com/watch?v=-aSbITXntMA" 10
        , Lesson "Equaciona com Paulo Pereira" "Cone (Aula 12/16)" "https://www.youtube.com/watch?v=RJSBvqVWHJo" 13
        , Lesson "Equaciona com Paulo Pereira" "Esfera: Definição, Elementos, Seção esférica, Área e Volume (Aula 13/16)" "https://www.youtube.com/watch?v=4mEqtfBXrl8" 13
        , Lesson "Professor Ferretto" "Troncos (Replay)" "https://www.youtube.com/watch?v=0LbsSk94y84" 40
        ]
      )
    , ( "trigonometria"
      , [ Lesson "Professor Ferretto" "A Circunferência Trigonométrica" "https://www.youtube.com/watch?v=dId25BOgIjg" 35
        , Lesson "Matemática Rio" "Como visualizar as razões trigonométricas seno, cosseno e tangente? Prancha trigonométrica" "https://www.youtube.com/watch?v=ROlURnNkESs" 8
        , Lesson "Gis com Giz" "Seno, cosseno e tangente - Trigonometria no triângulo retângulo" "https://www.youtube.com/watch?v=D-E_A04ReTE" 29
        , Lesson "Equaciona com Paulo Pereira" "Razões Trigonométricas (seno, cosseno e tangente) - Trigonometria no Triângulo Retângulo" "https://www.youtube.com/watch?v=4sTUs4ll3dI" 14
        , Lesson "Curso Enem Gratuito" "Trigonometria básica: Como calcular seno, cosseno e tangente" "https://www.youtube.com/watch?v=RboLUMemZig" 14
        , Lesson "Professor Ferretto" "Função seno: Trigonometria (Aula 7)" "https://www.youtube.com/watch?v=xoRdCL86yl4" 40
        , Lesson "Professor Ferretto" "Ferretto Prepara Triângulo retângulo (Replay)" "https://www.youtube.com/watch?v=4iBoFDSyVaM" 41
        , Lesson "Professor Ferretto" "Razões Trigonométricas na Circunferência · Trigonometria: Aula 02" "https://www.youtube.com/watch?v=RJGs8uCj8XQ" 50
        , Lesson "Equaciona com Paulo Pereira" "Circunferência trigonométrica (Aula 2/24)" "https://www.youtube.com/watch?v=8gwCPpp_Ujo" 10
        , Lesson "Professor Ferretto" "ENEM 2020 · Aula" "https://www.youtube.com/watch?v=n4g7t_znphc" 99
        , Lesson "Equaciona com Paulo Pereira" "Fórmulas de adição de arcos (Aula 17/24)" "https://www.youtube.com/watch?v=99J5IHR-Ld0" 9
        , Lesson "Equaciona com Paulo Pereira" "Fórmulas do arco duplo (Dedução a partir das fórmulas de adição de arcos) (Aula 19/24)" "https://www.youtube.com/watch?v=390o5Dzzy9E" 10
        , Lesson "Equaciona com Paulo Pereira" "Arco duplo (Exercícios) (Aula 20/24)" "https://www.youtube.com/watch?v=gfwxZV5YdsI" 9
        , Lesson "Professor Ferretto" "ENEM 2020 · Aula" "https://www.youtube.com/watch?v=svXpzkht0bA" 84
        , Lesson "Professor Ferretto" "ENEM 2020 · Aula" "https://www.youtube.com/watch?v=qZtwJEhjg_4" 93
        ]
      )
    , ( "geometria-analitica"
      , [ Lesson "Gis com Giz" "Distância entre dois pontos" "https://www.youtube.com/watch?v=C2vQ9pMkvpU" 43
        , Lesson "Professor Ferretto" "Distância entre dois pontos (Aula 1)" "https://www.youtube.com/watch?v=n-LPGXyuWFA" 35
        , Lesson "Matemática Rio" "Equação da reta" "https://www.youtube.com/watch?v=Mxg8ChbJhKk" 10
        , Lesson "Equaciona com Paulo Pereira" "Distância entre dois pontos: Exemplos e dedução da fórmula" "https://www.youtube.com/watch?v=ZJ5Aqwcx9f4" 9
        , Lesson "Professor Ferretto" "Equação reduzida da reta: Geometria Analítica (Aula 5)" "https://www.youtube.com/watch?v=Q160528POy8" 38
        , Lesson "Equaciona com Paulo Pereira" "Geometria Analítica: Equação reduzida da circunferência" "https://www.youtube.com/watch?v=p93CirSoL8A" 6
        , Lesson "Professor Ferretto" "ENEM 2020 · Aula" "https://www.youtube.com/watch?v=OD60q9DcLy8" 59
        , Lesson "Professor Ferretto" "ENEM 2020 · Aula" "https://www.youtube.com/watch?v=XDS75rMyRTA" 46
        , Lesson "Professor Ferretto" "ENEM 2020 · Aula" "https://www.youtube.com/watch?v=0P24QPOvEMA" 53
        , Lesson "Equaciona com Paulo Pereira" "G. A. distância entre ponto e reta (Com exemplos)" "https://www.youtube.com/watch?v=FSfwY1fM4EI" 10
        , Lesson "Equaciona com Paulo Pereira" "G. A. equação geral da circunferência (C/ Macete)" "https://www.youtube.com/watch?v=tu81HCPl4mU" 8
        , Lesson "Equaciona com Paulo Pereira" "Elipse · Cônicas" "https://www.youtube.com/watch?v=AQV5O0Go_YE" 24
        , Lesson "Equaciona com Paulo Pereira" "Hipérbole · Cônicas" "https://www.youtube.com/watch?v=9xoLazPxV6w" 18
        , Lesson "Equaciona com Paulo Pereira" "Parábola · Cônicas" "https://www.youtube.com/watch?v=mCcmt5RyfNI" 10
        ]
      )
    , ( "estatistica-probabilidade"
      , [ Lesson "Professor Ferretto" "Estatística - Média, Moda e Mediana" "https://www.youtube.com/watch?v=2KjlM-5FVqA" 4
        , Lesson "Matemática Rio" "Estatística (média, moda, mediana e desvio padrão) no ENEM: 5 questões" "https://www.youtube.com/watch?v=1m6EQdzvKbU" 63
        , Lesson "Gis com Giz" "Média, moda e mediana" "https://www.youtube.com/watch?v=GIzwKJL33_g" 11
        , Lesson "Equaciona com Paulo Pereira" "Noções de estatística: Moda, média e mediana" "https://www.youtube.com/watch?v=2r2NG_sXMWU" 14
        , Lesson "Equaciona com Paulo Pereira" "Noções de estatística: Variância e desvio padrão" "https://www.youtube.com/watch?v=okczT8W1fag" 11
        , Lesson "Equaciona com Paulo Pereira" "Noções de estatística: Gráfico de setores" "https://www.youtube.com/watch?v=i8dDBLSQc6U" 7
        , Lesson "Professor Ferretto" "Ferretto Prepara Estatística (Replay)" "https://www.youtube.com/watch?v=Iq1TputJKnE" 55
        , Lesson "Professor Ferretto" "Questão 12" "https://www.youtube.com/watch?v=HnvMSaLpmIU" 10
        ]
      )
    , ( "contagem-probabilidade"
      , [ Lesson "Professor Ferretto" "PFC: Princípio fundamental da Contagem" "https://www.youtube.com/watch?v=7znzVE_iL8s" 34
        , Lesson "Matemática Rio" "Análise combinatória, probabilidade e escala: Revisão" "https://www.youtube.com/watch?v=l1S0JYZze4w" 34
        , Lesson "Gis com Giz" "Arranjo e combinação simples - Qual utilizar? Aprenda rápido - Análise combinatória" "https://www.youtube.com/watch?v=EHxu9xWctJc" 8
        , Lesson "Equaciona com Paulo Pereira" "Probabilidade: Conceitos básicos" "https://www.youtube.com/watch?v=8g571hUvgeo" 13
        , Lesson "Professor Ferretto" "Combinação: Análise combinatória" "https://www.youtube.com/watch?v=iOYvp-Hfmyw" 39
        , Lesson "Equaciona com Paulo Pereira" "Produto de probabilidades" "https://www.youtube.com/watch?v=VifuLscFmV0" 13
        , Lesson "Professor Ferretto" "Ferretto Prepara Análise Combinatória (Replay)" "https://www.youtube.com/watch?v=AytTPFOKXdg" 44
        , Lesson "Professor Ferretto" "ENEM 2020 · Aula" "https://www.youtube.com/watch?v=9Vd9qUtYXCo" 72
        , Lesson "Professor Ferretto" "Permutação · Análise Combinatória" "https://www.youtube.com/watch?v=imVRJaTp4lg" 28
        , Lesson "Professor Ferretto" "ENEM 2020 · Aula" "https://www.youtube.com/watch?v=8CMvYZad6i4" 80
        , Lesson "Professor Ferretto" "ENEM 2020 · Aula" "https://www.youtube.com/watch?v=Xb5AL9fEW2Q" 48
        , Lesson "Equaciona com Paulo Pereira" "Números Binomiais · Binômio de Newton" "https://www.youtube.com/watch?v=YPCemH1cCYw" 14
        , Lesson "Equaciona com Paulo Pereira" "Triângulo de Pascal · Binômio de Newton" "https://www.youtube.com/watch?v=wfEakEAizMA" 21
        , Lesson "Professor Ferretto" "ENEM 2020 · Aula" "https://www.youtube.com/watch?v=fuaiSkhTirc" 58
        , Lesson "Professor Ferretto" "ENEM 2020 · Aula" "https://www.youtube.com/watch?v=Xz5RgidQ6Vw" 42
        , Lesson "Professor Ferretto" "ENEM · Aula" "https://www.youtube.com/watch?v=3_0KcVbbaV8" 46
        ]
      )
    , ( "mecanica"
      , [ Lesson "Professor Boaro" "Movimento uniforme: Cinemática" "https://www.youtube.com/watch?v=oVb3WV1CLSE" 21
        , Lesson "Chama o Físico" "Cinemática - Movimento Uniforme" "https://www.youtube.com/watch?v=9Xvw818VESU" 23
        , Lesson "Física Total" "Velocidade Média" "https://www.youtube.com/watch?v=7GZQlnDADTU" 15
        , Lesson "Professor Ferretto" "Tudo que o ENEM mais cobra em Física" "https://www.youtube.com/watch?v=kiViMRAAOtI" 159
        , Lesson "Professor Boaro" "Movimento uniformemente variado (MUV), parte 1: Física do zero" "https://www.youtube.com/watch?v=WVRNcd3fNlk" 13
        , Lesson "Professor Boaro" "Gráficos do MU e do MUV: Física do zero" "https://www.youtube.com/watch?v=LVBQUMULKY8" 10
        , Lesson "Professor Boaro" "Notação Científica, Sistema Internacional(SI) e Ordem de Grandeza" "https://www.youtube.com/watch?v=FtLtDqE-VX0" 37
        , Lesson "Professor Boaro" "Grandezas Vetoriais X Escalares · Vetores · Aula 1 (Menu)" "https://www.youtube.com/watch?v=8BElAJMF2EQ" 3
        , Lesson "Professor Boaro" "Movimento uniformemente variado · Parte 2 · Cinemática · Aula 5 física do zero" "https://www.youtube.com/watch?v=U6RYlvMsiuY" 12
        , Lesson "Professor Boaro" "Queda livre e lançamento vertical · Cinemática · (Teoria + exercícios) · Aula 4" "https://www.youtube.com/watch?v=d8grSgBNMJw" 73
        , Lesson "Professor Boaro" "Queda livre e lançamentos" "https://www.youtube.com/watch?v=ghv9Zj61AdM" 66
        , Lesson "Professor Boaro" "Queda livre e lançamentos" "https://www.youtube.com/watch?v=aWu5EPIR6WI" 64
        , Lesson "Professor Boaro" "Lançamento horizontal e lançamento oblíquo · Cinemática · Aula 11 · Física do zero" "https://www.youtube.com/watch?v=zAmUF3skHn4" 12
        , Lesson "Professor Boaro" "Lançamentos · Vertical, Horizontal e oblíquo" "https://www.youtube.com/watch?v=ADi_LP4VWKw" 7
        , Lesson "Professor Boaro" "Lançamento oblíquo · (Esc. Naval) Os gráficos abaixo foram obtidos da trajetória" "https://www.youtube.com/watch?v=mn8EyyR2mEk" 13
        , Lesson "Professor Boaro" "Movimento circular · Cinemática · Aula 8 · Física do zero" "https://www.youtube.com/watch?v=iqV4TQ9UrWQ" 16
        , Lesson "Professor Boaro" "Movimento Circular Uniforme (MCU) · Cinemática Escalar · Aula 16" "https://www.youtube.com/watch?v=4ZGJgTKyLs4" 16
        , Lesson "Professor Boaro" "Movimento Circular Uniformemente Variado (MCUV) · Cinemática · Aula 17" "https://www.youtube.com/watch?v=7KeFLT8k_w8" 19
        ]
      )
    , ( "leis-newton"
      , [ Lesson "Professor Boaro" "Leis de Newton: Teoria e exercícios" "https://www.youtube.com/watch?v=ydswJT2Ui-w" 59
        , Lesson "Física Total" "Princípio da inércia" "https://www.youtube.com/watch?v=yhIL_numOX0" 12
        , Lesson "Chama o Físico" "Força centrípeta" "https://www.youtube.com/watch?v=WNcU_aPuwWc" 16
        , Lesson "Curso Enem Gratuito" "As três leis de Newton: Resumo para o ENEM" "https://www.youtube.com/watch?v=UM_RzhJakEQ" 7
        , Lesson "Chama o Físico" "Entenda a força de atrito" "https://www.youtube.com/watch?v=hk9Oy3rXNno" 28
        , Lesson "Professor Boaro" "Aplicações das leis de Newton: ENEM 2026" "https://www.youtube.com/watch?v=5TrVAqEVRWk" 30
        , Lesson "Professor Boaro" "Leis de Newton · ENEM 2024" "https://www.youtube.com/watch?v=SYqZrICH2NE" 64
        , Lesson "Professor Boaro" "Leis de Newton e aplicações das leis de Newton" "https://www.youtube.com/watch?v=rB3qCtLGxvo" 85
        , Lesson "Professor Boaro" "Leis de Newton Parte 3 · Teoria + Exercícios" "https://www.youtube.com/watch?v=Q22KQiqP8HA" 60
        , Lesson "Professor Boaro" "Plano inclinado com atrito · Dinâmica · Aula 13" "https://www.youtube.com/watch?v=jggD82vw_7s" 20
        , Lesson "Professor Boaro" "Plano inclinado sem atrito · Dinâmica · Aula 8" "https://www.youtube.com/watch?v=e-NOaJtqqV8" 20
        , Lesson "Professor Boaro" "Plano inclinado com atrito · Aplicações das leis de Newton · Exercícios · Aula 13" "https://www.youtube.com/watch?v=5EZxNxn49U8" 31
        , Lesson "Professor Boaro" "Força centrípeta · Dinâmica · Aula 14" "https://www.youtube.com/watch?v=fboSjfGB1So" 23
        , Lesson "Professor Boaro" "Força centrípeta · Dinâmica · ENEM 2024" "https://www.youtube.com/watch?v=G5An5LntO5o" 67
        ]
      )
    , ( "energia-trabalho"
      , [ Lesson "Professor Boaro" "Trabalho e energia mecânica: Teoria e exercícios" "https://www.youtube.com/watch?v=MhaGUBcAy-Y" 68
        , Lesson "Chama o Físico" "Revisão do ENEM - Aula 14: Conservação da energia mecânica" "https://www.youtube.com/watch?v=GB-ioiEEykM" 31
        , Lesson "Física Total" "Trabalho e Energia" "https://www.youtube.com/watch?v=_ZLRVfFz6RI" 20
        , Lesson "Professor Boaro" "Energia mecânica e sistemas conservativos I - Dinâmica - Aula 24" "https://www.youtube.com/watch?v=cyRn0Hla-TM" 20
        , Lesson "Descomplica" "Energia e suas transformações" "https://www.youtube.com/watch?v=y_yWbejPZew" 13
        , Lesson "Curso Enem Gratuito" "Potência mecânica: Consumo e rendimento" "https://www.youtube.com/watch?v=objIr0eQIWQ" 7
        , Lesson "Professor Boaro" "Trabalho, Energias e potência · Parte 1 · FUVEST UNESP UNICAMP · Exercícios resolvidos · Aula 9" "https://www.youtube.com/watch?v=bWMg439nUWY" 32
        , Lesson "Professor Boaro" "Trabalho, Energias e potência · Parte 2 · FUVEST UNESP UNICAMP · Exercícios resolvidos · Aula 10" "https://www.youtube.com/watch?v=PJSje1dMxTo" 25
        , Lesson "Professor Boaro" "Energia potencial gravitacional e elástica · Dinâmica aula 23" "https://www.youtube.com/watch?v=pLDA6ZguYbc" 19
        , Lesson "Professor Boaro" "Energia mecânica · ENEM 2023" "https://www.youtube.com/watch?v=yJWRdy7PSUY" 66
        , Lesson "Professor Boaro" "Energia mecânica · Parte 2 · ENEM 2025" "https://www.youtube.com/watch?v=eGXtvT81u0I" 61
        , Lesson "Professor Boaro" "Energia mecânica e sistemas conservativos II · Dinâmica aula 25" "https://www.youtube.com/watch?v=rft9bR66m4s" 24
        , Lesson "Professor Boaro" "MHS (Movimento Harmônico Simples) · Ondulatória · Aula 14" "https://www.youtube.com/watch?v=nGG9L58X_eA" 26
        , Lesson "Professor Boaro" "Pêndulo simples e pêndulo cônico · Dinâmica · Aula 16" "https://www.youtube.com/watch?v=2o297quncOM" 24
        ]
      )
    , ( "hidrostatica"
      , [ Lesson "Professor Boaro" "Empuxo - Teorema de Arquimedes - Hidrostática - Aula 4" "https://www.youtube.com/watch?v=n5_qJ2cIr9s" 31
        , Lesson "Chama o Físico" "Lei de Stevin" "https://www.youtube.com/watch?v=9nj3ZdKD8WM" 16
        , Lesson "Física Total" "Empuxo: Balões, peixes e submarinos" "https://www.youtube.com/watch?v=0aw19--V-9Q" 8
        , Lesson "Professor Boaro" "Prensa hidráulica - Teorema de Pascal - Hidrostática - Aula 3" "https://www.youtube.com/watch?v=MgFKKbmkb3E" 24
        , Lesson "Descomplica" "Hidrostática: Teorema de Stevin" "https://www.youtube.com/watch?v=M58YeFoINmk" 21
        , Lesson "Professor Boaro" "Como dominar hidrostática para o ENEM: Teoria e questões" "https://www.youtube.com/watch?v=xcu9KBdDXWE" 68
        , Lesson "Professor Boaro" "Densidade e pressão · Hidrostática · Aula 1" "https://www.youtube.com/watch?v=EUEuBwxAFWE" 33
        , Lesson "Professor Boaro" "Pressão hidrostática · Teorema de Stevin · Hidrostática" "https://www.youtube.com/watch?v=Bfn2Bed6nxk" 34
        , Lesson "Professor Boaro" "Empuxo · Teoria + Exercícios · Cai tooodo ano" "https://www.youtube.com/watch?v=N6y8pNbETpE" 78
        , Lesson "Professor Boaro" "Teorema de Pascal e de Arquimedes (Empuxo) · (Teoria + exercícios) · Aula 36" "https://www.youtube.com/watch?v=eW6g30FoQDk" 52
        , Lesson "Professor Boaro" "Hidrostática · Mega aula completa" "https://www.youtube.com/watch?v=pQlCv40jTCc" 44
        ]
      )
    , ( "gravitacao"
      , [ Lesson "Professor Boaro" "1ª e 2ª leis de Kepler" "https://www.youtube.com/watch?v=55Q2nDhxMtY" 25
        , Lesson "Física Total" "Gravitação - 3 leis de Kepler" "https://www.youtube.com/watch?v=ZJksqxT9dG0" 12
        , Lesson "Professor Boaro" "Força gravitacional - Gravitação - Aula 4" "https://www.youtube.com/watch?v=GrlDlgAjyqs" 27
        , Lesson "Curso Enem Gratuito" "Leis de Kepler e a gravitação universal" "https://www.youtube.com/watch?v=bVf12-ttDqA" 8
        , Lesson "Descomplica" "Gravitação universal e leis de Kepler: Física com História" "https://www.youtube.com/watch?v=GiYuEvl-ah4" 59
        , Lesson "Física com Renato Brito" "O que é imponderabilidade? Por que os astronautas em órbita flutuam?" "https://www.youtube.com/watch?v=nwl0KT1COXc" 22
        , Lesson "Professor Boaro" "Breve histórico da astronomia · Gravitação · Aula 1" "https://www.youtube.com/watch?v=-8140NsksEg" 60
        ]
      )
    , ( "termologia"
      , [ Lesson "Professor Boaro" "Quantidade de calor - Calor específico - Termologia - Aula 5" "https://www.youtube.com/watch?v=ePwrxyCcqDg" 20
        , Lesson "Chama o Físico" "Qual é a diferença entre calor sensível e calor latente?" "https://www.youtube.com/watch?v=t0vsxqizBS4" 18
        , Lesson "Física Total" "Calorimetria, capacidade térmica e calor específico" "https://www.youtube.com/watch?v=hs0nCjWixyU" 17
        , Lesson "Curso Enem Gratuito" "Transmissão de calor: Condução, convecção e irradiação" "https://www.youtube.com/watch?v=_-LNtOZsDHY" 7
        , Lesson "Professor Boaro" "Termologia no ENEM: Tudo o que você precisa saber" "https://www.youtube.com/watch?v=J4wLhQzrOq0" 58
        , Lesson "Professor Boaro" "Escalas termométricas e dilatação térmica · Aula 25" "https://www.youtube.com/watch?v=oGgzaSG5wjI" 76
        , Lesson "Professor Boaro" "Dilatação térmica · AFA" "https://www.youtube.com/watch?v=sJpd0CDDrTU" 12
        , Lesson "Professor Boaro" "Dilatação térmica" "https://www.youtube.com/watch?v=ffpogGrWyFY" 66
        , Lesson "Professor Boaro" "Trocas de Calor com Mudança de Estado Físico · Termologia" "https://www.youtube.com/watch?v=vQ0Io2HKcbs" 6
        , Lesson "Professor Boaro" "Trocas de calor com e sem mudança de estado físico" "https://www.youtube.com/watch?v=1KUznqAQGTQ" 4
        , Lesson "Professor Boaro" "Trocas de calor com e sem mudança de fase · Aprofundamento física nível superior" "https://www.youtube.com/watch?v=BW73XwY8_KA" 18
        ]
      )
    , ( "eletricidade"
      , [ Lesson "Professor Boaro" "Circuito gerador-resistor - Eletrodinâmica - Aula 14" "https://www.youtube.com/watch?v=GTACjSndmy8" 21
        , Lesson "Chama o Físico" "Entenda um circuito elétrico misto" "https://www.youtube.com/watch?v=yqHMPyNLWo8" 18
        , Lesson "Física Total" "Lei de Ohm e efeito Joule" "https://www.youtube.com/watch?v=CNGpY2ZqmYI" 48
        , Lesson "Professor Boaro" "Primeira lei de Ohm - Eletrodinâmica - Aula 5" "https://www.youtube.com/watch?v=LC0nL4cjxYg" 12
        , Lesson "Curso Enem Gratuito" "Associação de resistores em série e em paralelo" "https://www.youtube.com/watch?v=1GjTKvyzIdA" 12
        , Lesson "Física Total" "Conta de energia elétrica: Revisão ENEM" "https://www.youtube.com/watch?v=zsAW4qwaWZs" 15
        , Lesson "Professor Boaro" "Eletrização por atrito e por contato · Eletrostática · Aula 2" "https://www.youtube.com/watch?v=bglmaanxQ_U" 30
        , Lesson "Professor Boaro" "Força elétrica (Lei de Coulomb) · Eletrostática · Aula 4" "https://www.youtube.com/watch?v=ktatkm5Wzmg" 31
        , Lesson "Professor Boaro" "Campo elétrico · Eletrostática · Aula 5" "https://www.youtube.com/watch?v=wr1mlhcugV8" 45
        , Lesson "Professor Boaro" "Potencial elétrico e superfícies equipotenciais · Eletrostática · Aula 9" "https://www.youtube.com/watch?v=bgN6AtasL68" 40
        , Lesson "Professor Boaro" "Potencial Elétrico e Energia Potencial Elétrica · Teoria + Exercícios" "https://www.youtube.com/watch?v=Vw5CSzdd2kQ" 62
        , Lesson "Professor Boaro" "Primeira Lei de Ohm · Eletrodinâmica · Aula 5" "https://www.youtube.com/watch?v=sfcRdXncCqM" 19
        , Lesson "Professor Boaro" "Segunda Lei de Ohm · Eletrodinâmica · Aula 7 (Menu) · Fpv" "https://www.youtube.com/watch?v=T6awG0Xrmss" 4
        , Lesson "Professor Boaro" "Associação de resistores em série · Eletrodinâmica · Aula 8" "https://www.youtube.com/watch?v=igikE8euUmk" 17
        , Lesson "Professor Boaro" "Associação de resistores em paralelo · Eletrodinâmica · Aula 9" "https://www.youtube.com/watch?v=7DwvrdegXP4" 23
        , Lesson "Professor Boaro" "Associação mista de resistores · Eletrodinâmica · Aula 10" "https://www.youtube.com/watch?v=HN35JN31ges" 20
        , Lesson "Professor Boaro" "Geradores Elétricos · Eletrodinâmica · Aula 12" "https://www.youtube.com/watch?v=ci_RBRQL98I" 29
        , Lesson "Professor Boaro" "Receptores elétricos · Eletrodinâmica · Aula 15" "https://www.youtube.com/watch?v=JiLybWxuVpk" 30
        , Lesson "Professor Boaro" "Leis de Kirchhoff · Eletrodinâmica · Aula 19" "https://www.youtube.com/watch?v=5q0ss9G8Xlc" 32
        , Lesson "Professor Boaro" "Capacitores · Eletrodinâmica · Aula 20" "https://www.youtube.com/watch?v=wG0sQz91MKc" 35
        , Lesson "Professor Boaro" "Capacitores · Associação · Eletrodinâmica · Aula 21" "https://www.youtube.com/watch?v=314hWpdLT8o" 25
        , Lesson "Professor Boaro" "Circuitos elétricos com capacitores · Aprofundamento 2023" "https://www.youtube.com/watch?v=gBbzzq5TV9U" 80
        , Lesson "Professor Boaro" "Potência elétrica · Eletrodinâmica · Aula 3" "https://www.youtube.com/watch?v=fwMDK4h3Bbg" 11
        , Lesson "Professor Boaro" "Potência elétrica e energia elétrica · Super revisão para o ENEM · 7 Semanas! · Semana 2 · Aula 3" "https://www.youtube.com/watch?v=I95-8V6nz_A" 98
        , Lesson "Professor Boaro" "Potência no Resistor · Eletrodinâmica · Aula 6" "https://www.youtube.com/watch?v=B_VQwbU2ckM" 14
        ]
      )
    , ( "magnetismo"
      , [ Lesson "Professor Boaro" "Revisão de eletromagnetismo - Aula 15" "https://www.youtube.com/watch?v=iui3-BkYKHo" 37
        , Lesson "Chama o Físico" "Regra da Mão Direita" "https://www.youtube.com/watch?v=vvQbSYAOKRI" 16
        , Lesson "Física Total" "Indução eletromagnética" "https://www.youtube.com/watch?v=5VOe79afgX0" 13
        , Lesson "Curso Enem Gratuito" "Magnetismo: Conceitos básicos sobre os ímãs" "https://www.youtube.com/watch?v=eMT7juxQlNE" 9
        , Lesson "Descomplica" "Eletromagnetismo em mapa mental" "https://www.youtube.com/watch?v=dKEo3Ru1qls" 11
        , Lesson "Professor Boaro" "Lei de Faraday - Indução eletromagnética - Aula 12" "https://www.youtube.com/watch?v=dv3Ili8mBvs" 23
        , Lesson "Professor Boaro" "Ímãs · Conceitos iniciais · Eletromagnetismo · Aula 1" "https://www.youtube.com/watch?v=AFACIE-UH6A" 28
        , Lesson "Professor Boaro" "Campo magnético · Espira circular · Eletromagnetismo · Aula 6" "https://www.youtube.com/watch?v=aG8Hv6nXEBo" 28
        , Lesson "Professor Boaro" "Campo magnético · Solenoide · Eletromagnetismo · Aula 7" "https://www.youtube.com/watch?v=JnvcANPacBg" 21
        , Lesson "Professor Boaro" "Força magnética sobre cargas · Eletromagnetismo · Aula 3" "https://www.youtube.com/watch?v=N0Hhmj4s5-k" 21
        , Lesson "Professor Boaro" "Força magnética sobre cargas- Trajetória · Eletromagnetismo · Aula 4" "https://www.youtube.com/watch?v=qWi11HXP9ow" 24
        , Lesson "Professor Boaro" "Força magnética sobre fio · Eletromagnetismo · Aula 8" "https://www.youtube.com/watch?v=EXgpvnJjUaI" 32
        , Lesson "Professor Boaro" "Fluxo Magnético · Indução eletromagnética · Eletromagnetismo · Aula 10" "https://www.youtube.com/watch?v=PlD0OTDrc8c" 25
        , Lesson "Professor Boaro" "Lei de Lenz · Indução eletromagnética · Eletromagnetismo · Aula 11" "https://www.youtube.com/watch?v=VKayc7OGKhU" 30
        ]
      )
    , ( "ondas-optica"
      , [ Lesson "Professor Boaro" "Ondulatória - Conceitos iniciais" "https://www.youtube.com/watch?v=0WeaGRPun94" 23
        , Lesson "Chama o Físico" "Ondulatória - Ondas Estacionárias" "https://www.youtube.com/watch?v=KyMwOC0E9Xo" 21
        , Lesson "Física Total" "Equação fundamental da ondulatória" "https://www.youtube.com/watch?v=C5Th5FIYMoU" 30
        , Lesson "Chama o Físico" "Quais são as qualidades fisiológicas do som?" "https://www.youtube.com/watch?v=fLSvTaCJMqg" 10
        , Lesson "Professor Boaro" "Efeito Doppler - Ondulatória - Aula 13" "https://www.youtube.com/watch?v=U6pEarIMtIk" 22
        , Lesson "Chama o Físico" "Ressonância" "https://www.youtube.com/watch?v=qSq-cV7hwpw" 14
        , Lesson "Professor Boaro" "Equação fundamental da ondulatória ondulatória aula 2" "https://www.youtube.com/watch?v=nl7lKCY5Ed4" 19
        , Lesson "Professor Boaro" "Como entender o Tsunâmi? Explicação Física · Reflexão e Refração de Ondas · Aula 5" "https://www.youtube.com/watch?v=YOP1E9kL6sI" 31
        , Lesson "Professor Boaro" "Equação fundamental da ondulatória · Ondulatória · Exercícios para revisão de física · EXC032" "https://www.youtube.com/watch?v=rO9fl6kMzJY" 4
        , Lesson "Professor Boaro" "Ressonância e interferência I · Ondulatória · Aula 7" "https://www.youtube.com/watch?v=30T0C11fCKw" 41
        , Lesson "Professor Boaro" "Interferência da luz e experimento de Young" "https://www.youtube.com/watch?v=ijUp4RQXvhQ" 31
        , Lesson "Professor Boaro" "Fenômenos ondulatórios" "https://www.youtube.com/watch?v=QhXWKQ_wN_g" 64
        , Lesson "Professor Boaro" "Acústica · Conceitos fundamentais · Ondulatória · Aula 9" "https://www.youtube.com/watch?v=Nlxs8r4xvpk" 32
        , Lesson "Professor Boaro" "Timbre, Altura e nível sonoro · Ondulatória · Aula 10" "https://www.youtube.com/watch?v=TMDHjcSNpcU" 43
        ]
      )
    , ( "optica"
      , [ Lesson "Professor Boaro" "O que são os espelhos esféricos? - Exercícios de óptica - Aula 5" "https://www.youtube.com/watch?v=XX4teCDvF-g" 22
        , Lesson "Física Total" "Óptica Geométrica" "https://www.youtube.com/watch?v=pB6WAH7XQSc" 27
        , Lesson "Professor Boaro" "Lentes esféricas (II): Formação de imagens - Óptica - Aula 14" "https://www.youtube.com/watch?v=8i_GgkLJ2IQ" 21
        , Lesson "Chama o Físico" "Olho humano" "https://www.youtube.com/watch?v=00UE7TinErU" 20
        , Lesson "Curso Enem Gratuito" "Formação de imagem em lentes" "https://www.youtube.com/watch?v=ivY6M7ReXCk" 12
        , Lesson "Professor Boaro" "O que mais cai em óptica no ENEM?" "https://www.youtube.com/watch?v=wTSBlwWw_og" 51
        , Lesson "Professor Boaro" "Princípios da óptica e eclipses · Óptica · Aula 2" "https://www.youtube.com/watch?v=G_-E_E9i6Ms" 29
        , Lesson "Professor Boaro" "Militar 2021 · Aula 4 · Óptica geométrica · Princípios e espelho plano" "https://www.youtube.com/watch?v=wsg053y7rpQ" 62
        , Lesson "Professor Boaro" "Espelho plano (II) · Rotação, Translação e associação · Óptica · Aula 4" "https://www.youtube.com/watch?v=0-TbKgjAGig" 26
        , Lesson "Professor Boaro" "Espelho esférico (I) · O que são espelhos côncavos e convexos? · Óptica · Aula 5" "https://www.youtube.com/watch?v=q3bgLFmW4Rs" 30
        , Lesson "Professor Boaro" "Espelhos esféricos (II) · Como se formam as imagens em espelhos esféricos? · Aula 6" "https://www.youtube.com/watch?v=csItKb-LdGw" 25
        , Lesson "Professor Boaro" "Espelhos esféricos (III) · Como fazer o estudo analítico dos espelhos · Aula 7" "https://www.youtube.com/watch?v=dzOy3ypU6K0" 26
        , Lesson "Professor Boaro" "Refração da luz e reflexão total · Óptica · Aula 61" "https://www.youtube.com/watch?v=A2-h8I87RQs" 64
        , Lesson "Professor Boaro" "Refração da luz e dispersão luminosa · Óptica · Aula 8" "https://www.youtube.com/watch?v=gvUfJXHybIY" 23
        , Lesson "Professor Boaro" "Lentes esféricas I · Tipos de lentes · Óptica · Aula 13" "https://www.youtube.com/watch?v=sJTrdArAeKY" 29
        , Lesson "Professor Boaro" "Lentes esféricas III · Estudo analítico e equação dos fabricantes · Óptica · Aula 15" "https://www.youtube.com/watch?v=_O7mg70DWHU" 22
        ]
      )
    , ( "misturas"
      , [ Lesson "Paulo Valim" "Métodos de separação de misturas" "https://www.youtube.com/watch?v=fWPCiELhQuw" 24
        , Lesson "Química Simples" "Processos de separação de Misturas" "https://www.youtube.com/watch?v=XvoHJMu1e_s" 8
        , Lesson "Descomplica" "Separação de Misturas: Tudo que você precisa saber!" "https://www.youtube.com/watch?v=YRGyXswza8g" 6
        , Lesson "Professor Ferretto" "Tudo que o ENEM mais cobra em Química" "https://www.youtube.com/watch?v=Tzvkhr8Z-54" 135
        , Lesson "Curso Enem Gratuito" "Substâncias e misturas: Resumo para o ENEM" "https://www.youtube.com/watch?v=xSuGV-gaEyo" 9
        , Lesson "Curso Enem Gratuito" "Calor latente e curva de aquecimento" "https://www.youtube.com/watch?v=tNYM4X8TD5g" 12
        , Lesson "Paulo Valim" "Métodos de separação de misturas · (Parte 2/2)" "https://www.youtube.com/watch?v=B7z6vU8qYtA" 20
        ]
      )
    , ( "atomos-ligacoes"
      , [ Lesson "Química Simples" "Modelos Atômicos" "https://www.youtube.com/watch?v=tpXxPJsAwOg" 8
        , Lesson "Descomplica" "Modelo Atômico de Rutherford: Tudo que você precisa saber para o ENEM! l Química" "https://www.youtube.com/watch?v=8jaKTdfq8RY" 4
        , Lesson "Paulo Valim" "Modelos atômicos" "https://www.youtube.com/watch?v=Xms9TlrWOaQ" 22
        , Lesson "Curso Enem Gratuito" "Ligações iônicas e ligações covalentes" "https://www.youtube.com/watch?v=8IuPJxfX3I8" 17
        , Lesson "Paulo Valim" "Forças intermoleculares" "https://www.youtube.com/watch?v=b2mFXl6ZKbw" 25
        , Lesson "Paulo Valim" "Distribuição eletrônica · Química" "https://www.youtube.com/watch?v=Cdd3IfQtz-Q" 14
        , Lesson "Paulo Valim" "Partículas Fundamentais I Dia 01 · Desafio de Carnaval" "https://www.youtube.com/watch?v=k71R4QYXXIY" 21
        , Lesson "Paulo Valim" "Tabela Periódica, Raio e Eletronegatividade, Polaridade e Estado Físico · Revisão" "https://www.youtube.com/watch?v=OMOmYEhRsj8" 11
        , Lesson "Paulo Valim" "Aula QG01 · Grupos da Tabela Periódica [combustão]" "https://www.youtube.com/watch?v=4jH71CJy9ok" 2
        , Lesson "Paulo Valim" "Aula QG12 · Eletronegatividade [combustão]" "https://www.youtube.com/watch?v=0LCDNInYLOw" 6
        , Lesson "Paulo Valim" "Ligações Químicas I Dia 02 · Desafio de Carnaval" "https://www.youtube.com/watch?v=-VeUJFAxvzw" 29
        , Lesson "Paulo Valim" "Ligação Covalente I Dia 03 · Desafio de Carnaval" "https://www.youtube.com/watch?v=P6dO7DtnPeI" 16
        , Lesson "Paulo Valim" "Forças Intermoleculares I Dia 03 · Desafio de Carnaval" "https://www.youtube.com/watch?v=51MC34eXJDY" 24
        ]
      )
    , ( "acidos-bases"
      , [ Lesson "Química Simples" "Ácidos de Arrhenius" "https://www.youtube.com/watch?v=026RFU-kWRw" 13
        , Lesson "Descomplica" "Funções Inorgânicas: óxidos, ácidos, bases e sais em 15 minutos" "https://www.youtube.com/watch?v=2OS_tVes5gI" 15
        , Lesson "Paulo Valim" "Ácidos: Definição e classificação" "https://www.youtube.com/watch?v=KsZSKE-Cb-M" 23
        , Lesson "Curso Enem Gratuito" "Sais: Reação de neutralização" "https://www.youtube.com/watch?v=2rietheHZwQ" 9
        , Lesson "Curso Enem Gratuito" "O que é e como estudar óxidos" "https://www.youtube.com/watch?v=OrJPP_hy_0A" 12
        , Lesson "Paulo Valim" "Funções inorgânicas: Bases (7/12)" "https://www.youtube.com/watch?v=KRmX6mb5ugE" 20
        , Lesson "Paulo Valim" "QG01. Funções Inorgânicas: Introdução e Conceitos Gerais (1/12) [Funções Inorgânicas]" "https://www.youtube.com/watch?v=OabkT7irjEc" 16
        , Lesson "Paulo Valim" "5. Funções Inorgânicas: Ácidos (3/3) [Química Geral]" "https://www.youtube.com/watch?v=_cc4pXGgQlY" 27
        , Lesson "Paulo Valim" "[Reações Inorgânicas] Como Classificar as Reações (1/3)" "https://www.youtube.com/watch?v=l_Wk4TfXh_w" 10
        , Lesson "Paulo Valim" "[Reações Inorgânicas] Reação de Simples Troca ou Deslocamento (2/3)" "https://www.youtube.com/watch?v=3ZpPHliB43s" 17
        , Lesson "Paulo Valim" "10. Balanceamento de Equações Químicas por Tentativa [Química Geral]" "https://www.youtube.com/watch?v=z959zZSDb6Q" 13
        ]
      )
    , ( "estequiometria"
      , [ Lesson "Paulo Valim" "Introdução ao Cálculo Estequiométrico (1/2)" "https://www.youtube.com/watch?v=cQUfUtHpuos" 9
        , Lesson "Química Simples" "Estequiometria" "https://www.youtube.com/watch?v=VUwLjOSIy-E" 10
        , Lesson "Descomplica" "Estequiometria: O que cai no vestibular?" "https://www.youtube.com/watch?v=VV6_UuhbSxU" 7
        , Lesson "Paulo Valim" "Balanceamento de equações químicas por tentativa" "https://www.youtube.com/watch?v=z959zZSDb6Q" 13
        , Lesson "Curso Enem Gratuito" "Cálculo estequiométrico: o que é, como fazer e exemplos" "https://www.youtube.com/watch?v=OjlCbzDn15E" 9
        , Lesson "Curso Enem Gratuito" "Estequiometria: Pureza dos reagentes" "https://www.youtube.com/watch?v=FPGL71UcyDE" 7
        , Lesson "Paulo Valim" "3. Massa Atômica e Massa do Elemento Químico [Química Geral]" "https://www.youtube.com/watch?v=ItlufQkF8t4" 12
        , Lesson "Paulo Valim" "2. Introdução ao Cálculo Estequiométrico (2/2) [Química Geral]" "https://www.youtube.com/watch?v=W6_yFulL4cs" 7
        , Lesson "Paulo Valim" "3. Cálculo Estequiométrico · Caso Geral: Massa [Química Geral]" "https://www.youtube.com/watch?v=DaERYSAAxY4" 7
        , Lesson "Paulo Valim" "Proporcionalidade, Teoria dos Gases Perfeitos e Transformações Gasosas" "https://www.youtube.com/watch?v=Q0ngvab3Mns" 13
        , Lesson "Paulo Valim" "Como achar o volume de um gás fora da CNTP (Condição Normal de Temperatura e Pressão)" "https://www.youtube.com/watch?v=yovEdhfhUBM" 10
        , Lesson "Paulo Valim" "Misturas Gasosas (1 de 4): Lei de Amagat (Volume Parcial de um Gás em uma Mistura)" "https://www.youtube.com/watch?v=weOsXGQ4Mew" 9
        ]
      )
    , ( "solucoes-equilibrio"
      , [ Lesson "Paulo Valim" "Concentração das soluções" "https://www.youtube.com/watch?v=yliBypW94j8" 25
        , Lesson "Química Simples" "Concentração Comum" "https://www.youtube.com/watch?v=t-XSbCStpxw" 8
        , Lesson "Descomplica" "O que são Soluções? - Extensivo Química" "https://www.youtube.com/watch?v=Kxc3aOFb4Wo" 9
        , Lesson "Química Simples" "Curva de solubilidade" "https://www.youtube.com/watch?v=ow_MeCP2jSg" 7
        , Lesson "Curso Enem Gratuito" "Diluição de soluções químicas" "https://www.youtube.com/watch?v=UukQXbJOyoc" 6
        , Lesson "Paulo Valim" "Coeficiente de solubilidade" "https://www.youtube.com/watch?v=8vlQMFDC8Z0" 26
        , Lesson "Paulo Valim" "Introdução ao estudo das soluções" "https://www.youtube.com/watch?v=KtiEiMBpso8" 20
        , Lesson "Paulo Valim" "1. Classificação das Soluções [Físico Química]" "https://www.youtube.com/watch?v=cca8T6ynRfo" 14
        , Lesson "Descomplica" "Propriedades Coligativas e Pressão Máxima de Vapor · Extensivo Química" "https://www.youtube.com/watch?v=kV8rOKjkN68" 6
        ]
      )
    , ( "termoquimica"
      , [ Lesson "Paulo Valim" "Termoquímica: Entalpia de Formação (3/7)" "https://www.youtube.com/watch?v=KUPzP4pP8oM" 14
        , Lesson "Química Simples" "Entalpia Padrão e Entalpia de Formação" "https://www.youtube.com/watch?v=te-RXArRhgA" 8
        , Lesson "Descomplica" "Termoquímica no ENEM: Entalpia, energia de ligação e cálculo do ΔH" "https://www.youtube.com/watch?v=Y8T76Q6I2wY" 64
        , Lesson "Paulo Valim" "Termoquímica: Lei de Hess (7/7)" "https://www.youtube.com/watch?v=f7JpT0b-BtM" 13
        , Lesson "Curso Enem Gratuito" "Termoquímica: Cortes dos aulões do ENEM" "https://www.youtube.com/watch?v=WuVbQoRgzvY" 5
        , Lesson "Paulo Valim" "1. Termoquímica: Introdução (1/7) [Físico Química]" "https://www.youtube.com/watch?v=WKnT2xCb5E0" 14
        ]
      )
    , ( "cinetica-equilibrio"
      , [ Lesson "Paulo Valim" "Equilíbrio Químico: Conceito e Características (1/2)" "https://www.youtube.com/watch?v=VYlMJFBrE1c" 10
        , Lesson "Química Simples" "Cinética Química" "https://www.youtube.com/watch?v=hTBRGihjHtE" 14
        , Lesson "Descomplica" "Revisão ENEM 2026: Cinética e Equilíbrio Químico (Le Chatelier)" "https://www.youtube.com/watch?v=_b4AqyRgba0" 123
        , Lesson "Paulo Valim" "Cinética química e a velocidade das reações" "https://www.youtube.com/watch?v=rRew5773YBQ" 20
        , Lesson "Paulo Valim" "pH e pOH" "https://www.youtube.com/watch?v=G1HiaOENiwU" 30
        , Lesson "Paulo Valim" "4. Cinética Química: Lei da Velocidade (4/4) [Físico Química]" "https://www.youtube.com/watch?v=Bwp0tSkMTGU" 13
        , Lesson "Paulo Valim" "6. Equilíbrio Químico: Deslocamento de Equilíbrio (2/3) [Físico Química]" "https://www.youtube.com/watch?v=GXZJYiSyGVs" 11
        , Lesson "Paulo Valim" "Hidrólise salina" "https://www.youtube.com/watch?v=b2yj2Dsg9oc" 22
        , Lesson "Descomplica" "Equilibrio ionico · Mapa mental" "https://www.youtube.com/watch?v=yCzJ1Vyy4Ho" 4
        ]
      )
    , ( "eletroquimica"
      , [ Lesson "Paulo Valim" "Eletroquímica: Pilhas e baterias" "https://www.youtube.com/watch?v=z5GziuQoUxk" 26
        , Lesson "Química Simples" "Pilhas x eletrólise" "https://www.youtube.com/watch?v=syc3VqETvlc" 9
        , Lesson "Descomplica" "Eletroquímica: Pilha, eletrólise, oxidação e redução" "https://www.youtube.com/watch?v=CJDPTOf8p3A" 4
        , Lesson "Curso Enem Gratuito" "Eletroquímica: Oxidação e redução" "https://www.youtube.com/watch?v=9wr9R6yOg5c" 14
        , Lesson "Curso Enem Gratuito" "Pilhas e baterias: Veja como funcionam" "https://www.youtube.com/watch?v=0MYQmx5eMgc" 8
        , Lesson "Curso Enem Gratuito" "Eletrólise: o que é e como funciona" "https://www.youtube.com/watch?v=DwJGNFlGONE" 5
        , Lesson "Paulo Valim" "9. nox, Reações de Oxirredução e Introdução ao Balanceamento das Equações Químicas [Química Geral]" "https://www.youtube.com/watch?v=CHFwnaBHt04" 25
        , Lesson "Paulo Valim" "11.Balanceamento de Equações Químicas por Oxirredução [Química Geral]" "https://www.youtube.com/watch?v=1G1tt4ku50I" 27
        , Lesson "Paulo Valim" "12. Casos Especiais de Balanceamento de Equações Químicas · Zona Nerd [Química Geral]" "https://www.youtube.com/watch?v=RCBBXuCh72c" 34
        , Lesson "Paulo Valim" "1. Eletroquímica: Pilhas Eletroquímicas (1/4) [Físico Química]" "https://www.youtube.com/watch?v=NWNGffHc_XU" 15
        , Lesson "Paulo Valim" "4. Eletroquímica: Eletrólise Ignea e Aquosa (4/4) [Físico Química]" "https://www.youtube.com/watch?v=vMKDG8yZ9HM" 35
        , Lesson "Paulo Valim" "Eletroquímica no ENEM (Parte 1)" "https://www.youtube.com/watch?v=DAXJR5HuCyQ" 96
        ]
      )
    , ( "radioatividade"
      , [ Lesson "Paulo Valim" "O que é radioatividade?" "https://www.youtube.com/watch?v=Qru1Cy8y23U" 11
        , Lesson "Química Simples" "Radioatividade" "https://www.youtube.com/watch?v=1oamYjupzC4" 13
        , Lesson "Descomplica" "Radioatividade" "https://www.youtube.com/watch?v=f7AmRGNtusU" 18
        , Lesson "Paulo Valim" "Meia-vida: Websérie Radioatividade (8/12)" "https://www.youtube.com/watch?v=Z87ehtkggq4" 20
        , Lesson "Paulo Valim" "Reações de fusão e fissão nuclear: Websérie Radioatividade (10/12)" "https://www.youtube.com/watch?v=3Grwn2yWv04" 9
        , Lesson "Curso Enem Gratuito" "Radioatividade: Resumo para o ENEM" "https://www.youtube.com/watch?v=OKU0tPXUfa0" 10
        , Lesson "Paulo Valim" "EP 07/12 · As Emissões Radioativas · Websérie radioatividade" "https://www.youtube.com/watch?v=0lZtt0D-UNs" 26
        ]
      )
    , ( "quimica-organica"
      , [ Lesson "Professor Ferretto" "Química Orgânica na prática em 17 minutos" "https://www.youtube.com/watch?v=NPUPQ8VaZ8E" 17
        , Lesson "Paulo Valim" "Reconhecimento das Funções Orgânicas" "https://www.youtube.com/watch?v=97H9LuCX-pQ" 10
        , Lesson "Descomplica" "Revisão ENEM: Funções orgânicas" "https://www.youtube.com/watch?v=4zyWZlx7vVE" 19
        , Lesson "Química Simples" "Todas as funções orgânicas" "https://www.youtube.com/watch?v=qzhTAcrr8pg" 15
        , Lesson "Curso Enem Gratuito" "Isomeria espacial geométrica e óptica" "https://www.youtube.com/watch?v=Gqu02clFZYE" 10
        , Lesson "Paulo Valim" "Como é extraído o petróleo: Destilação fracionada e refinaria" "https://www.youtube.com/watch?v=obykQpO5nRU" 17
        , Lesson "Paulo Valim" "Reconhecimento de Funções Orgânicas · Revisão" "https://www.youtube.com/watch?v=udm_Lf3z6L0" 14
        , Lesson "Descomplica" "Introdução à Isomeria · Extensivo Química" "https://www.youtube.com/watch?v=Cgj7cu0zevo" 3
        , Lesson "Descomplica" "Isomeria plana · Resumo ENEM: Química" "https://www.youtube.com/watch?v=ayx-BhFZY0g" 6
        , Lesson "Descomplica" "Isomeria, tudo que você precisa saber · exercícios" "https://www.youtube.com/watch?v=sCYZPJIWmUI" 62
        , Lesson "Descomplica" "Isomeria plana, Espacial e óptica · Minuto resumo" "https://www.youtube.com/watch?v=Vr6SPlO6mxA" 2
        , Lesson "Paulo Valim" "Reações com compostos orgânicos" "https://www.youtube.com/watch?v=HQYL2wQFj7Y" 16
        , Lesson "Paulo Valim" "Polímeros: Conceito e classificação" "https://www.youtube.com/watch?v=OxQ32K84jEM" 19
        , Lesson "Paulo Valim" "Plásticos" "https://www.youtube.com/watch?v=Z3YrQ9v9sjg" 8
        ]
      )
    , ( "quimica-ambiental"
      , [ Lesson "Paulo Valim" "Efeito estufa e chuva ácida" "https://www.youtube.com/watch?v=gtFvNc_duhI" 21
        , Lesson "Química Simples" "Efeito Estufa" "https://www.youtube.com/watch?v=oWqatBITQz0" 8
        , Lesson "Descomplica" "Química ambiental" "https://www.youtube.com/watch?v=YuGai69cmGI" 47
        , Lesson "Paulo Valim" "Tratamento de água (ETA) e tratamento de esgoto (ETE)" "https://www.youtube.com/watch?v=3JkA6sDBXo0" 11
        , Lesson "Curso Enem Gratuito" "Química ambiental no ENEM: Exercícios resolvidos" "https://www.youtube.com/watch?v=cVQIjb6jnso" 11
        , Lesson "Paulo Valim" "Poluição das águas" "https://www.youtube.com/watch?v=X-XSPkx_kKM" 16
        ]
      )
    , ( "celulas"
      , [ Lesson "Paulo Jubilut" "Organelas Citoplasmáticas" "https://www.youtube.com/watch?v=V_hAOq5iWvA" 6
        , Lesson "Samuel Cunha" "Organelas citoplasmáticas - Resumo" "https://www.youtube.com/watch?v=qw0nCGTXEOM" 20
        , Lesson "Descomplica" "Citologia: A célula, as organelas e suas funções" "https://www.youtube.com/watch?v=rjH2xzCwNx0" 9
        , Lesson "Professor Ferretto" "Tudo que o ENEM mais cobra em Biologia" "https://www.youtube.com/watch?v=3HfvQRJ46W0" 137
        , Lesson "Curso Enem Gratuito" "Célula: o que é, funções, tipos e estrutura básica" "https://www.youtube.com/watch?v=kq-OgPON9Ms" 12
        , Lesson "Curso Enem Gratuito" "Fotossíntese, respiração celular e fermentação" "https://www.youtube.com/watch?v=yJzcFQ8nCLw" 9
        , Lesson "Paulo Jubilut" "Retículos, Complexo de Golgi e secreção celular" "https://www.youtube.com/watch?v=stbfESp7_vA" 27
        , Lesson "Paulo Jubilut" "Especializações de Membrana Plasmática" "https://www.youtube.com/watch?v=ZBlgi1hHO0E" 7
        , Lesson "Paulo Jubilut" "Glicólise · Respiração Celular" "https://www.youtube.com/watch?v=eIE8qLt5wMA" 23
        , Lesson "Paulo Jubilut" "Fotossíntese · Fase Clara (Fotoquímica)" "https://www.youtube.com/watch?v=YU6J44Gxbc0" 26
        , Lesson "Paulo Jubilut" "Fotossíntese · Fase escura (Química)" "https://www.youtube.com/watch?v=SnvqbElStTA" 21
        , Lesson "Paulo Jubilut" "Mitose · Divisão Celular" "https://www.youtube.com/watch?v=zvr7O5tqNiY" 34
        , Lesson "Paulo Jubilut" "Meiose · Divisão celular" "https://www.youtube.com/watch?v=duMNwv1atjk" 36
        , Lesson "Paulo Jubilut" "Ciclo Celular: Mitose · Resumão" "https://www.youtube.com/watch?v=oFdqrPcGx9Y" 6
        ]
      )
    , ( "dna-biotecnologia"
      , [ Lesson "Paulo Jubilut" "Células-Tronco, Clonagem, Transgênicos e Teste de DNA - Revisão ENEM Biologia" "https://www.youtube.com/watch?v=VYC9v9E9-xQ" 18
        , Lesson "Samuel Cunha" "Biotecnologia" "https://www.youtube.com/watch?v=RDmb9OXtS4w" 45
        , Lesson "Descomplica" "DNA e RNA" "https://www.youtube.com/watch?v=i5I8paRITdE" 5
        , Lesson "Samuel Cunha" "Síntese proteica (parte 1): Transcrição" "https://www.youtube.com/watch?v=KAB-ZCP_ie8" 11
        , Lesson "Samuel Cunha" "Síntese proteica (parte 2): Tradução" "https://www.youtube.com/watch?v=Fgz9w0zGUxM" 12
        , Lesson "Curso Enem Gratuito" "Clonagem: o que é e aplicações" "https://www.youtube.com/watch?v=ckLSvLbeWWU" 8
        , Lesson "Paulo Jubilut" "Ácidos Nucleicos · DNA · Compostos Orgânicos" "https://www.youtube.com/watch?v=zI0eppS8QH0" 19
        , Lesson "Paulo Jubilut" "Ácidos Nucleicos · RNA · Compostos Orgânicos" "https://www.youtube.com/watch?v=gY5_EWmrYGU" 13
        , Lesson "Paulo Jubilut" "Proteínas · Compostos Orgânicos · Bioquímica" "https://www.youtube.com/watch?v=SH45DG5jfu0" 22
        ]
      )
    , ( "genetica"
      , [ Lesson "Paulo Jubilut" "1a Lei de Mendel" "https://www.youtube.com/watch?v=4c3bEWWvA9c" 49
        , Lesson "Samuel Cunha" "2 lei de Mendel - Genética - Aula" "https://www.youtube.com/watch?v=CVqfMN0ypoQ" 49
        , Lesson "Professor Ferretto" "Tudo de Genética que o ENEM cobra: revisão com Prof. Landim" "https://www.youtube.com/watch?v=hozZnuzdbCA" 21
        , Lesson "Descomplica" "O Experimento de Mendel: Como as Leis da Genética Mudaram a Ciência" "https://www.youtube.com/watch?v=AZZv1QBwbmQ" 5
        , Lesson "Paulo Jubilut" "Heredograma: Genealogia" "https://www.youtube.com/watch?v=RAoelAQZgaw" 38
        , Lesson "Paulo Jubilut" "Introdução à genética" "https://www.youtube.com/watch?v=2rqEmRrtkYc" 23
        , Lesson "Paulo Jubilut" "Genética do sistema ABO" "https://www.youtube.com/watch?v=Uxhn0R3IRNg" 30
        , Lesson "Paulo Jubilut" "Fator Rh e Eritroblastose Fetal" "https://www.youtube.com/watch?v=CWmKujLaNKo" 39
        ]
      )
    , ( "evolucao"
      , [ Lesson "Paulo Jubilut" "Teoria de Lamarck" "https://www.youtube.com/watch?v=QtHHQNeYU10" 9
        , Lesson "Samuel Cunha" "Evolução - Darwin e Lamarck - Teorias evolutivas" "https://www.youtube.com/watch?v=piRSx5SvYv8" 36
        , Lesson "Descomplica" "Darwinismo, criacionismo e lamarckismo" "https://www.youtube.com/watch?v=oTw1zZWqm58" 11
        , Lesson "Paulo Jubilut" "Seleção natural: Evolução no ENEM" "https://www.youtube.com/watch?v=Uodc0C4jFQs" 20
        , Lesson "Curso Enem Gratuito" "Evolução: Lamarckismo e darwinismo" "https://www.youtube.com/watch?v=eP2b1l6uYkw" 10
        , Lesson "Samuel Cunha" "Órgãos homólogos e análogos" "https://www.youtube.com/watch?v=i9uaDBSUZFE" 16
        , Lesson "Paulo Jubilut" "Evidências Evolutivas · Fósseis e Órgãos Vestigiais" "https://www.youtube.com/watch?v=tShgMaX2W1U" 14
        ]
      )
    , ( "seres-vivos"
      , [ Lesson "Paulo Jubilut" "Reino Monera - Bactérias - Parte 1" "https://www.youtube.com/watch?v=FjqksBI0Ic0" 23
        , Lesson "Samuel Cunha" "Reino monera - Bactérias - Aula" "https://www.youtube.com/watch?v=94dH_cu99-I" 42
        , Lesson "Descomplica" "Taxonomia sistemática: Classificação dos seres vivos" "https://www.youtube.com/watch?v=eCEOc7J_nqU" 7
        , Lesson "Paulo Jubilut" "O que são fungos? Desvendando o reino Fungi" "https://www.youtube.com/watch?v=Pk1PQsO58pE" 8
        , Lesson "Samuel Cunha" "Reino animalia: Introdução à zoologia" "https://www.youtube.com/watch?v=wX2T2CaVmaA" 27
        , Lesson "Curso Enem Gratuito" "Reino protista e suas características" "https://www.youtube.com/watch?v=xPLgjnXPZes" 9
        , Lesson "Paulo Jubilut" "Poríferos · Reino Animalia (Zoologia)" "https://www.youtube.com/watch?v=rLRAZ1Mzqsg" 19
        , Lesson "Paulo Jubilut" "Cnidários (Celenterados) · Reino Animalia (Zoologia)" "https://www.youtube.com/watch?v=cpk10WH36O4" 22
        , Lesson "Paulo Jubilut" "Animais Protostômios e Deuterostômios · Embriologia" "https://www.youtube.com/watch?v=Sut_AEzvT40" 5
        ]
      )
    , ( "plantas"
      , [ Lesson "Samuel Cunha" "Reino vegetal - Introdução à botânica" "https://www.youtube.com/watch?v=EAVhBfwLUhk" 23
        , Lesson "Descomplica" "Reino plantae" "https://www.youtube.com/watch?v=9hGA7zMzLcE" 7
        , Lesson "Paulo Jubilut" "Briófitas" "https://www.youtube.com/watch?v=TlOpD_1Gn5M" 8
        , Lesson "Samuel Cunha" "Botânica: Briófitas, pteridófitas, gimnospermas e angiospermas" "https://www.youtube.com/watch?v=wHN_qohious" 19
        , Lesson "Curso Enem Gratuito" "Flores das angiospermas: Partes, tipos e exemplos" "https://www.youtube.com/watch?v=PjWVgtSrpis" 12
        , Lesson "Curso Enem Gratuito" "Frutos das angiospermas: Funções, estrutura e classificação" "https://www.youtube.com/watch?v=EbLaTibvWcc" 16
        , Lesson "Paulo Jubilut" "Grupos Vegetais · Briófitas, Pteridófitas, Gimnospermas e Angiospermas" "https://www.youtube.com/watch?v=nLRy7t8T0W4" 4
        ]
      )
    , ( "corpo-saude"
      , [ Lesson "Paulo Jubilut" "Sistema digestório" "https://www.youtube.com/watch?v=c7sAhT9oSis" 10
        , Lesson "Samuel Cunha" "Sistemas do corpo humano - Resumo de fisiologia" "https://www.youtube.com/watch?v=gz9BSAnNjKE" 12
        , Lesson "Descomplica" "Fisiologia Humana no ENEM 2026: digestão, sangue, hormônios e ciclo menstrual" "https://www.youtube.com/watch?v=wueWU4NO5PQ" 65
        , Lesson "Paulo Jubilut" "Sistema endócrino: Hormônios" "https://www.youtube.com/watch?v=hReaL4UYU6c" 37
        , Lesson "Samuel Cunha" "Soro e vacina: Principais diferenças" "https://www.youtube.com/watch?v=Ltu7uYneynk" 12
        , Lesson "Curso Enem Gratuito" "Sistema imunológico do corpo humano" "https://www.youtube.com/watch?v=cVJUCPIN9so" 6
        , Lesson "Paulo Jubilut" "Sistema Circulatório" "https://www.youtube.com/watch?v=0fPazt-B994" 39
        , Lesson "Paulo Jubilut" "Sistema Nervoso" "https://www.youtube.com/watch?v=_prsDDg_cJM" 31
        ]
      )
    , ( "doencas"
      , [ Lesson "Paulo Jubilut" "Doenças causadas por bactérias que mais caem no ENEM" "https://www.youtube.com/watch?v=WBeFrlvRVYU" 16
        , Lesson "Samuel Cunha" "Doenças causadas por vírus - Viroses" "https://www.youtube.com/watch?v=rMIRzIHxdXY" 27
        , Lesson "Descomplica" "Revisão ENEM 2026: Doenças, viroses, bacterioses, parasitoses e vacinas" "https://www.youtube.com/watch?v=oyPxXKnwiq8" 119
        , Lesson "Paulo Jubilut" "Vírus e doenças: Resumão ENEM" "https://www.youtube.com/watch?v=55BCWNAVuFw" 20
        , Lesson "Curso Enem Gratuito" "Protozooses: Giardíase e doença de Chagas" "https://www.youtube.com/watch?v=PtoFUUNrSGA" 10
        , Lesson "Paulo Jubilut" "As doenças que mais caem no ENEM" "https://www.youtube.com/watch?v=nc2Z5e85x7o" 21
        , Lesson "Paulo Jubilut" "Reino Monera · Bactérias · Parte 1" "https://www.youtube.com/watch?v=FjqksBI0Ic0" 23
        ]
      )
    , ( "ecologia"
      , [ Lesson "Paulo Jubilut" "Como ecologia é cobrada no ENEM" "https://www.youtube.com/watch?v=KKELP-3_Dlk" 30
        , Lesson "Samuel Cunha" "Cadeia alimentar e teia alimentar - Ecologia" "https://www.youtube.com/watch?v=QQAqN7qL8Yg" 33
        , Lesson "Descomplica" "O que são relações ecológicas e como caem no vestibular?" "https://www.youtube.com/watch?v=CBN9WgeGkTA" 7
        , Lesson "Paulo Jubilut" "Cadeia e teia alimentar: Por que a baleia come krill?" "https://www.youtube.com/watch?v=qBSN9kxgKuU" 21
        , Lesson "Curso Enem Gratuito" "Ciclos biogeoquímicos: Cortes dos aulões ENEM 2025" "https://www.youtube.com/watch?v=M8z5zuPn3KM" 9
        , Lesson "Curso Enem Gratuito" "Biomas brasileiros: Resumo para o ENEM" "https://www.youtube.com/watch?v=lMRtIeiaG5I" 14
        , Lesson "Paulo Jubilut" "Conceitos Básicos da ecologia" "https://www.youtube.com/watch?v=XvdePktAui8" 26
        , Lesson "Paulo Jubilut" "Cadeia e teia alimentar · Na África" "https://www.youtube.com/watch?v=9cOQZGRbJYI" 28
        , Lesson "Paulo Jubilut" "Sucessão Ecológica · Ecologia" "https://www.youtube.com/watch?v=RPvTbMyfpok" 20
        ]
      )
    , ( "impactos-ambientais"
      , [ Lesson "Paulo Jubilut" "Os 5 Impactos Ambientais que mais caem no ENEM" "https://www.youtube.com/watch?v=-p5j20dCYVg" 86
        , Lesson "Descomplica" "Impactos Ambientais e Sustentabilidade" "https://www.youtube.com/watch?v=F-GgPGvyTek" 9
        , Lesson "Samuel Cunha" "Eutrofização" "https://www.youtube.com/watch?v=YNuyEH5LFeM" 17
        , Lesson "Samuel Cunha" "Efeito estufa e aquecimento global" "https://www.youtube.com/watch?v=5-VYIWVRnl4" 15
        , Lesson "Paulo Jubilut" "Aquecimento global e mudanças climáticas" "https://www.youtube.com/watch?v=vzDWFsfrFGY" 28
        , Lesson "Curso Enem Gratuito" "Poluição da água: Tipos e como afeta os seres vivos" "https://www.youtube.com/watch?v=27IcMssWVE0" 12
        ]
      )
    , ( "antiguidade-media"
      , [ Lesson "Parabólica" "Grécia Antiga: Atenas e Esparta" "https://www.youtube.com/watch?v=GiptK0MhFFI" 30
        , Lesson "Débora Aladim" "Resumo de história: Grécia antiga (com vestibular em cena)" "https://www.youtube.com/watch?v=bpArabQHqA4" 30
        , Lesson "Descomplica" "História Antiga e Medieval" "https://www.youtube.com/watch?v=Bc4-MCrt2RA" 42
        , Lesson "Se Liga Nessa História" "Grécia Antiga: Resumo completo" "https://www.youtube.com/watch?v=idoYuXYVeI8" 24
        , Lesson "Curso Enem Gratuito" "Roma: Monarquia e República" "https://www.youtube.com/watch?v=IzcDOI53-KU" 16
        , Lesson "Débora Aladim" "Resumo de história: Idade Média" "https://www.youtube.com/watch?v=CTIs_RSPr84" 26
        , Lesson "Débora Aladim" "Resumo de História · Grécia e Roma" "https://www.youtube.com/watch?v=kknzRZXCAh0" 67
        , Lesson "Débora Aladim" "Resumo de História · Fim do Império Romano, Cristianismo e Idade Média" "https://www.youtube.com/watch?v=CXDcbhOUorU" 69
        , Lesson "Débora Aladim" "Resumo de História: Cruzadas" "https://www.youtube.com/watch?v=6dqmWqmdqJk" 6
        , Lesson "Débora Aladim" "Renascimento: Resumo de história" "https://www.youtube.com/watch?v=fxqxH5A3Ok8" 35
        , Lesson "Débora Aladim" "Resumo: Reforma protestante (Luteranismo, Calvinismo, Anglicanismo e Contrarreforma)" "https://www.youtube.com/watch?v=4eHP0WBvU_4" 49
        , Lesson "Débora Aladim" "Resumo de História · Absolutismo, Mercantilismo e Renascimento" "https://www.youtube.com/watch?v=w-2ajbUaaeA" 30
        ]
      )
    , ( "revolucoes"
      , [ Lesson "Parabólica" "Revolução Francesa" "https://www.youtube.com/watch?v=bb6d54mQkL0" 27
        , Lesson "Débora Aladim" "Resumo de história - Iluminismo" "https://www.youtube.com/watch?v=1IChUwbKsOg" 8
        , Lesson "Descomplica" "Revolução Francesa: Resumo em Mapa Mental" "https://www.youtube.com/watch?v=I8q0S_XGwdg" 8
        , Lesson "Parabólica" "Como foi a Primeira Revolução Industrial?" "https://www.youtube.com/watch?v=ex683BJkKhc" 27
        , Lesson "Débora Aladim" "Revolução Francesa: Tudo que você precisa saber" "https://www.youtube.com/watch?v=ceCcZooYDBo" 54
        , Lesson "Débora Aladim" "Resumo de história: Independência dos Estados Unidos" "https://www.youtube.com/watch?v=VCXJJ7vBO9w" 35
        , Lesson "Débora Aladim" "Revolução Francesa: Aula completa" "https://www.youtube.com/watch?v=ppInSLfkRWo" 95
        , Lesson "Débora Aladim" "Resumo de História: Revolução Industrial" "https://www.youtube.com/watch?v=t6nJNv-pNr8" 13
        ]
      )
    , ( "africa-indigenas"
      , [ Lesson "Parabólica" "Escravidão africana para o ENEM - 01" "https://www.youtube.com/watch?v=-VKjEOvGhgs" 23
        , Lesson "Débora Aladim" "História da escravidão no Brasil e Proclamação da República" "https://www.youtube.com/watch?v=qqSRyVsbjXE" 74
        , Lesson "Descomplica" "A Escravidão e Resistência Indígena e Africana na América - História" "https://www.youtube.com/watch?v=6TPn1VyM3YA" 5
        , Lesson "Parabólica" "Povos indígenas no Brasil (Aula 1)" "https://www.youtube.com/watch?v=SG8CH_NQk5Q" 30
        , Lesson "Parabólica" "Os reinos africanos: Império do Mali" "https://www.youtube.com/watch?v=AzG_CQ6sY3I" 15
        , Lesson "Curso Enem Gratuito" "Comunidades quilombolas: História, características e políticas" "https://www.youtube.com/watch?v=CGdC7ouHjLM" 9
        ]
      )
    , ( "brasil-colonia"
      , [ Lesson "Parabólica" "Aulão de Brasil Colonial para o ENEM" "https://www.youtube.com/watch?v=oRLtfByWTnA" 41
        , Lesson "Débora Aladim" "Ciclo do açúcar, escambo e economia colonial - História do Brasil pelo Brasil, ep.3" "https://www.youtube.com/watch?v=tHFfCDiV6Zg" 33
        , Lesson "Se Liga Nessa História" "Revisão ENEM história Brasil colônia economia colonial, escravidão e revoltas!" "https://www.youtube.com/watch?v=VofLIlRK6vI" 64
        , Lesson "Descomplica" "Período Colonial Brasileiro" "https://www.youtube.com/watch?v=V9LCaI0vxs4" 59
        , Lesson "Professor Ferretto" "Os padrões que o ENEM sempre cobra: Brasil Colônia" "https://www.youtube.com/watch?v=J91pp9WL77s" 18
        , Lesson "Curso Enem Gratuito" "Revoltas emancipacionistas: Resumo para o ENEM" "https://www.youtube.com/watch?v=FuAQnd4luaI" 7
        , Lesson "Débora Aladim" "Capitanias hereditárias e Brasil colônia · História do Brasil pelo Brasil (Ep. 2)" "https://www.youtube.com/watch?v=I8sRO8QlN4c" 16
        , Lesson "Débora Aladim" "Live de revisão ENEM 2025 · História indígena e Brasil colonial" "https://www.youtube.com/watch?v=ZP0koDY51hk" 126
        , Lesson "Débora Aladim" "Ciclo do Ouro · História do Brasil pelo Brasil Ep. 6" "https://www.youtube.com/watch?v=V7QXlsZs1Po" 21
        , Lesson "Débora Aladim" "Inconfidência Mineira, Conjuração Baiana e revolução Pernambucana" "https://www.youtube.com/watch?v=SHl__q3qGIU" 22
        , Lesson "Débora Aladim" "Aula completa: Vinda da corte portuguesa e independência do Brasil" "https://www.youtube.com/watch?v=3zj6BDybg1I" 44
        ]
      )
    , ( "brasil-imperio"
      , [ Lesson "Parabólica" "Aulão de Brasil Império para o ENEM" "https://www.youtube.com/watch?v=G3s7id2myvo" 31
        , Lesson "Débora Aladim" "Resumo de história: Segundo reinado" "https://www.youtube.com/watch?v=Nir4-ql0U6s" 27
        , Lesson "Se Liga Nessa História" "Revisão ENEM: Segunda Guerra Mundial e Segundo Reinado" "https://www.youtube.com/watch?v=jarNzMrn3HE" 46
        , Lesson "Descomplica" "Segundo Reinado" "https://www.youtube.com/watch?v=bQ4DGHCD4aw" 9
        , Lesson "Curso Enem Gratuito" "Revoltas regenciais: Quais são e principais acontecimentos" "https://www.youtube.com/watch?v=pDTmGHOOUVU" 11
        , Lesson "Curso Enem Gratuito" "Movimento abolicionista brasileiro" "https://www.youtube.com/watch?v=9ulPv4OS5g0" 8
        , Lesson "Débora Aladim" "Tudo que você precisa saber sobre o primeiro reinado · Em Petrópolis!" "https://www.youtube.com/watch?v=TzwFrYCd-6M" 28
        , Lesson "Débora Aladim" "História da escravidão no Brasil e proclamação da república (Aula completa)" "https://www.youtube.com/watch?v=qqSRyVsbjXE" 74
        ]
      )
    , ( "brasil-republica"
      , [ Lesson "Parabólica" "República velha para o ENEM" "https://www.youtube.com/watch?v=8PAMZzDvN1A" 40
        , Lesson "Débora Aladim" "Resumo de história: República oligárquica" "https://www.youtube.com/watch?v=FmGVa7W--mg" 25
        , Lesson "Descomplica" "República Velha no ENEM: coronelismo, Canudos, Vacina e Chibata" "https://www.youtube.com/watch?v=wDnNIOxKUuM" 65
        , Lesson "Se Liga Nessa História" "Governo Washington Luís, crise de 1929 e Revolução de 1930" "https://www.youtube.com/watch?v=TSb28pnprKo" 13
        , Lesson "Curso Enem Gratuito" "República populista, ditadura militar e Nova República" "https://www.youtube.com/watch?v=9XjtTAEcd1A" 20
        , Lesson "Se Liga Nessa História" "Governo Sarney: Da ditadura à democracia" "https://www.youtube.com/watch?v=v4kmxgwoM1Y" 33
        , Lesson "Débora Aladim" "Tudo que você precisa saber sobre a era Vargas: Tá longo, Mas vale a pena!" "https://www.youtube.com/watch?v=jQU6Ojetq8M" 58
        , Lesson "Débora Aladim" "Live de revisão ENEM 2025 · Era Vargas e república Velha" "https://www.youtube.com/watch?v=1olQ37UbFW4" 89
        ]
      )
    , ( "era-vargas"
      , [ Lesson "Parabólica" "A Era Vargas fácil!" "https://www.youtube.com/watch?v=6JVTgiRbR9o" 21
        , Lesson "Débora Aladim" "Tudo que você precisa saber sobre a Era Vargas" "https://www.youtube.com/watch?v=jQU6Ojetq8M" 58
        , Lesson "Professor Ferretto" "Era Vargas no ENEM e vestibulares: Resumo completo" "https://www.youtube.com/watch?v=VWmSO9K-Eg4" 22
        , Lesson "Descomplica" "Era Vargas: Resumo em mapa mental para o ENEM" "https://www.youtube.com/watch?v=TiJBt5RrA-E" 9
        , Lesson "Curso Enem Gratuito" "Estado Novo (Era Vargas): Resumo para o ENEM" "https://www.youtube.com/watch?v=Biv7yyLtKwg" 11
        , Lesson "Se Liga Nessa História" "Getúlio Vargas: Direita ou esquerda?" "https://www.youtube.com/watch?v=sXdS3YAi53g" 36
        ]
      )
    , ( "ditadura-militar"
      , [ Lesson "Parabólica" "Ditadura militar para o ENEM" "https://www.youtube.com/watch?v=4ceFMDndn_0" 59
        , Lesson "Débora Aladim" "Tudo sobre a ditadura militar (1964-1985)" "https://www.youtube.com/watch?v=0A8fvJKzhcc" 97
        , Lesson "Descomplica" "Ditadura Militar no Brasil" "https://www.youtube.com/watch?v=HGrq8Eit31E" 10
        , Lesson "Se Liga Nessa História" "Como foi o governo João Goulart e o golpe de 1964?" "https://www.youtube.com/watch?v=t9TeGJbpcbo" 32
        , Lesson "Curso Enem Gratuito" "Ditadura militar: O período retratado em Ainda Estou Aqui" "https://www.youtube.com/watch?v=D4TMrqvunls" 15
        , Lesson "Curso Enem Gratuito" "Ditadura militar: Economia, resistência e abertura" "https://www.youtube.com/watch?v=J-cqui6jFps" 10
        , Lesson "Débora Aladim" "Governo Jango e golpe militar em 5 minutos!" "https://www.youtube.com/watch?v=0zgUvhGq7ZM" 8
        , Lesson "Débora Aladim" "Resumo de História: Governo José Sarney" "https://www.youtube.com/watch?v=aUUXlXCTUvw" 9
        ]
      )
    , ( "mundo-contemporaneo"
      , [ Lesson "Parabólica" "Como foi a Guerra Fria entre Estados Unidos e União Soviética?" "https://www.youtube.com/watch?v=MmAoXdiwfWQ" 39
        , Lesson "Débora Aladim" "Guerra Fria: Resumo" "https://www.youtube.com/watch?v=eQ08AS5ZHQQ" 25
        , Lesson "Se Liga Nessa História" "Revisão ENEM: Segunda Guerra Mundial e Segundo Reinado" "https://www.youtube.com/watch?v=jarNzMrn3HE" 46
        , Lesson "Descomplica" "Primeira Guerra Mundial: Resumo" "https://www.youtube.com/watch?v=6P89N-WrnLk" 5
        , Lesson "Parabólica" "A Segunda Guerra Mundial para o ENEM" "https://www.youtube.com/watch?v=oED4cWntSAg" 49
        , Lesson "Débora Aladim" "Primeira Guerra Mundial: Aula completa" "https://www.youtube.com/watch?v=Xi8Vj7aDcvg" 57
        , Lesson "Débora Aladim" "Imperialismo: A aula mais completa de todos os tempos" "https://www.youtube.com/watch?v=hApq0SEfJOE" 85
        , Lesson "Débora Aladim" "50 minutos em 5: Crise de 1929" "https://www.youtube.com/watch?v=q8Kg1exQzIU" 5
        , Lesson "Débora Aladim" "Resumo de História: Nazismo e fascismo · Período entre Guerras" "https://www.youtube.com/watch?v=Mzb-TIfKeW0" 30
        , Lesson "Débora Aladim" "Resumo de História: 2a guerra mundial" "https://www.youtube.com/watch?v=75eeykQFbdU" 31
        , Lesson "Débora Aladim" "Resumo de História: Guerra da coreia (1950-1953)" "https://www.youtube.com/watch?v=qHYOoGNAQpo" 10
        , Lesson "Débora Aladim" "Guerra do vietnã em 5 minutos!" "https://www.youtube.com/watch?v=Eq8snF_OMlY" 6
        ]
      )
    , ( "cartografia-clima"
      , [ Lesson "Ricardo Marcílio" "Escala geográfica (cartografia) - Como calcular?" "https://www.youtube.com/watch?v=SrAjhOycwUY" 18
        , Lesson "Geobrasil" "O que é Cartografia, Pra que serve a Cartografia?" "https://www.youtube.com/watch?v=D8epgQaSgU0" 14
        , Lesson "GabaritaGeo" "Tudo sobre cartografia" "https://www.youtube.com/watch?v=HP8u4gYo-JM" 23
        , Lesson "Descomplica" "Cartografia: Fuso Horário - Resumo para o ENEM: Geografia" "https://www.youtube.com/watch?v=gGbSF7-Gkbc" 5
        , Lesson "Curso Enem Gratuito" "Fusos horários: Resumo para o ENEM" "https://www.youtube.com/watch?v=KjGuSTxKm1w" 9
        , Lesson "Professor Ferretto" "Escalas numéricas: Teoria e exemplos" "https://www.youtube.com/watch?v=qrix-SCMvjA" 23
        , Lesson "Descomplica" "Cartografia" "https://www.youtube.com/watch?v=tR_rXa4BdpE" 10
        , Lesson "Descomplica" "Geografia: Cartografia · Minuto resumo" "https://www.youtube.com/watch?v=tEm3J3Ex1Kw" 1
        ]
      )
    , ( "relevo-solo"
      , [ Lesson "Ricardo Marcílio" "Geologia - Tipos de rochas (aula completa)" "https://www.youtube.com/watch?v=JTma-7fu-eA" 27
        , Lesson "Geobrasil" "Classificação dos Relevos" "https://www.youtube.com/watch?v=BccU6aDEuC0" 13
        , Lesson "GabaritaGeo" "Relevo: Tudo em 36 minutos" "https://www.youtube.com/watch?v=LpNzFhdhx6Q" 36
        , Lesson "Descomplica" "Geologia" "https://www.youtube.com/watch?v=CYyB9PGgyIc" 12
        , Lesson "Curso Enem Gratuito" "Teoria das placas tectônicas" "https://www.youtube.com/watch?v=fPYYFhx-Fl8" 7
        , Lesson "Curso Enem Gratuito" "Agentes modeladores do relevo" "https://www.youtube.com/watch?v=eNC-NXx1pUw" 10
        , Lesson "Descomplica" "Estrutura da Terra · Resumo para o ENEM: Geografia" "https://www.youtube.com/watch?v=_iF37ZBwaOc" 4
        , Lesson "Descomplica" "Erosão e intemperismo · Mapa mental" "https://www.youtube.com/watch?v=E9oeChbKvwI" 7
        ]
      )
    , ( "clima-vegetacao"
      , [ Lesson "Ricardo Marcílio" "Clima do Brasil (Aula completa)" "https://www.youtube.com/watch?v=bEQz0HijQpA" 54
        , Lesson "Geobrasil" "Climas do Brasil" "https://www.youtube.com/watch?v=zd8R5BLWjyM" 11
        , Lesson "GabaritaGeo" "Tudo sobre clima no Brasil" "https://www.youtube.com/watch?v=bdTitNf153c" 49
        , Lesson "Descomplica" "Clima: Elementos e fatores" "https://www.youtube.com/watch?v=D3YQ6zl3-2M" 15
        , Lesson "Curso Enem Gratuito" "Domínios morfoclimáticos brasileiros" "https://www.youtube.com/watch?v=HU12Q4iEZ0s" 9
        , Lesson "Curso Enem Gratuito" "El Niño e La Niña: Conceitos, causas e consequências" "https://www.youtube.com/watch?v=4HpSlVf1L9A" 8
        , Lesson "Descomplica" "Biomas brasileiros · Parte 1 · Geografia · Mapa Mental" "https://www.youtube.com/watch?v=WYkUVasw-DY" 12
        , Lesson "Descomplica" "Biomas brasileiros · Parte 2 · Geografia · Mapa Mental" "https://www.youtube.com/watch?v=c5a8yPpmyVA" 7
        ]
      )
    , ( "agua-energia"
      , [ Lesson "Ricardo Marcílio" "Hidrografia (aula completa)" "https://www.youtube.com/watch?v=kaHwgUCIKFI" 43
        , Lesson "Geobrasil" "Hidrografia Brasileira" "https://www.youtube.com/watch?v=WG_8YG9nnEg" 14
        , Lesson "GabaritaGeo" "Petróleo - Fonte de energias - Geografia" "https://www.youtube.com/watch?v=JrlLzV-7hDY" 12
        , Lesson "Descomplica" "Fontes de energia no Brasil" "https://www.youtube.com/watch?v=BKk-4bj4awc" 5
        , Lesson "Curso Enem Gratuito" "Bacias hidrográficas brasileiras" "https://www.youtube.com/watch?v=d0ScmqutGxc" 14
        , Lesson "Curso Enem Gratuito" "As fontes de energia no Brasil" "https://www.youtube.com/watch?v=FlGrmIGGrAc" 13
        , Lesson "Descomplica" "Bacias Hidrográficas Brasileiras · O que estudar para o Enem? Geografia" "https://www.youtube.com/watch?v=yOmrH7fswdc" 4
        , Lesson "Descomplica" "Vamos falar sobre o Ciclo da Água?! · Biologia" "https://www.youtube.com/watch?v=dXTo4rw-oro" 4
        , Lesson "Descomplica" "Fontes de energia renováveis e não renováveis" "https://www.youtube.com/watch?v=bdgYTLW4ec4" 4
        , Lesson "Descomplica" "A Rede de Transportes · Extensivo Geografia" "https://www.youtube.com/watch?v=GR1yxFP2c-w" 5
        ]
      )
    , ( "populacao"
      , [ Lesson "Ricardo Marcílio" "População (demografia)" "https://www.youtube.com/watch?v=0K3t7Kfo7RY" 48
        , Lesson "Geobrasil" "Migração" "https://www.youtube.com/watch?v=UtKfMDgu3A4" 17
        , Lesson "GabaritaGeo" "Geografia explica: População brasileira (demografia)" "https://www.youtube.com/watch?v=h39f68Hmx2Y" 13
        , Lesson "Descomplica" "População Brasileira: Transição Demográfica e Urbanização" "https://www.youtube.com/watch?v=XfjPDQRZ8v4" 9
        , Lesson "Curso Enem Gratuito" "Transição demográfica: o que é, gráficos e fases" "https://www.youtube.com/watch?v=z6i4fD-6TNo" 12
        , Lesson "Descomplica" "O Processo de Urbanização no Mundo · Extensivo Geografia" "https://www.youtube.com/watch?v=vDcdpifQf2o" 4
        , Lesson "Descomplica" "Urbanização no ENEM 2026: hierarquia urbana, conurbação e megalópole · Ricardo Marcilio" "https://www.youtube.com/watch?v=nMi6d5Uu6Fs" 67
        ]
      )
    , ( "urbanizacao"
      , [ Lesson "Ricardo Marcílio" "Geografia Urbana (Urbanização)" "https://www.youtube.com/watch?v=jPZyKuMrAj4" 44
        , Lesson "Geobrasil" "Urbanização Brasileira" "https://www.youtube.com/watch?v=g-DEwpP2xuM" 16
        , Lesson "GabaritaGeo" "Urbanização brasileira" "https://www.youtube.com/watch?v=j9596YC6zjo" 25
        , Lesson "Descomplica" "População Brasileira: Transição Demográfica e Urbanização" "https://www.youtube.com/watch?v=XfjPDQRZ8v4" 9
        , Lesson "Curso Enem Gratuito" "Urbanização: Histórico, causas e consequências" "https://www.youtube.com/watch?v=hhCGjVViqsc" 8
        ]
      )
    , ( "campo-ambiente"
      , [ Lesson "Ricardo Marcílio" "Agricultura: Sistemas agrícolas e modos de produção (AULA COMPLETA)" "https://www.youtube.com/watch?v=bsybqtxDjyk" 52
        , Lesson "Geobrasil" "Sistemas Agropecuários de Produção" "https://www.youtube.com/watch?v=6U5jW1Tr_zc" 11
        , Lesson "GabaritaGeo" "Geografia - Relações de trabalho no campo" "https://www.youtube.com/watch?v=85OXu2MDwbg" 8
        , Lesson "Descomplica" "Agricultura: Tipos e Sistemas" "https://www.youtube.com/watch?v=PdUThivDuN8" 9
        , Lesson "Curso Enem Gratuito" "Atividades agrícolas no Brasil" "https://www.youtube.com/watch?v=1nf8Oz82l7E" 12
        , Lesson "Descomplica" "A Evolução da Atividade Industrial no Brasil: de Vargas a Geisel · Extensivo Geografia" "https://www.youtube.com/watch?v=PYywveYf3DI" 5
        , Lesson "Descomplica" "Agricultura no Brasil: Quer que desenhe" "https://www.youtube.com/watch?v=5BDDygVfc98" 27
        , Lesson "Descomplica" "Revolução verde · Geografia" "https://www.youtube.com/watch?v=e4ABcrUWy3E" 10
        ]
      )
    , ( "globalizacao"
      , [ Lesson "Ricardo Marcílio" "Globalização (aula completa)" "https://www.youtube.com/watch?v=QGvwWyP1S4o" 24
        , Lesson "Geobrasil" "O que é Globalização (Part 1)" "https://www.youtube.com/watch?v=5STtrQ7M4Xc" 9
        , Lesson "GabaritaGeo" "Geografia explica: O que é Globalização" "https://www.youtube.com/watch?v=zoiqjFFS3qU" 28
        , Lesson "Descomplica" "Geopolítica mundial - Parte 1" "https://www.youtube.com/watch?v=Uhgh6cAOhCg" 12
        , Lesson "Professor Ferretto" "Blocos econômicos: Os 4 níveis que você precisa saber para o ENEM" "https://www.youtube.com/watch?v=S78dOjqA9zQ" 17
        , Lesson "Curso Enem Gratuito" "Globalização: Conceito, pilares e ferramentas" "https://www.youtube.com/watch?v=w_vIXOXb7ls" 8
        , Lesson "Descomplica" "Globalização" "https://www.youtube.com/watch?v=h5WjNMGztvE" 5
        , Lesson "Descomplica" "Blocos econômicos · Geografia · Mapa Mental" "https://www.youtube.com/watch?v=tFGlxXZSTqY" 11
        ]
      )
    , ( "filosofia-antiga"
      , [ Lesson "Isto não é Filosofia" "Pré-socráticos" "https://www.youtube.com/watch?v=Q09AzB1vaQQ" 82
        , Lesson "Parabólica" "Revisão de Sócrates, Platão e Aristóteles para o ENEM e vestibulares" "https://www.youtube.com/watch?v=8Xe-pULgnmA" 83
        , Lesson "Descomplica" "Sócrates: Mapa mental para o ENEM" "https://www.youtube.com/watch?v=i3zVNLz3rFE" 13
        , Lesson "Isto não é Filosofia" "O que Platão quis dizer com a alegoria da caverna?" "https://www.youtube.com/watch?v=VkHI3kxAfMU" 4
        , Lesson "Parabólica" "Aristóteles" "https://www.youtube.com/watch?v=gXTSJUrFFQ0" 31
        , Lesson "Descomplica" "Platão" "https://www.youtube.com/watch?v=-R2nayquhJo" 5
        , Lesson "Descomplica" "Descartes · Filosofia" "https://www.youtube.com/watch?v=MgGz6YCc72U" 8
        ]
      )
    , ( "filosofia-moderna"
      , [ Lesson "Isto não é Filosofia" "David Hume, o filósofo mais importante da Filosofia Moderna" "https://www.youtube.com/watch?v=OYkukSJjksM" 6
        , Lesson "Parabólica" "Epistemologia: Empirismo e racionalismo" "https://www.youtube.com/watch?v=obvVUCruReQ" 46
        , Lesson "Descomplica" "Immanuel Kant: Conhecimento, moral e liberdade" "https://www.youtube.com/watch?v=fZlWL9ECDW0" 5
        , Lesson "Isto não é Filosofia" "Penso, logo existo, de Descartes" "https://www.youtube.com/watch?v=4pRfMyfb0ek" 7
        , Lesson "Curso Enem Gratuito" "Immanuel Kant: Filosofia para o ENEM" "https://www.youtube.com/watch?v=L6VcRtukyMo" 22
        ]
      )
    , ( "filosofia-etica-politica"
      , [ Lesson "Isto não é Filosofia" "O estado de natureza de Thomas Hobbes" "https://www.youtube.com/watch?v=JXwh8kSuDTM" 7
        , Lesson "Parabólica" "Contrato social de Hobbes, Locke e Rousseau" "https://www.youtube.com/watch?v=vVwckAou7LY" 24
        , Lesson "Descomplica" "Maquiavel: O Segredo do Poder e da Política" "https://www.youtube.com/watch?v=Q7r97TvjW-I" 4
        , Lesson "Isto não é Filosofia" "Imperativo categórico de Kant (para iniciantes)" "https://www.youtube.com/watch?v=ldLz-7avFg4" 7
        , Lesson "Parabólica" "Aristóteles para o ENEM: Ética" "https://www.youtube.com/watch?v=FHF1HBpjLXw" 14
        , Lesson "Curso Enem Gratuito" "John Locke e o contrato social" "https://www.youtube.com/watch?v=rSNRBQrkiuA" 10
        , Lesson "Descomplica" "Aristóteles · Ética e política · Filosofia" "https://www.youtube.com/watch?v=0F8H9QgrYcI" 5
        , Lesson "Descomplica" "Contratualismo · Filosofia" "https://www.youtube.com/watch?v=_Rk7yRwrpQA" 7
        ]
      )
    , ( "sociologia-classica"
      , [ Lesson "Parabólica" "Durkheim, Weber e Marx" "https://www.youtube.com/watch?v=s9rk_2TbWAY" 5
        , Lesson "Descomplica" "Trabalho e capitalismo: o que Marx, Durkheim e Weber diriam da escala 6x1" "https://www.youtube.com/watch?v=MKNpcJMA2Go" 57
        , Lesson "Parabólica" "Émile Durkheim, fatos sociais e suicídio para o ENEM" "https://www.youtube.com/watch?v=L-A8u46YUss" 21
        , Lesson "Parabólica" "Karl Marx para o ENEM" "https://www.youtube.com/watch?v=FJ7FwQsDWvk" 24
        , Lesson "Curso Enem Gratuito" "Mais-valia: Sociologia para o ENEM" "https://www.youtube.com/watch?v=O4JBef0i5IM" 11
        , Lesson "Descomplica" "Max Weber e a ação social: Resumão para o ENEM" "https://www.youtube.com/watch?v=L2cNwm2DXho" 20
        , Lesson "Descomplica" "Émile Durkheim · Mapa mental" "https://www.youtube.com/watch?v=2zwXhDCuJgs" 4
        , Lesson "Descomplica" "Max Weber em Mapa Mental" "https://www.youtube.com/watch?v=rIDG6g1spSE" 17
        , Lesson "Descomplica" "Karl Marx · Filosofia · Mapa Mental" "https://www.youtube.com/watch?v=o4WmwI8QkU4" 8
        ]
      )
    , ( "sociologia-cultura-trabalho"
      , [ Lesson "Parabólica" "A indústria cultural e a aura da arte em walter benjamin" "https://www.youtube.com/watch?v=5lqXIZJBGak" 30
        , Lesson "Descomplica" "Cultura em Filosofia e Sociologia" "https://www.youtube.com/watch?v=cFwHzS1gPvE" 17
        , Lesson "Curso Enem Gratuito" "Etnocentrismo: Significado, exemplos e pensadores" "https://www.youtube.com/watch?v=iqRsJ5KXaK0" 8
        , Lesson "Curso Enem Gratuito" "Relativismo cultural: Perspectiva pluralista e diversidade" "https://www.youtube.com/watch?v=Shj8Dh_NLxw" 8
        , Lesson "Curso Enem Gratuito" "Conceito de gênero: A construção social do sexo" "https://www.youtube.com/watch?v=N0XO9nVXP-E" 9
        , Lesson "Débora Aladim" "História do racismo estrutural e ações afirmativas: Aula completa" "https://www.youtube.com/watch?v=UdcKVhu_ilk" 26
        ]
      )
    , ( "trabalho-desigualdade"
      , [ Lesson "Parabólica" "As concepções de trabalho ao longo da história" "https://www.youtube.com/watch?v=hCfcljXGIVg" 33
        , Lesson "GabaritaGeo" "Taylorismo, fordismo e toyotismo" "https://www.youtube.com/watch?v=KlV8X6y6qjs" 7
        , Lesson "Descomplica" "Como Henry Ford criou o fordismo e transformou a indústria" "https://www.youtube.com/watch?v=eTwsag5Mc9U" 10
        , Lesson "Descomplica" "Mais-valia, uberização, taylorismo, fordismo e toyotismo" "https://www.youtube.com/watch?v=uCtPfxjSdyM" 76
        , Lesson "Curso Enem Gratuito" "Uberização do trabalho: Definição e características" "https://www.youtube.com/watch?v=AbudT0dKF-c" 10
        , Lesson "Curso Enem Gratuito" "Desigualdade social no Brasil" "https://www.youtube.com/watch?v=eA6ZGPKJ8xg" 15
        ]
      )
    , ( "cidadania-direitos"
      , [ Lesson "Parabólica" "Movimentos sociais e minorias" "https://www.youtube.com/watch?v=qVKlaY4QoAk" 20
        , Lesson "Descomplica" "Estado, cidadania e movimentos sociais no ENEM" "https://www.youtube.com/watch?v=pAn-VqXgjd8" 60
        , Lesson "Parabólica" "A Declaração Universal dos Direitos Humanos" "https://www.youtube.com/watch?v=tqmp8PDDeaM" 16
        , Lesson "Débora Aladim" "A conquista de direitos no Brasil: Civis, sociais e políticos" "https://www.youtube.com/watch?v=zdNuzFRIL0A" 18
        , Lesson "Brasil Escola" "Os três poderes: o que são e como funcionam?" "https://www.youtube.com/watch?v=YmVvftbPA2s" 10
        , Lesson "Professor Ferretto" "3 movimentos sociais estratégicos para o ENEM" "https://www.youtube.com/watch?v=zgo3eGJdqKs" 12
        , Lesson "Descomplica" "Direitos Civis, Políticos e Sociais" "https://www.youtube.com/watch?v=KMaT5UY3qC4" 10
        , Lesson "Descomplica" "Movimentos Sociais" "https://www.youtube.com/watch?v=nu505BvywsU" 20
        , Lesson "Descomplica" "Problemas e Fenômenos Sociais" "https://www.youtube.com/watch?v=j4P8NyPRuQ4" 15
        ]
      )
    , ( "terminal-git"
      , [ Lesson "Mateus Muller" "O que é pipe no Linux? Como combinar comandos" "https://www.youtube.com/watch?v=enJ21TJ8rFQ" 10
        , Lesson "Bóson Treinamentos" "Redirecionamento e pipes no Linux: stdin, stdout, stderr" "https://www.youtube.com/watch?v=H9J_JG9oxl4" 18
        , Lesson "Fabio Akita" "Entendendo Git (não é um tutorial!)" "https://www.youtube.com/watch?v=6Czd1Yetaac" 64
        , Lesson "Dias de Dev" "Recuperando trabalho perdido com Git reflog" "https://www.youtube.com/watch?v=QFIXG_7nWE8" 5
        ]
      )
    , ( "haskell-basico"
      , [ Lesson "David Sena" "Introdução ao Haskell" "https://www.youtube.com/watch?v=HTYsItc6a_Y" 46
        , Lesson "UFABC HAL" "Programação Funcional em Haskell: Tipos de dados algébricos" "https://www.youtube.com/watch?v=u3TRRMQKnf8" 40
        , Lesson "UFABC HAL" "Programação Funcional em Haskell: Funções de alta ordem" "https://www.youtube.com/watch?v=TqLtexmxdko" 32
        , Lesson "UFABC HAL" "Programação Funcional em Haskell: Laziness" "https://www.youtube.com/watch?v=YjeLCT9h4Rk" 21
        ]
      )
    , ( "como-computador-funciona"
      , [ Lesson "GV ensino" "Universalidade das portas NAND e NOR (parte 1)" "https://www.youtube.com/watch?v=QrJZERCifGU" 18
        , Lesson "Prof. Luiz Freitas" "Base binária: Complemento de 1 e complemento de 2" "https://www.youtube.com/watch?v=XrV5c871pSQ" 9
        , Lesson "DesCOMPlica, Oliba!" "Ciclo de busca, decodificação e execução de instruções pela CPU" "https://www.youtube.com/watch?v=kEhztbcUBcg" 21
        , Lesson "Fabio Akita" "O guia hardcore de introdução à computação" "https://www.youtube.com/watch?v=8G80nuEyDN4" 78
        ]
      )
    , ( "matematica-discreta"
      , [ Lesson "UNIVESP" "Fundamentos Matemáticos da Computação: Indução matemática" "https://www.youtube.com/watch?v=C3Qyl25a1h8" 25
        , Lesson "Professor Aquino" "Prova por contradição ou prova por absurdo" "https://www.youtube.com/watch?v=YsMu7GrYvGs" 26
        , Lesson "Professor Possani" "Princípio da casa do pombo" "https://www.youtube.com/watch?v=GuSltr_841A" 21
        , Lesson "André Costa" "Relação de equivalência" "https://www.youtube.com/watch?v=QiLFcc5RS8w" 14
        ]
      )
    , ( "algebra-linear"
      , [ Lesson "Principia Matemática" "O que é uma matriz? De onde surge e para que serve?" "https://www.youtube.com/watch?v=YgVz-aqYeNU" 18
        , Lesson "UNIVESP" "Álgebra Linear: Transformações lineares planas" "https://www.youtube.com/watch?v=NrzNe_AJeCs" 15
        , Lesson "Matemática Universitária" "Método da eliminação de Gauss" "https://www.youtube.com/watch?v=dzmawu5f01s" 19
        , Lesson "Matemateca - Ester Velasquez" "O que são autovalores e autovetores? Exercícios passo a passo" "https://www.youtube.com/watch?v=3UzV21Ak3uc" 21
        ]
      )
    , ( "probabilidade"
      , [ Lesson "Didática Tech" "Entenda o teorema de Bayes" "https://www.youtube.com/watch?v=I643PqSrETM" 20
        , Lesson "UNIVESP" "Estatística e Probabilidade: Variáveis aleatórias e valores esperados" "https://www.youtube.com/watch?v=BdhPs55w9o0" 23
        , Lesson "Professor Douglas Maioli" "Esperança (valor esperado), variância e desvio padrão" "https://www.youtube.com/watch?v=bD8q4xbVCwI" 28
        , Lesson "Intervalo de Confiança" "Entropia de Shannon" "https://www.youtube.com/watch?v=Kg5F-tNhddU" 13
        ]
      )
    , ( "typeclasses"
      , [ Lesson "UFABC HAL" "Programação Funcional em Haskell: Classe Functor" "https://www.youtube.com/watch?v=7SuH3ymEG9M" 21
        , Lesson "UFABC HAL" "Programação Funcional em Haskell: Classe Applicative" "https://www.youtube.com/watch?v=DUmGOabTgnc" 21
        , Lesson "UFABC HAL" "Programação Funcional em Haskell: Classe Monad" "https://www.youtube.com/watch?v=GTWZbeuOwb8" 22
        , Lesson "UFABC HAL" "Programação Funcional em Haskell: Monad State" "https://www.youtube.com/watch?v=_yKJ2ft9Lg4" 30
        ]
      )
    , ( "haskell-aplicado"
      , [ Lesson "Edil Medeiros" "Gerenciando projetos em Haskell: Cabal, Stack e módulos" "https://www.youtube.com/watch?v=oYVRhLCKEQM" 112
        , Lesson "UFABC HAL" "Testes de propriedades com QuickCheck" "https://www.youtube.com/watch?v=w1N9ecrABBA" 39
        , Lesson "UFABC HAL" "Programação Funcional em Haskell: Monad Reader" "https://www.youtube.com/watch?v=JGPz38LoOwQ" 25
        , Lesson "UFABC HAL" "Programação Funcional em Haskell: Profile do projeto" "https://www.youtube.com/watch?v=KtNEdwnPawc" 33
        ]
      )
    , ( "concorrencia-haskell"
      , [ Lesson "Augusto Galego" "Concorrência é diferente de paralelismo" "https://www.youtube.com/watch?v=74RLgpAV6LQ" 12
        , Lesson "UFABC HAL" "Concorrência em Haskell: Threads e forkIO" "https://www.youtube.com/watch?v=JTqXzLlNEow" 15
        , Lesson "UFABC HAL" "Concorrência em Haskell: Async" "https://www.youtube.com/watch?v=hfqOYselemo" 24
        , Lesson "Philipp Hagenlocher" "Haskell for Imperative Programmers: Software Transactional Memory (STM) (em inglês)" "https://www.youtube.com/watch?v=2lll2VbX8Vc" 24
        ]
      )
    , ( "tipos-avancados"
      , [ Lesson "UFABC HAL" "Desenvolvimento Orientado a Tipos: GADTs" "https://www.youtube.com/watch?v=2O9nMkuxyrg" 28
        , Lesson "UFABC HAL" "Desenvolvimento Orientado a Tipos: Vetores indexáveis seguros" "https://www.youtube.com/watch?v=ewad2vlEhmU" 36
        , Lesson "UFABC HAL" "Desenvolvimento Orientado a Tipos: Higher rank types" "https://www.youtube.com/watch?v=SWbKSjXGTQo" 23
        ]
      )
    , ( "teoria-categorias"
      , [ Lesson "Kaique Roberto" "Teoria das categorias para não matemáticos" "https://www.youtube.com/watch?v=11_E5iWEMBg" 10
        , Lesson "Bartosz Milewski" "Category Theory: Natural transformations (em inglês)" "https://www.youtube.com/watch?v=2LJC-XD5Ffo" 51
        , Lesson "Bartosz Milewski" "Category Theory: The Yoneda lemma (em inglês)" "https://www.youtube.com/watch?v=BiWqNdtptDI" 36
        , Lesson "A Byte of Code" "A monad is a monoid in the category of endofunctors. What's the problem? (em inglês)" "https://www.youtube.com/watch?v=ENo_B8CZNRQ" 4
        ]
      )
    , ( "estruturas-dados"
      , [ Lesson "Augusto Galego" "Big O notation: Explicação para entrevistas" "https://www.youtube.com/watch?v=g-hIXvdDeZk" 23
        , Lesson "Professor Mario" "Intuição sobre vetores autodimensionáveis e análise amortizada" "https://www.youtube.com/watch?v=xRRPinoDGKU" 12
        , Lesson "Programação Dinâmica" "O que é árvore AVL, propriedades e por que é balanceada" "https://www.youtube.com/watch?v=l8IBdCb2BWA" 20
        , Lesson "Programe seu futuro" "O que é e como funciona a tabela hash?" "https://www.youtube.com/watch?v=S-GP1UlmstU" 25
        ]
      )
    , ( "algoritmos"
      , [ Lesson "UNIVESP" "Projeto e Análise de Algoritmos: Introdução à programação dinâmica" "https://www.youtube.com/watch?v=G3pJMPqWeVw" 18
        , Lesson "Carla Quem Disse" "Algoritmos gulosos e problema das tarefas compatíveis" "https://www.youtube.com/watch?v=PCMcGPknMwk" 30
        , Lesson "Carla Quem Disse" "Método mestre (resolvendo recorrências)" "https://www.youtube.com/watch?v=6FcHxGcZnIQ" 24
        ]
      )
    , ( "algoritmos-avancados"
      , [ Lesson "Prof. Alexandre Levada" "Fluxo em redes" "https://www.youtube.com/watch?v=u6p4X8kW7Sw" 10
        , Lesson "Prof. Alexandre Levada" "O algoritmo de Ford-Fulkerson" "https://www.youtube.com/watch?v=TPKNPWdZxhA" 8
        , Lesson "Professor Mario" "Análise de tempo esperado do quicksort aleatorizado" "https://www.youtube.com/watch?v=6CPIDoA6ZwI" 13
        , Lesson "Professor Mario" "Algoritmos de aproximação: Cobertura por vértices" "https://www.youtube.com/watch?v=79W48BUR7Ks" 19
        ]
      )
    , ( "c-e-memoria"
      , [ Lesson "Augusto Galego" "Você sabe onde suas variáveis ficam? Stack vs heap" "https://www.youtube.com/watch?v=4wdFLj9gZZI" 17
        , Lesson "Mente Binária" "Engenharia reversa: Funções e pilha" "https://www.youtube.com/watch?v=j19hAw8oe5s" 21
        , Lesson "DesCOMPlica, Oliba!" "Hierarquia de memória: Cache L1, L2, L3 e localidades espacial e temporal" "https://www.youtube.com/watch?v=1WGq74ptXGw" 12
        , Lesson "xyve" "Catching memory errors in C (Address Sanitizer) (em inglês)" "https://www.youtube.com/watch?v=mGRjHN3PvkQ" 9
        ]
      )
    , ( "sistemas-operacionais"
      , [ Lesson "Prof. Bruno Ribas" "Aprendendo o fork()" "https://www.youtube.com/watch?v=xZpL7nIjNJQ" 13
        , Lesson "UNIVESP" "Sistemas Operacionais: Paginação" "https://www.youtube.com/watch?v=4EaBN98dk40" 22
        , Lesson "Ivan Süptitz" "Threads em C: Condição de corrida, mutex e semáforo" "https://www.youtube.com/watch?v=y73bgQNluBk" 7
        , Lesson "Andre Carvalho" "Journaling em sistemas de arquivos" "https://www.youtube.com/watch?v=xe7mSFMOq_s" 17
        ]
      )
    , ( "redes"
      , [ Lesson "Fabio Akita" "Como funciona sockets, cliente, servidor e a web?" "https://www.youtube.com/watch?v=lc6U93P4Sxw" 46
        , Lesson "Bóson Treinamentos" "O que é o handshake de três vias" "https://www.youtube.com/watch?v=1X-b7L0BzOk" 11
        , Lesson "Bóson Treinamentos" "O que é DNS - Domain Name System" "https://www.youtube.com/watch?v=oukRwnVAamo" 17
        , Lesson "Código Fonte TV" "SSL / TLS: Dicionário do programador" "https://www.youtube.com/watch?v=eOsGqXy2vmA" 11
        ]
      )
    , ( "bancos-de-dados"
      , [ Lesson "Augusto Galego" "Database indexes em 8 minutos" "https://www.youtube.com/watch?v=COurbijFW-o" 9
        , Lesson "Eduardo Ogasawara" "Planos de execução SQL no PostgreSQL e MySQL: EXPLAIN e custos" "https://www.youtube.com/watch?v=gsv_wAwojVU" 17
        , Lesson "Leonardo Zamariola" "Transaction isolation level: O segredo que nunca te contaram sobre bancos de dados" "https://www.youtube.com/watch?v=71_m6AJ6AuM" 22
        , Lesson "Eduardo Ogasawara" "Recuperação em banco de dados: Log, undo, redo e checkpoint" "https://www.youtube.com/watch?v=1PyHq93kWN4" 14
        ]
      )
    , ( "sistemas-distribuidos"
      , [ Lesson "Augusto Galego" "Sistemas distribuídos: Explicação de um dev sênior" "https://www.youtube.com/watch?v=Z_cXDqNE9zo" 18
        , Lesson "Pisani da ArcH" "Teorema CAP: A explicação definitiva" "https://www.youtube.com/watch?v=DQzstYrZwCA" 17
        , Lesson "GopherCon Latam" "Raft: Algoritmo de consenso para todos" "https://www.youtube.com/watch?v=nL7L3rgscMk" 28
        , Lesson "Augusto Galego" "Todo dev precisa entender isso: Idempotência" "https://www.youtube.com/watch?v=YNHKO_74sLU" 22
        ]
      )
    , ( "seguranca"
      , [ Lesson "Fabio Akita" "Entendendo conceitos básicos de criptografia (parte 1/2)" "https://www.youtube.com/watch?v=CcU5Kc_FN_4" 41
        , Lesson "UNIVESP" "Funções de hash, códigos de autenticação e números aleatórios" "https://www.youtube.com/watch?v=EH7_uI_N8gI" 23
        , Lesson "Codefólio" "Como identificar ameaças na engenharia de software? Threat modeling com STRIDE" "https://www.youtube.com/watch?v=a66LIPSbri8" 26
        , Lesson "Leandro Trindade" "Como funcionam buffer overflows" "https://www.youtube.com/watch?v=0AdJvo6DRto" 26
        ]
      )
    , ( "interpretadores"
      , [ Lesson "JotaLab" "Escrevendo um lexer do zero: 27 linhas de Python" "https://www.youtube.com/watch?v=DHHIXbRhNUU" 13
        , Lesson "JotaLab" "Escrevendo um parser do zero: 56 linhas de Python e Pratt" "https://www.youtube.com/watch?v=T7rVitZsFxo" 14
        , Lesson "JotaLab" "Como funciona um compilador: seguindo uma linha de código até virar bytes" "https://www.youtube.com/watch?v=1TUr7uHCrbw" 8
        , Lesson "Design Líquido" "Implementando uma linguagem de programação interpretada: Interpretador" "https://www.youtube.com/watch?v=OUt0s4F3jMk" 107
        ]
      )
    , ( "compiladores"
      , [ Lesson "Wilson Castello" "Compiladores: Geração de código intermediário" "https://www.youtube.com/watch?v=gtpkCNBZfZk" 42
        , Lesson "Wilson Castello" "Compiladores: Otimização de código" "https://www.youtube.com/watch?v=0jX0Ahojo1Y" 44
        , Lesson "Gopher Academy" "Generating Better Machine Code with SSA (em inglês)" "https://www.youtube.com/watch?v=uTMvKVma5ms" 35
        , Lesson "David Broman" "Register Allocation using Graph Coloring (em inglês)" "https://www.youtube.com/watch?v=eWp_-XCwN1A" 18
        ]
      )
    , ( "sistemas-de-tipos"
      , [ Lesson "Cristiano Vasconcellos" "Uma brevíssima introdução ao cálculo lambda" "https://www.youtube.com/watch?v=jvAkNij65W4" 25
        , Lesson "Davi Romero de Vasconcelos" "Lambda cálculo: Redução" "https://www.youtube.com/watch?v=jDCcpSbP0jo" 16
        , Lesson "Neelakantan Krishnaswami" "Review of Type Safety Proofs (em inglês)" "https://www.youtube.com/watch?v=CR58Ms5Q6Ws" 54
        , Lesson "Adam Jones" "Hindley-Milner helpers: substitutions, unification, instantiation, generalisation in TypeScript (em inglês)" "https://www.youtube.com/watch?v=K0Fu49yqEN4" 63
        ]
      )
    , ( "automatos-computabilidade"
      , [ Lesson "Carla Quem Disse" "Autômatos finitos determinísticos: Definições" "https://www.youtube.com/watch?v=0W_HK4MYKL8" 22
        , Lesson "Carla Quem Disse" "Transformando uma expressão regular em um AFN" "https://www.youtube.com/watch?v=uypUSVRzyEQ" 9
        , Lesson "Aulas de Computação" "Lema do bombeamento para linguagens regulares" "https://www.youtube.com/watch?v=0hbLhEdxuss" 18
        , Lesson "Carla Quem Disse" "O problema da parada" "https://www.youtube.com/watch?v=SgzrgOMf5Ts" 14
        ]
      )
    , ( "complexidade"
      , [ Lesson "Tem Ciência" "P vs NP: O problema matemático que pode mudar o mundo" "https://www.youtube.com/watch?v=O-OLFG0WJpc" 18
        , Lesson "UNIVESP" "Classes de problemas: Problemas P, NP e NP-completos" "https://www.youtube.com/watch?v=wsvXnmUHJX8" 22
        , Lesson "Cursos de Computação da UFAM" "Classes NP-difícil e NP-completo: Exemplos de redução polinomial" "https://www.youtube.com/watch?v=aFkw--yDyHY" 64
        , Lesson "Ciência Todo Dia" "O problema do caixeiro viajante explicado" "https://www.youtube.com/watch?v=Wtyl3Rh2gnA" 10
        ]
      )
    , ( "provas-formais"
      , [ Lesson "Adolfo Neto" "Uma introdução ao Lean 4" "https://www.youtube.com/watch?v=tfR_wCgIPcQ" 16
        , Lesson "Função Gama" "Introdução à formalização de provas matemáticas com Lean 4 (dia 1)" "https://www.youtube.com/watch?v=tKirtYyEc9o" 73
        , Lesson "Adolfo Neto" "Aprendendo Lean: Polimorfismo e listas" "https://www.youtube.com/watch?v=OfHyrzEPQe4" 32
        , Lesson "Strange Loop Conference" "Propositions as Types (em inglês)" "https://www.youtube.com/watch?v=IOiZatlZtGU" 43
        ]
      )
    , ( "machine-learning"
      , [ Lesson "Sandeco" "Aprenda regressão logística em 10 minutos" "https://www.youtube.com/watch?v=8oE5FLGPDXw" 11
        , Lesson "Daniel Hasan Dalip" "Regressão logística: Cálculo do gradiente" "https://www.youtube.com/watch?v=zIoznkDtaAc" 13
        , Lesson "Didática Tech" "O que é overfitting e underfitting?" "https://www.youtube.com/watch?v=IHAb3NHDahU" 13
        , Lesson "Iury Rosal" "Bias e variância: Fundamentos de machine learning" "https://www.youtube.com/watch?v=--NWR_1uIW0" 15
        ]
      )
    , ( "redes-neurais"
      , [ Lesson "Sandeco" "Backpropagation: Entenda de uma vez por todas" "https://www.youtube.com/watch?v=L3lbrdCTK9w" 10
        , Lesson "Aprendiz do Futuro" "Modelo Transformer: Mecanismo de atenção (self-attention)" "https://www.youtube.com/watch?v=9pEUkg_VHqg" 18
        , Lesson "Andrej Karpathy" "The spelled-out intro to neural networks and backpropagation: building micrograd (em inglês)" "https://www.youtube.com/watch?v=VMj-3S1tku0" 146
        , Lesson "Andrej Karpathy" "Let's build GPT: from scratch, in code, spelled out (em inglês)" "https://www.youtube.com/watch?v=kCc8FmEb1nY" 116
        ]
      )
    , ( "matrizes-sistemas"
      , [ Lesson "Equaciona com Paulo Pereira" "Matrizes: Conceitos Iniciais" "https://www.youtube.com/watch?v=lZ9onrdpusA" 13
        , Lesson "Equaciona com Paulo Pereira" "Determinantes: Ordens 1, 2 e 3 (Regra de Sarrus)" "https://www.youtube.com/watch?v=XaZZNxj26qU" 10
        , Lesson "Equaciona com Paulo Pereira" "Determinantes: O teorema de Laplace" "https://www.youtube.com/watch?v=726AOpEEXrw" 16
        , Lesson "Equaciona com Paulo Pereira" "Sistemas · Conceitos básicos (Equação linear)" "https://www.youtube.com/watch?v=mw0mEZ4DBsk" 8
        , Lesson "Equaciona com Paulo Pereira" "Escalonamento (Sistemas 3X3)" "https://www.youtube.com/watch?v=40LjiTXFuyY" 12
        , Lesson "Equaciona com Paulo Pereira" "Discussão e classificação de um sistema" "https://www.youtube.com/watch?v=s958ELGm2ps" 9
        ]
      )
    , ( "polinomios-complexos"
      , [ Lesson "Equaciona com Paulo Pereira" "Polinômios introdução (Definição, Coeficientes e grau) (1/12)" "https://www.youtube.com/watch?v=RevbMgyMQmg" 11
        , Lesson "Equaciona com Paulo Pereira" "Divisão de polinômios (4/12)" "https://www.youtube.com/watch?v=WjmENMLiKbc" 11
        , Lesson "Equaciona com Paulo Pereira" "Briot Ruffini · Divisão de polinômios (6/12)" "https://www.youtube.com/watch?v=wd8i0cxmS2c" 10
        , Lesson "Equaciona com Paulo Pereira" "Polinômios · T.F.A. e teorema da decomposição (8/12)" "https://www.youtube.com/watch?v=4x44C0qbz0g" 8
        , Lesson "Equaciona com Paulo Pereira" "Polinômios · Relações de Girard (11/12)" "https://www.youtube.com/watch?v=m2MSn45YCxY" 15
        , Lesson "Equaciona com Paulo Pereira" "Polinômios · Raízes complexas (10/12)" "https://www.youtube.com/watch?v=pvEXTNnfDKo" 13
        , Lesson "Equaciona com Paulo Pereira" "Complexos: Forma algébrica, Classificação e igualdade (Aula 3/14)" "https://www.youtube.com/watch?v=SeJ0eNKfxRg" 13
        , Lesson "Equaciona com Paulo Pereira" "Complexos: Operações na forma algébrica (+, -, X) (Aula 4/14)" "https://www.youtube.com/watch?v=va4iINd_Uic" 7
        , Lesson "Equaciona com Paulo Pereira" "Complexos: Divisão na forma algébrica (Aula 5/14)" "https://www.youtube.com/watch?v=AxMz26UaQjU" 7
        , Lesson "Equaciona com Paulo Pereira" "Complexos: Argumento (Aula 9/14)" "https://www.youtube.com/watch?v=bLEe2FPQb-s" 8
        , Lesson "Equaciona com Paulo Pereira" "Complexos: Forma trigonométrica (Ou polar) (Aula 10/14)" "https://www.youtube.com/watch?v=txFdo3x3vGs" 15
        , Lesson "Equaciona com Paulo Pereira" "Complexos: Potenciação (1ª fórmula de Moivre) (Aula 13/14)" "https://www.youtube.com/watch?v=A_fZaUU2qNo" 8
        ]
      )
    , ( "impulso-colisoes"
      , [ Lesson "Professor Boaro" "Quantidade de movimento · Dinâmica aula 27" "https://www.youtube.com/watch?v=_iZm9QwTluc" 20
        , Lesson "Professor Boaro" "Conservação da quantidade de movimento I · Dinâmica aula 29" "https://www.youtube.com/watch?v=mWG1L98Tugw" 26
        , Lesson "Professor Boaro" "Conservação da quantidade de movimento · Exercícios · Dinâmica · Aula 30" "https://www.youtube.com/watch?v=hlyV5D2s_mM" 30
        ]
      )
    , ( "equilibrio-corpos"
      , [ Lesson "Professor Boaro" "Estática · Mega aula completa" "https://www.youtube.com/watch?v=jQ131Wc8E1I" 46
        , Lesson "Professor Boaro" "Torque · Equilíbrio de um corpo extenso (II) · Estática · Aula 5" "https://www.youtube.com/watch?v=ztlhTx3PzDY" 34
        ]
      )
    , ( "gases-maquinas"
      , [ Lesson "Professor Boaro" "Estudo dos gases · Militar 2023" "https://www.youtube.com/watch?v=Oi_DxGuFLvM" 61
        , Lesson "Professor Boaro" "Estudo dos gases · Parte 2" "https://www.youtube.com/watch?v=nKA-AlxBmZ0" 60
        , Lesson "Professor Boaro" "Estudo dos gases · (Teoria + exercícios) · Aula 28" "https://www.youtube.com/watch?v=ZTCarNFMrHo" 92
        , Lesson "Professor Boaro" "Primeira lei da termodinâmica · Teoria + exercícios · Cai todo anooo!" "https://www.youtube.com/watch?v=5SWMTWvzYA8" 64
        , Lesson "Professor Boaro" "Primeira lei da termodinâmica · Termologia · Aula 16" "https://www.youtube.com/watch?v=kNzjPoNwU20" 19
        , Lesson "Professor Boaro" "Máquinas térmicas, Ciclo de Carnot e segunda lei da termodinâmica · Militar 2023" "https://www.youtube.com/watch?v=jOnrnbOCdss" 33
        ]
      )
    , ( "fisica-moderna"
      , [ Lesson "Física Total" "Modelo de Planck · quantização da energia (aula 4 de 8)" "https://www.youtube.com/watch?v=iSD_m4sXrf4" 14
        , Lesson "Física Total" "Efeito fotoelétrico · Einstein (aula 5 de 8)" "https://www.youtube.com/watch?v=8LN0aBHC5ic" 22
        , Lesson "Física Total" "Teoria da Relatividade · Fator de Lorentz · Dilatação do Tempo" "https://www.youtube.com/watch?v=WEplnNdpoec" 25
        ]
      )
    , ( "gramatica"
      , [ Lesson "Professor Noslen" "Classes de palavras + exercícios resolvidos" "https://www.youtube.com/watch?v=2tMS1O3xn24" 15
        , Lesson "Professor Noslen" "Classe de Palavras para Iniciante" "https://www.youtube.com/watch?v=rLDssOIZyMQ" 9
        , Lesson "Professor Noslen" "Sujeito + exercícios resolvidos" "https://www.youtube.com/watch?v=mzp3GMvN3I8" 11
        , Lesson "Professor Noslen" "Predicado" "https://www.youtube.com/watch?v=3uH39VAnAv8" 9
        , Lesson "Professor Noslen" "Predicativo do Sujeito x Predicativo do Objeto" "https://www.youtube.com/watch?v=Bx-cL6hkO9U" 10
        , Lesson "Professor Noslen" "Coordenação e subordinação: Aula completa de período composto" "https://www.youtube.com/watch?v=QYP0G1sBOz8" 17
        , Lesson "Professor Noslen" "Período Composto por Coordenação (Orações coordenadas) Paródia \"Morro do Dendê\"" "https://www.youtube.com/watch?v=UbrR7An5ZfY" 12
        , Lesson "Professor Noslen" "Orações Subordinadas Adverbiais Ilariê Adverbial" "https://www.youtube.com/watch?v=tCoaqWAaOKk" 10
        , Lesson "Professor Noslen" "Concordância Verbal · Aula 01" "https://www.youtube.com/watch?v=4ZJnTqTk4_Y" 12
        , Lesson "Professor Noslen" "Concordância Verbal · Aula 02" "https://www.youtube.com/watch?v=iZ7Ryffdoc0" 12
        , Lesson "Professor Noslen" "Crase · Aula 01 Concerto da Crase" "https://www.youtube.com/watch?v=yUpRa62vcSI" 15
        , Lesson "Professor Noslen" "Método infalível pra saber quando usar a crase" "https://www.youtube.com/watch?v=aS-ZDEQTK5M" 4
        , Lesson "Professor Noslen" "Pontuação · ponto final, exclamação e interrogação" "https://www.youtube.com/watch?v=ODkVN0kRciE" 10
        , Lesson "Professor Noslen" "Pontuação · vírgula, ponto e vírgula e dois pontos" "https://www.youtube.com/watch?v=9tdpcfdr244" 12
        , Lesson "Professor Noslen" "Pontuação · Aspas, travessão e parênteses" "https://www.youtube.com/watch?v=HwMYC5pFJGo" 7
        , Lesson "Professor Noslen" "Colocação Pronominal" "https://www.youtube.com/watch?v=l_WxqVvmyGo" 16
        , Lesson "Professor Noslen" "Linguagem Formal x Linguagem Informal" "https://www.youtube.com/watch?v=9zZI2oNZvv4" 13
        ]
      )
    , ( "primeiro-programa"
      , [ Lesson "CCSL do IME/USP" "O que é ciência da computação" "https://www.youtube.com/watch?v=rh65Lh5V7S0" 12
        , Lesson "Fom3 de Tecnologia" "Programar em Python no celular" "https://www.youtube.com/watch?v=cyJiQHMcyzY" 7
        , Lesson "Curso em Vídeo" "Curso Python #04: Primeiros comandos em Python3" "https://www.youtube.com/watch?v=31llNGKWDdo" 28
        , Lesson "Curso em Vídeo" "Curso Python #10: Condições (parte 1)" "https://www.youtube.com/watch?v=K10u3XIf1-Q" 35
        , Lesson "Curso em Vídeo" "Curso Python #014: Estrutura de repetição while" "https://www.youtube.com/watch?v=LH6OIn2lBaI" 38
        , Lesson "UNIVESP" "Pensamento Computacional: Algoritmo e lógica de programação" "https://www.youtube.com/watch?v=0nQydU6FQF8" 19
        ]
      )
    , ( "funcoes-e-colecoes"
      , [ Lesson "CCSL do IME/USP" "Funções" "https://www.youtube.com/watch?v=AMUxtcJ8yfc" 17
        , Lesson "Curso em Vídeo" "Curso Python #17: Listas (parte 1)" "https://www.youtube.com/watch?v=N1hTsbW50eM" 40
        , Lesson "Curso em Vídeo" "Curso Python #19: Dicionários" "https://www.youtube.com/watch?v=ZWj8o692qGY" 45
        , Lesson "Bóson Treinamentos" "Curso de Python: Arquivos - Abrindo e lendo arquivos de texto" "https://www.youtube.com/watch?v=neCfKlK74a8" 16
        ]
      )
    , ( "desenho-de-programas"
      , [ Lesson "pythonando" "Modularização com Python: Domine a importação de módulos" "https://www.youtube.com/watch?v=_bZe0sh0tCs" 20
        , Lesson "Curso em Vídeo" "Python Orientado a Objetos: Criando classes e objetos na prática" "https://www.youtube.com/watch?v=dJyZmwLpxnE" 35
        , Lesson "Pietro Martins de Oliveira" "Aprendendo a debug (depuração de código)" "https://www.youtube.com/watch?v=dkuu0kbl_Fc" 14
        , Lesson "Curso em Vídeo" "Curso Python #23: Tratamento de erros e exceções" "https://www.youtube.com/watch?v=xz2B3bfNjEk" 38
        , Lesson "Bóson Treinamentos" "Curso de Python: Funções - Recursividade" "https://www.youtube.com/watch?v=fbj5Y19x0fs" 16
        ]
      )
    , ( "ler-documentacao"
      , [ Lesson "Brasil Escola" "Técnicas de leitura para interpretação de textos em inglês" "https://www.youtube.com/watch?v=C-Mc6SlvrfM" 9
        , Lesson "Inglês Para Devs" "Como ler documentação de códigos em inglês: 3 dicas para desenvolvedores" "https://www.youtube.com/watch?v=XDbUO-dm4jQ" 7
        , Lesson "Ayrton Teshima" "Medo de documentação! Como aprender por ela?" "https://www.youtube.com/watch?v=rI4BX_bW9qA" 12
        , Lesson "Matheus Leandro Ferreira" "Como ler qualquer documentação de programação!" "https://www.youtube.com/watch?v=_1yN9RCZDwk" 19
        ]
      )
    , ( "matematica-de-base"
      , [ Lesson "Principia Matemática" "O que é uma função? Entenda tudo em 18 minutos" "https://www.youtube.com/watch?v=6OkI2V-kUo4" 18
        , Lesson "Professor Douglas Maioli" "Pré-Cálculo: Função exponencial" "https://www.youtube.com/watch?v=MSUreYH2bDE" 22
        , Lesson "Professor Douglas Maioli" "Pré-Cálculo: Logaritmo" "https://www.youtube.com/watch?v=nPE5TXdqug0" 39
        , Lesson "Principia Matemática" "Somatório do zero: Entenda o que é de uma vez" "https://www.youtube.com/watch?v=AyZCHk9_BPg" 24
        , Lesson "Principia Matemática" "Entenda ciclo trigonométrico de uma vez por todas" "https://www.youtube.com/watch?v=sFmTiBXcFd0" 19
        ]
      )
    , ( "calculo"
      , [ Lesson "UNIVESP" "Cálculo I: Limites (parte 1)" "https://www.youtube.com/watch?v=h8mn9FJUrZg" 22
        , Lesson "Principia Matemática" "O que é uma derivada? (aprenda finalmente)" "https://www.youtube.com/watch?v=-RdvM3J9DpA" 18
        , Lesson "Equaciona Com Paulo Pereira" "Regras de derivação: Cálculo 1 (#18)" "https://www.youtube.com/watch?v=2NBVVW3XvZc" 21
        , Lesson "Equaciona Com Paulo Pereira" "Máximos e mínimos (por derivada): Cálculo 1 (#34)" "https://www.youtube.com/watch?v=dDwWaoJlSlA" 21
        , Lesson "UNIVESP" "Cálculo I: Integral definida - Teorema fundamental do cálculo" "https://www.youtube.com/watch?v=pJpUMUJlLpk" 22
        , Lesson "UNIVESP" "Cálculo II: Derivada direcional e gradiente" "https://www.youtube.com/watch?v=3ktGwOYFwQk" 21
        ]
      )
    , ( "estatistica"
      , [ Lesson "Dicasdemat Sandro Curió" "Estatística: Média, moda, mediana, desvio padrão" "https://www.youtube.com/watch?v=mSk2vjGXA90" 10
        , Lesson "UNIVESP" "Estatística e Probabilidade: Introdução à inferência estatística" "https://www.youtube.com/watch?v=MmWwHz8nsVc" 20
        , Lesson "UNIVESP" "Estatística Aplicada aos Negócios: Intervalos de confiança" "https://www.youtube.com/watch?v=xMRJpDG8bvs" 19
        , Lesson "Alana Estatística" "Como fazer teste de hipóteses em 4 passos" "https://www.youtube.com/watch?v=uH3CCIoGbog" 11
        , Lesson "UNIVESP" "Estatística: Correlação e regressão linear" "https://www.youtube.com/watch?v=uF78_zMorHU" 15
        , Lesson "ProjetoSigma" "Estatística: Correlação não significa causalidade!" "https://www.youtube.com/watch?v=KJFc_fR6lAE" 19
        ]
      )
    , ( "metodos-numericos"
      , [ Lesson "Matemática Universitária" "Sistema de ponto flutuante (SPF) e erros numéricos" "https://www.youtube.com/watch?v=usAVN11obrk" 31
        , Lesson "Matemática Universitária" "Zeros de funções: Método de Newton-Raphson" "https://www.youtube.com/watch?v=l5NE-2k8T8Y" 20
        , Lesson "UNIVESP" "Cálculo Numérico: Interpolação linear" "https://www.youtube.com/watch?v=OuB9fULYYZ0" 23
        , Lesson "Prof. Milena Brandão" "Integração numérica: Regra dos trapézios e de Simpson" "https://www.youtube.com/watch?v=Sk-4b64xKeQ" 34
        , Lesson "UNIVESP" "Modelagem e Simulação: Simulação de Monte Carlo" "https://www.youtube.com/watch?v=_dqcIbabEJk" 22
        ]
      )
    , ( "programacao-competitiva"
      , [ Lesson "Maratona UFMG" "Busca binária" "https://www.youtube.com/watch?v=s9W9zJrcrzY" 58
        , Lesson "Maratona UFMG" "SegTree" "https://www.youtube.com/watch?v=OW_nQN-UQhA" 65
        , Lesson "PET Ciência da Computação UFRN" "Árvore de segmentos: Implementação" "https://www.youtube.com/watch?v=gvaDSThIDhk" 29
        , Lesson "Maratona UFMG" "Programação dinâmica" "https://www.youtube.com/watch?v=IGBXQVZblxg" 83
        ]
      )
    , ( "computacao-paralela"
      , [ Lesson "Aulas de Computação" "Lei de Amdahl" "https://www.youtube.com/watch?v=QApHDvt8Hm4" 11
        , Lesson "dubita illustrandas" "Programação Paralela OpenMP: Aula 1" "https://www.youtube.com/watch?v=1JU931jZP2s" 36
        , Lesson "Augusto Galego" "Todo dev sênior precisa saber sobre race conditions" "https://www.youtube.com/watch?v=FJ5jSO9PJtc" 21
        , Lesson "Fernando Emilio Puntel" "MPI na prática: Como vários processos trabalham juntos" "https://www.youtube.com/watch?v=nYRc0UcT_YU" 9
        , Lesson "Roan Brasil Monteiro" "Por que GPU? Seu primeiro kernel CUDA" "https://www.youtube.com/watch?v=OcRLGGMd-A4" 9
        ]
      )
    , ( "arquitetura-de-computadores"
      , [ Lesson "Canal TI" "Arquitetura de von Neumann em 6 minutos" "https://www.youtube.com/watch?v=V5qE-u6jGo4" 6
        , Lesson "UNIVESP" "Organização de Computadores: Arquitetura do conjunto de instruções" "https://www.youtube.com/watch?v=i01yuM5KyNg" 23
        , Lesson "DesCOMPlica, Oliba!" "Pipeline de instruções: Estágios, hazard de dados e de controle e bypassing" "https://www.youtube.com/watch?v=QnpDwbLHOfY" 14
        , Lesson "UNIVESP" "Organização de Computadores: Memória cache" "https://www.youtube.com/watch?v=7j7A88izk8E" 24
        , Lesson "UNIVESP" "Organização de Computadores: Tópicos de entrada e saída" "https://www.youtube.com/watch?v=O2YILF5BfIE" 23
        ]
      )
    , ( "programar-em-c"
      , [ Lesson "Prof. Felipe Louza (UFU)" "Primeiro programa em linguagem C" "https://www.youtube.com/watch?v=hPHm98pS4zo" 9
        , Lesson "Prof. Bruno Ribas" "Revisão de ponteiros na linguagem C" "https://www.youtube.com/watch?v=r3ooCq07dOA" 39
        , Lesson "Prof. Bruno Ribas" "Revisão de ponteiros na linguagem C: Parâmetro por cópia e referência" "https://www.youtube.com/watch?v=9aRluvp7Nc8" 19
        , Lesson "DesCOMPlica, Oliba!" "Manipulação de strings e biblioteca string.h" "https://www.youtube.com/watch?v=fac-pNtxsdM" 18
        , Lesson "Pietro Martins de Oliveira" "Estude structs (registros) em C" "https://www.youtube.com/watch?v=-SgbvUL2UVc" 30
        , Lesson "Programe seu futuro" "Como criar arquivos de cabeçalho .h na linguagem C?" "https://www.youtube.com/watch?v=THTUPFpY-SU" 12
        ]
      )
    , ( "sistemas-embarcados"
      , [ Lesson "UNIVESP" "Sistemas Embarcados: Introdução aos sistemas embarcados e ao ambiente de desenvolvimento" "https://www.youtube.com/watch?v=NSC_bW4vW0U" 21
        , Lesson "Manual do Mundo" "Use um Arduino sem ter Arduino!" "https://www.youtube.com/watch?v=CrHJj4OQ6Sw" 28
        , Lesson "Professor Vargas" "ESP32: Simulação na ferramenta Wokwi" "https://www.youtube.com/watch?v=BZlPE8Fzeck" 16
        , Lesson "Brincando com Ideias" "Explorando o Arduino: Interrupções" "https://www.youtube.com/watch?v=3IFcafUIkOM" 16
        , Lesson "WR Kits" "ESP32: Utilizando FreeRTOS e tasks na prática!" "https://www.youtube.com/watch?v=_PKJTS38HM8" 14
        ]
      )
    , ( "paginas-web"
      , [ Lesson "Curso em Vídeo" "Seu primeiro código HTML" "https://www.youtube.com/watch?v=E6CdIawPTh0" 18
        , Lesson "Curso em Vídeo" "A diferença entre HTML, CSS e JavaScript" "https://www.youtube.com/watch?v=B4FU3NFRTDw" 27
        , Lesson "Curso em Vídeo" "Primeiros passos com Flexbox CSS" "https://www.youtube.com/watch?v=YeGn9nGies0" 22
        , Lesson "Larissa Kich" "Media queries no CSS: O que são e como usar?" "https://www.youtube.com/watch?v=kZTmF63CyPc" 17
        , Lesson "Rafaella Ballerini" "Como usar acessibilidade web no seu projeto front end na prática!" "https://www.youtube.com/watch?v=zWARLxSSDHI" 13
        ]
      )
    , ( "javascript-no-navegador"
      , [ Lesson "Curso em Vídeo" "Variáveis e tipos primitivos: Curso JavaScript #05" "https://www.youtube.com/watch?v=Vbabsye7mWo" 32
        , Lesson "Curso em Vídeo" "Funções: Curso JavaScript #16" "https://www.youtube.com/watch?v=mc3TKp2XzhI" 26
        , Lesson "Curso em Vídeo" "Introdução ao DOM: Curso JavaScript #09" "https://www.youtube.com/watch?v=WWZX8RWLxIk" 28
        , Lesson "Curso em Vídeo" "Eventos DOM: Curso JavaScript #10" "https://www.youtube.com/watch?v=wWnBB-mZIvY" 29
        , Lesson "Mario Souto" "Callbacks, síncrono, assíncrono e event loop no JavaScript" "https://www.youtube.com/watch?v=6lbBaM18X3g" 18
        , Lesson "Mario Souto" "Como usar async/await? Promises no JavaScript?" "https://www.youtube.com/watch?v=q28lfkBd9F4" 12
        , Lesson "Tempos Esquisitos" "Armazenando dados na máquina cliente usando local storage" "https://www.youtube.com/watch?v=zmuP_2qmWfE" 11
        ]
      )
    , ( "interacao-humano-computador"
      , [ Lesson "UNIVESP" "Interface Humano-Computador: Fundamentos de IHC" "https://www.youtube.com/watch?v=cMdbD7PKCqc" 17
        , Lesson "UNIVESP" "Interface Humano-Computador: Processos e modelos de design de sistemas interativos" "https://www.youtube.com/watch?v=Rzlx9WQ98c8" 24
        , Lesson "DesCOMPlica, Oliba!" "As dez heurísticas de usabilidade de Jacob Nielsen" "https://www.youtube.com/watch?v=1gBV5PmiQz4" 16
        , Lesson "DesignTeam" "Testes de usabilidade na prática: Como validar produtos com usuários reais" "https://www.youtube.com/watch?v=HFAmiNVFuj4" 13
        , Lesson "Thiago Jabur" "Acessibilidade: Visão geral - WCAG - Chrome Lighthouse" "https://www.youtube.com/watch?v=JS13yObcBG8" 15
        ]
      )
    , ( "computacao-grafica"
      , [ Lesson "Professor Julio Lombaldo" "Matrizes na computação gráfica" "https://www.youtube.com/watch?v=birX8wltc8Y" 10
        , Lesson "Aldo von Wangenheim" "Computação Gráfica: Transformações básicas em 2D e coordenadas homogêneas" "https://www.youtube.com/watch?v=HYRbRAc2eQI" 52
        , Lesson "Professor Rafael Ivo" "A pipeline gráfica" "https://www.youtube.com/watch?v=x_6KiG8OocA" 10
        , Lesson "Educação Branch" "Como funciona o ray tracing em jogos e filmes?" "https://www.youtube.com/watch?v=gGhDYWJUiYY" 29
        , Lesson "Programação Dinâmica" "Implementando o algoritmo ray tracing do zero" "https://www.youtube.com/watch?v=LlNaI6upK94" 233
        ]
      )
    , ( "jogos-digitais"
      , [ Lesson "Pingüim Bipolar" "Criando primeiro jogo da sua vida! (usando Godot)" "https://www.youtube.com/watch?v=RO_DD1U1KWg" 31
        , Lesson "CiaNCI Studio" "GDScript do básico ao avançado: Gameloop" "https://www.youtube.com/watch?v=0RPU8eTF4q4" 12
        , Lesson "Marcos Game Dev" "Aprenda como usar o delta time para tornar seu jogo independente de frame rate" "https://www.youtube.com/watch?v=PKLyW3_yGUI" 21
        , Lesson "HashLDash" "Algoritmo AABB para detecção de colisões" "https://www.youtube.com/watch?v=gkwpFS9zNBU" 15
        , Lesson "Fábrica de Jogos" "Estruturando mecânicas de jogos no game design" "https://www.youtube.com/watch?v=V_2n4fOG8wg" 19
        , Lesson "Fábrica de Jogos" "Técnicas de balanceamento de jogos no game design" "https://www.youtube.com/watch?v=hLzqN9J40yE" 16
        ]
      )
    , ( "testes-e-refatoracao"
      , [ Lesson "Attekita Dev" "Descomplicando testes unitários! (guia rápido para iniciantes na programação)" "https://www.youtube.com/watch?v=HcDJdKfm5nA" 13
        , Lesson "Eduardo Mendes" "O mínimo que você deveria saber sobre testes unitários" "https://www.youtube.com/watch?v=pZvhZ-Lr-PE" 45
        , Lesson "Full Cycle" "Testes unitários, integração e E2E: Você realmente sabe a diferença?" "https://www.youtube.com/watch?v=5HBS5M97wXo" 14
        , Lesson "Código Fonte TV" "TDD (Test Driven Development): Dicionário do programador" "https://www.youtube.com/watch?v=bLdEypr2e-8" 8
        , Lesson "Filipe Deschamps" "Refatoração de código com mestre Martin Fowler (dicas importantes)" "https://www.youtube.com/watch?v=H__7Kx8Z7hE" 17
        ]
      )
    , ( "servicos-web"
      , [ Lesson "Rocketseat" "O que é API? REST e RESTful?" "https://www.youtube.com/watch?v=ghTrp1x_1As" 34
        , Lesson "Dev Aprender" "Como criar uma API com Python do zero" "https://www.youtube.com/watch?v=FBLAV1SbJFk" 22
        , Lesson "Eduardo Mendes" "Curso de FastAPI: Fundamentos do desenvolvimento web" "https://www.youtube.com/watch?v=JFJErxis_ZM" 102
        , Lesson "iLucianoDev" "Cookies, sessões e JWT: do cookie ao token opaco" "https://www.youtube.com/watch?v=3UQkw1JLS4w" 10
        ]
      )
    , ( "engenharia-de-software"
      , [ Lesson "UNIVESP" "Engenharia de Software: Introdução à engenharia de software" "https://www.youtube.com/watch?v=AJmCNoi9NTI" 20
        , Lesson "Agilizando!" "Requisitos ágeis: Como escrever histórias de usuário incríveis!" "https://www.youtube.com/watch?v=yG6GUqrje1k" 7
        , Lesson "Gustavo Caetano" "O que é engenharia de requisitos" "https://www.youtube.com/watch?v=i5WR9xFKg70" 10
        , Lesson "Código Fonte TV" "Git Flow: Dicionário do programador" "https://www.youtube.com/watch?v=oweffeS8TRc" 9
        , Lesson "Gustavo Caetano" "Como fazer um pull request: Git e GitHub" "https://www.youtube.com/watch?v=IMerCpaT_zM" 20
        , Lesson "Mario Souto" "O que é CI e CD? Como usar GitHub Actions?" "https://www.youtube.com/watch?v=IKjcdYQvcDo" 20
        ]
      )
    , ( "etica-e-privacidade"
      , [ Lesson "Me Julga, Cíntia Brunelli" "Direito digital e LGPD (resumo): Lei Geral de Proteção de Dados Pessoais" "https://www.youtube.com/watch?v=So9Lhgbq2sk" 13
        , Lesson "*desinformante" "O que é o Marco Civil da Internet?" "https://www.youtube.com/watch?v=L0mKvO27n_g" 5
        , Lesson "Código Fonte TV" "Licenças de software: Dicionário do programador" "https://www.youtube.com/watch?v=fPfzp6ov2bQ" 14
        , Lesson "TV Univap" "Racismo algorítmico: Do que se trata?" "https://www.youtube.com/watch?v=GqeaDEMp_PY" 24
        , Lesson "UNIVESP" "Impactos da Computação na Sociedade: Ética e inteligência artificial" "https://www.youtube.com/watch?v=p4QwU2Y5JGE" 22
        , Lesson "UNIVESP" "Impactos da Computação na Sociedade: A ética profissional em computação" "https://www.youtube.com/watch?v=gtO20bGQgbY" 21
        ]
      )
    , ( "arquitetura-de-software"
      , [ Lesson "Filipe Deschamps" "SOLID fica fácil com essas ilustrações" "https://www.youtube.com/watch?v=6SfrO3D4dHM" 20
        , Lesson "Augusto Galego" "Arquitetura hexagonal: Explicação de um dev sr." "https://www.youtube.com/watch?v=LHhm1gzIzOE" 15
        , Lesson "Renato Augusto" "Padrão de projeto Strategy: Tudo o que você precisa saber sobre esse design pattern" "https://www.youtube.com/watch?v=DzlXwgsc_AU" 22
        , Lesson "Otávio Miranda" "Observer teoria: Padrões de projeto" "https://www.youtube.com/watch?v=iMV1aHaijhQ" 11
        , Lesson "Augusto Galego" "Quando usar monolitos vs microserviços" "https://www.youtube.com/watch?v=ooJjxNsQnK4" 22
        ]
      )
    , ( "nuvem-e-conteineres"
      , [ Lesson "Slackjeff" "Configuração completa do servidor SSH" "https://www.youtube.com/watch?v=VX3phETfmZ8" 29
        , Lesson "Diolinux" "O mínimo que você precisa saber sobre Docker!" "https://www.youtube.com/watch?v=ntbpIfS44Gw" 14
        , Lesson "Fabio Akita" "Entendendo funcionamento de containers" "https://www.youtube.com/watch?v=85k8se4Zo70" 52
        , Lesson "Código Fonte TV" "Kubernetes: Dicionário do programador" "https://www.youtube.com/watch?v=mVL0nOM3AGo" 9
        , Lesson "O Back Dev" "Monitoramento e observabilidade (logs, métricas e traces)" "https://www.youtube.com/watch?v=qffRr6b908w" 19
        ]
      )
    , ( "projeto-final"
      , [ Lesson "Programação Dinâmica" "7 ideias para TCC (Trabalho de Conclusão de Curso) em computação" "https://www.youtube.com/watch?v=1nvDIeR8mr4" 19
        , Lesson "Gabriel Valle" "O que é MVP (produto mínimo viável)? Exemplos práticos" "https://www.youtube.com/watch?v=i6nWH7STrb4" 6
        , Lesson "Fernanda Kipper" "Como criar seus READMEs? Guia do README completo" "https://www.youtube.com/watch?v=k4Rsy8GbKE0" 26
        , Lesson "TCC Prático" "Apresentação de TCC: Roteiro de apresentação de TCC" "https://www.youtube.com/watch?v=L3tZAUAu23I" 13
        ]
      )
    , ( "modelagem-e-sql"
      , [ Lesson "UNIVESP" "Banco de Dados: Modelo entidade-relacionamento (MER) - Parte I" "https://www.youtube.com/watch?v=IpFn-KsWPW0" 19
        , Lesson "DesCOMPlica, Oliba!" "Normalização de dados em bancos de dados (1FN, 2FN, 3FN)" "https://www.youtube.com/watch?v=TOFZQ5wm1UI" 18
        , Lesson "Curso em Vídeo" "Curso MySQL #11: SELECT (parte 1)" "https://www.youtube.com/watch?v=GaOlyL3Uv9M" 35
        , Lesson "Cod3r Cursos" "Bancos relacionais! Conheça os JOINs do SQL" "https://www.youtube.com/watch?v=165r4qUvp8Q" 15
        , Lesson "Programação Dinâmica" "Como usar GROUP BY, HAVING e CASE em consultas SQL na prática" "https://www.youtube.com/watch?v=VRPsBvN4hyY" 21
        , Lesson "Curso em Vídeo" "Banco de Dados com Python: SQLite, consultas e SQL injection" "https://www.youtube.com/watch?v=lb1eN-D5v9Y" 36
        ]
      )
    , ( "inteligencia-artificial"
      , [ Lesson "Hemerson Pistori" "Busca em espaço de estados em inteligência artificial" "https://www.youtube.com/watch?v=nwvGg94ivac" 26
        , Lesson "UNIVESP" "Inteligência Artificial: Busca informada - Heurísticas" "https://www.youtube.com/watch?v=Y9Rs90WBZb8" 24
        , Lesson "Eduardo Beckemkamp" "Minimax e poda alfa-beta" "https://www.youtube.com/watch?v=ceU9sNFaSM8" 14
        , Lesson "Prof. Faria" "Problema de satisfação de restrição (PSR)" "https://www.youtube.com/watch?v=hdMZxZkhV_s" 30
        , Lesson "UFABC HAL" "Inteligência Artificial: Processo de decisão de Markov" "https://www.youtube.com/watch?v=GiPXPvk3OKc" 24
        ]
      )
    , ( "recuperacao-de-informacao"
      , [ Lesson "Marcos André Silveira Kutova" "Listas invertidas" "https://www.youtube.com/watch?v=dRQYShH-Nxw" 19
        , Lesson "IA Expert Academy" "TF-IDF (Term Frequency - Inverse Document Frequency)" "https://www.youtube.com/watch?v=RVx_QYZPGaU" 9
        , Lesson "Cursos Online de Computação da UFAM" "Recuperação de Informação: BM25" "https://www.youtube.com/watch?v=pRyuk8u2vT0" 22
        , Lesson "DataStax Developers" "Embeddings e vector search para IA generativa: O que são, como gerar e usar" "https://www.youtube.com/watch?v=ygRurMXa5uw" 12
        ]
      )
    , ( "paradigmas-de-programacao"
      , [ Lesson "Bóson Treinamentos" "O que são paradigmas de programação" "https://www.youtube.com/watch?v=UubmwhIbHUY" 17
        , Lesson "Augusto Galego" "Os paradigmas da programação explicados" "https://www.youtube.com/watch?v=7R6CIDND87Y" 24
        , Lesson "UNIVESP" "Programação Orientada a Objetos: Herança e polimorfismo - Parte 1" "https://www.youtube.com/watch?v=cmxIBX44Uws" 18
        , Lesson "Mauricio Eloy" "Programação funcional: map, filter e reduce" "https://www.youtube.com/watch?v=hdXsufVSB7o" 13
        , Lesson "IA Expert Academy" "Introdução à linguagem Prolog: Parte 1" "https://www.youtube.com/watch?v=omLANiMqbuY" 22
        ]
      )
    , ( "criptografia"
      , [ Lesson "Professor Paiva" "Protocolo criptográfico Diffie-Hellman explicado" "https://www.youtube.com/watch?v=y4v8tdU7nmk" 11
        , Lesson "Gean Marques" "Algoritmo RSA: Como funciona" "https://www.youtube.com/watch?v=yqo3Xa06tZc" 14
        , Lesson "LSEC ICMC USP" "Criptografia de curvas elípticas (ECC)" "https://www.youtube.com/watch?v=AEVrpvaObdI" 21
        ]
      )
    , ( "orientacao-a-objetos"
      , [ Lesson "UNIVESP" "Programação Orientada a Objetos - Aula 01 - Introdução à orientação a objetos" "https://www.youtube.com/watch?v=yhEqroz32Nk" 23
        , Lesson "UNIVESP" "Programação Orientada a Objetos - Classes e Objetos" "https://www.youtube.com/watch?v=GHLFEhdk7Ys" 16
        , Lesson "Curso em Vídeo" "POO para Iniciantes: Guia Definitivo - Classes, Objetos, Atributos, etc - Curso Python POO: Aula 03" "https://www.youtube.com/watch?v=BQsv_BkoBCU" 26
        , Lesson "UNIVESP" "Programação Orientada a Objetos - Herança e Polimorfismo - Parte 1" "https://www.youtube.com/watch?v=cmxIBX44Uws" 18
        , Lesson "Fernando Magno Quintao Pereira" "Composição vs Herança - Interfaces" "https://www.youtube.com/watch?v=r1lGZiuys3Y" 10
        ]
      )
    , ( "logica-para-computacao"
      , [ Lesson "Felippe Loureiro" "Proposições Lógicas - Aula 1" "https://www.youtube.com/watch?v=_yMyiFxJ10U" 17
        , Lesson "Felippe Loureiro" "Entenda Tabela Verdade de uma vez por TODAS!" "https://www.youtube.com/watch?v=Ln2pvEPVTK0" 27
        , Lesson "João Sarubbi" "Lógica dos Predicados - Parte 1 - Quantificadores - EP 20" "https://www.youtube.com/watch?v=StciiySWah4" 16
        , Lesson "Computação - UFC Crateús" "Videoaula 5 - Sistemas Dedutivos - Dedução Natural" "https://www.youtube.com/watch?v=NeZvpg2ek4o" 27
        , Lesson "Prof. Felipe Louza - Engenharia de Computação UFU" "[TCOMP] Aula 12.5 - NP-completude e o problema da satisfabilidade (SAT)" "https://www.youtube.com/watch?v=lG6dcDy66gM" 18
        ]
      )
    , ( "teoria-dos-numeros"
      , [ Lesson "UNIVESP" "Teoria dos Números - Aula 05 - Divisibilidade - Máximo Divisor Comum" "https://www.youtube.com/watch?v=dEq81ItGcKg" 13
        , Lesson "Programa de Iniciação Cientifica da OBMEP" "Aritmética - Aula 10 - Números primos - Teorema Fundamental da Aritmética" "https://www.youtube.com/watch?v=krJI7EC9KqA" 59
        , Lesson "UNIVESP" "Teoria dos Números - Aula 09 - Teorias das congruências, propriedades e aplicações" "https://www.youtube.com/watch?v=Xqwix_DePvA" 16
        , Lesson "Programa de Iniciação Cientifica da OBMEP" "Aritmética - Aula 54 - Pequeno Teorema de Fermat" "https://www.youtube.com/watch?v=aXAMQ8ASEhI" 14
        , Lesson "Programa de Iniciação Cientifica da OBMEP" "Aritmética - Aula 69 - Por que o método de criptografia RSA funciona - Legendado" "https://www.youtube.com/watch?v=MKK0mib7H2w" 15
        ]
      )
    , ( "calculo-varias-variaveis"
      , [ Lesson "UNIVESP" "Cálculo II - Aula 01 - Apresentação da disciplina - Funções de várias variáveis" "https://www.youtube.com/watch?v=v90QbOma17I" 24
        , Lesson "UNIVESP" "Cálculo II - Aula 03 - Derivadas parciais" "https://www.youtube.com/watch?v=BVLf9XjKC2U" 23
        , Lesson "UNIVESP" "Cálculo II - Aula 04 - Regra da Cadeia" "https://www.youtube.com/watch?v=DOgVKMGQ_Jg" 23
        , Lesson "UNIVESP" "Cálculo II - Aula 11 - Derivada direcional e gradiente" "https://www.youtube.com/watch?v=3ktGwOYFwQk" 21
        , Lesson "Matemateca - Ester Velasquez" "Multiplicadores de Lagrange: Extremos com Restrição | Cálculo" "https://www.youtube.com/watch?v=wRsfMnbxH2A" 24
        , Lesson "Canal USP" "Integrais Duplas: Introdução (Tópico 1, parte 1)" "https://www.youtube.com/watch?v=8mBTfk7s63s" 22
        ]
      )
    , ( "otimizacao"
      , [ Lesson "UNIVESP" "Pesquisa Operacional I - Aula 1 - Introdução à Pesquisa Operacional (PO)" "https://www.youtube.com/watch?v=cq5DKvDEBzE" 13
        , Lesson "UNIVESP" "Pesquisa Operacional I - Modelos de otimização Linear: Problema de planejamento da Produção" "https://www.youtube.com/watch?v=jG9SNO8aKjk" 21
        , Lesson "UNIVESP" "Pesquisa Operacional I - Aula 7 - Algoritmo Simplex" "https://www.youtube.com/watch?v=qf1mAyDv61E" 19
        , Lesson "UNIVESP" "Pesquisa Operacional II - Aula 01 - Programação Inteira" "https://www.youtube.com/watch?v=FKFdCXNWJis" 19
        , Lesson "Pedro Munari" "Relaxação linear, arredondamento e introdução ao método branch-and-bound - Programação Inteira" "https://www.youtube.com/watch?v=SpaYPsKXbEA" 20
        , Lesson "Pedro Munari" "Heurísticas: O que são? Heurísticas construtivas e de melhoria, Otimização, Pesquisa Operacional" "https://www.youtube.com/watch?v=cmlJnxPAuKw" 39
        ]
      )
    , ( "algoritmos-em-grafos"
      , [ Lesson "UNIVESP" "Estrutura de Dados - Aula 27 - Grafos - Busca em largura" "https://www.youtube.com/watch?v=RNJxSV3BmcI" 19
        , Lesson "Luiz Alberto do Carmo Viana" "Algoritmos em Grafos - Buscas em Largura e Profundidade" "https://www.youtube.com/watch?v=5ifa_TgUVh0" 20
        , Lesson "UNIVESP" "Estrutura de Dados - Aula 28 - Grafos - Algoritmo de Dijkstra" "https://www.youtube.com/watch?v=ovkITlgyJ2s" 24
        , Lesson "Carla Quem Disse" "Problema da árvore geradora mínima" "https://www.youtube.com/watch?v=OUAf-RmK59g" 26
        , Lesson "PROTIVA UNESP" "Árvore Geradora Mínima (MST) - Prim e Kruskal - LPC I 2021" "https://www.youtube.com/watch?v=I9cc2NTBs60" 34
        , Lesson "João Sarubbi" "Problema de Fluxo Máximo - Parte 3 - Algoritmo Ford-Fulkerson" "https://www.youtube.com/watch?v=XjacgrrGZNQ" 10
        ]
      )
    , ( "desempenho"
      , [ Lesson "Augusto Galego" "Otimização Prematura É Ruim Mas é Bom" "https://www.youtube.com/watch?v=HtVfT4_7rME" 15
        , Lesson "pythonbrazil" "Profiling de aplicações Python" "https://www.youtube.com/watch?v=JZSY64PMybI" 30
        , Lesson "GOTO Conferences" "Visualizing Performance - The Developers’ Guide to Flame Graphs • Brendan Gregg • YOW! 2022 (em inglês)" "https://www.youtube.com/watch?v=VMpTU15rIZY" 50
        , Lesson "UNIVESP" "Organização de Computadores - Aula 12 - Memória Cache" "https://www.youtube.com/watch?v=7j7A88izk8E" 24
        , Lesson "Fabio Akita" "Tornando sua App Web Mais Rápida! | 4 Técnicas de Otimização" "https://www.youtube.com/watch?v=KyqFXVVgvIs" 49
        ]
      )
    , ( "seguranca-web"
      , [ Lesson "HackStation" "OWASP TOP 10: As Falhas MAIS CRÍTICAS em Aplicações Web" "https://www.youtube.com/watch?v=n8nI_IsH7rM" 14
        , Lesson "Código Fonte TV" "SQL Injection (Do Ataque a Prevenção) // Dicionário do Programador" "https://www.youtube.com/watch?v=jN8QGOxdhvM" 16
        , Lesson "Código Fonte TV" "XSS Attack (Como Funciona e Como Prevenir Ataques) // Dicionário do Programador" "https://www.youtube.com/watch?v=2LYPyUk-L0k" 9
        , Lesson "GRIS - UFRJ" "PENSEC - Vulnerabilidades Web - CSRF" "https://www.youtube.com/watch?v=H5mU_TX7THQ" 7
        , Lesson "Bits Conceituais" "Cookies, JWT e Sessões Server-Side: Como o gerenciamento de sessão funciona" "https://www.youtube.com/watch?v=dJ_ve06Y3ow" 5
        , Lesson "GRIS - UFRJ" "PENSEC - Vulnerabilidades Web - IDOR" "https://www.youtube.com/watch?v=WfFr0vbDUys" 14
        ]
      )
    , ( "hacking-etico"
      , [ Lesson "Mente Binária" "Por que jogar CTF?" "https://www.youtube.com/watch?v=lx7qJWwrBKo" 19
        , Lesson "HackerSploit" "OverTheWire Bandit Walkthrough - Level 0 - 6 (em inglês)" "https://www.youtube.com/watch?v=ff2Au8BIy_A" 11
        , Lesson "Mente Binária" "Curso de Engenharia Reversa Online - Aula 0 - Como funciona a Engenharia Reversa" "https://www.youtube.com/watch?v=IkUfXfnnKH4" 35
        , Lesson "Mente Binária" "Curso de Engenharia Reversa Online - Aula 3 - Arquivos binários" "https://www.youtube.com/watch?v=b-oFTSZo-jY" 31
        , Lesson "Mente Binária" "Curso de Exploração de Binários - Aula 02 - Simples Buffer Overflow" "https://www.youtube.com/watch?v=0kS-EpPOX7c" 29
        ]
      )
    , ( "engenharia-de-dados"
      , [ Lesson "Matheus Gentil" "O que é um pipeline de dados? (ETL e ELT) | engenharia de dados" "https://www.youtube.com/watch?v=wyFOVkQaHtI" 13
        , Lesson "Código Fonte TV" "Data Warehouse / Data Lake / Data Lakehouse // Dicionário do Programador" "https://www.youtube.com/watch?v=V07Pk4de-5M" 15
        , Lesson "Victor Bertoldo" "Aprenda Modelagem dimensional em MENOS de 15 MINUTOS!!!" "https://www.youtube.com/watch?v=Osgqqt-VOV0" 17
        , Lesson "Codifike" "Aprenda Airflow RÁPIDO para Engenharia de Dados" "https://www.youtube.com/watch?v=4DGRqMoyrPk" 26
        , Lesson "Código Fonte TV" "Apache Spark (Data Analytics poderoso) // Dicionário do Programador" "https://www.youtube.com/watch?v=4TE6AGQ0IzI" 11
        , Lesson "Código Fonte TV" "Kafka (Plataforma de Mensageria e Streaming) // Dicionário do Programador" "https://www.youtube.com/watch?v=qOqXz5Qv_-8" 11
        ]
      )
    , ( "visualizacao-de-dados"
      , [ Lesson "UNIVESP" "Visualização Computacional - Introdução à Visualização Computacional" "https://www.youtube.com/watch?v=4g2rBbexgpU" 21
        , Lesson "UNIVESP" "Visualização Computacional - Padrões cognitivos para apresentação dos dados" "https://www.youtube.com/watch?v=rLVyiLUOMGY" 23
        , Lesson "ProjetoSigma" "Estatística 11 - Como mentir com gráficos!" "https://www.youtube.com/watch?v=gdVimBJswak" 19
        , Lesson "Base dos Dados" "Aula Aberta: Storytelling com dados | Aprenda a Transformar Dados em Narrativas Visuais" "https://www.youtube.com/watch?v=1pp6Ycpuuyg" 45
        , Lesson "Asimov Dados" "Te ensino TUDO sobre criar gráficos com Python e Matplotlib" "https://www.youtube.com/watch?v=unEdvkCjL8U" 27
        , Lesson "Bóson Treinamentos" "Introdução ao Chart.js: Como Criar Gráficos para Web com HTML e JavaScript" "https://www.youtube.com/watch?v=chWW55Y85Rs" 25
        ]
      )
    , ( "visao-computacional"
      , [ Lesson "Programação Dinâmica" "O QUE É uma IMAGEM? | Processamento de Imagens #1" "https://www.youtube.com/watch?v=T9V_axU6jU8" 15
        , Lesson "UNIVESP" "Visão Computacional - Fundamentos de Imagens Digitais" "https://www.youtube.com/watch?v=xumhbN3bOb8" 22
        , Lesson "UNIVESP" "Visão Computacional - Filtragem espacial" "https://www.youtube.com/watch?v=YVAM_xzVknA" 18
        , Lesson "UNIVESP" "Visão Computacional - Redes Neurais Convolucionais" "https://www.youtube.com/watch?v=jYmwMKAXrB8" 21
        , Lesson "UNIVESP" "Visão Computacional - Segmentação de Imagens" "https://www.youtube.com/watch?v=eOrBkDDWpIA" 19
        , Lesson "IA Expert Academy" "Introdução teórica ao YOLO para detecção de objetos" "https://www.youtube.com/watch?v=sH-zuu-RVKo" 12
        ]
      )
    , ( "processamento-de-linguagem-natural"
      , [ Lesson "UNIVESP" "Processamento de Linguagem Natural - Introdução ao Processamento de Linguagem Natural" "https://www.youtube.com/watch?v=-TD6g2jffpI" 21
        , Lesson "Curso em Vídeo" "Tokens: A Base da Linguagem para a IA - @CursoemVideo Inteligência Artificial" "https://www.youtube.com/watch?v=JfJJIrOhWwQ" 19
        , Lesson "UNIVESP" "Processamento de Linguagem Natural - Embeddings" "https://www.youtube.com/watch?v=oMT1ohKN238" 20
        , Lesson "UNIVESP" "Processamento de Linguagem Natural - Prática: Classificação de textos" "https://www.youtube.com/watch?v=RB3vG8fcDX0" 23
        , Lesson "Aprendiz do Futuro" "O que são modelos Sequence-to-Sequence? | Deep Learning | NLP | Leonardo Ribeiro" "https://www.youtube.com/watch?v=1g2dG8L8Igc" 10
        , Lesson "Aprendiz do Futuro" "Modelo Transformer | Mecanismo de atenção: Self-Attention | Deep Learning e NLP | Leonardo Ribeiro" "https://www.youtube.com/watch?v=9pEUkg_VHqg" 18
        ]
      )
    , ( "aprendizado-por-reforco"
      , [ Lesson "UNIVESP" "Aprendizado Profundo - Aprendizado por Reforço" "https://www.youtube.com/watch?v=5TIxUEqWc2A" 19
        , Lesson "Data ICMC" "Aula 1 - Introdução ao Aprendizado por Reforço" "https://www.youtube.com/watch?v=2uXUK_4_JH4" 28
        , Lesson "ufabc_hal" "9.3 - Inteligência Artificial - Processo de Decisão de Markov" "https://www.youtube.com/watch?v=GiPXPvk3OKc" 24
        , Lesson "Born to be AI" "Introdução ao Aprendizado por Reforço - Q-learning - algoritmo e exemplo" "https://www.youtube.com/watch?v=_gszQfBHid0" 26
        , Lesson "UNIVESP" "Aprendizado Profundo - Aprendizado por Reforço e as redes neurais" "https://www.youtube.com/watch?v=H5cBWL94y3c" 15
        , Lesson "Arxiv Insights" "An introduction to Policy Gradient methods - Deep Reinforcement Learning (em inglês)" "https://www.youtube.com/watch?v=5P7I-xPq8u8" 20
        ]
      )
    , ( "modelos-de-linguagem"
      , [ Lesson "Curso em Vídeo" "LLM: A tecnologia por trás da IA textual - @CursoemVideo Inteligência Artificial" "https://www.youtube.com/watch?v=dqTZCknuctk" 19
        , Lesson "Rocketseat" "Como um LLM realmente funciona (pra você não esquecer)" "https://www.youtube.com/watch?v=_cLTcLQN88Q" 24
        , Lesson "Curso em Vídeo" "Design de Prompt: Introdução a Engenharia de Prompt - @CursoemVideo Inteligência Artificial" "https://www.youtube.com/watch?v=ATp4Q4UD-c8" 15
        , Lesson "Código Fonte TV" "Engenharia de Prompt (Além da Tentativa e Erro) // Dicionário do Programador" "https://www.youtube.com/watch?v=abJe_kV1cJU" 16
        , Lesson "Código Fonte TV" "RAG (Retrieval-Augmented Generation) // Dicionário do Programador" "https://www.youtube.com/watch?v=CuPKOGdA46Q" 15
        ]
      )
    , ( "integracao-continua"
      , [ Lesson "UNIVESP" "Engenharia de Software - Integração contínua" "https://www.youtube.com/watch?v=d_-GPwL7Ckw" 18
        , Lesson "Fabio Akita" "Entendendo \"Devops\" para Iniciantes em Programação (Parte 1) | Série \"Começando aos 40\"" "https://www.youtube.com/watch?v=bwO8EZf0gLI" 48
        , Lesson "Fernanda Kipper" "Criando um Workflow AUTOMATIZADO de CI com o Github Actions" "https://www.youtube.com/watch?v=F51HlrEeedw" 15
        , Lesson "Código Fonte TV" "Containers // Dicionário do Programador" "https://www.youtube.com/watch?v=-pUZBovqRcU" 7
        , Lesson "Código Fonte TV" "Canary Deployment (Implantando Mudanças aos Poucos em Produção) // Dicionário do Programador" "https://www.youtube.com/watch?v=nGXZmqovUmg" 10
        ]
      )
    , ( "aplicacoes-front-end"
      , [ Lesson "Rocketseat" "Simplificando o conceito de componentes e propriedades no React" "https://www.youtube.com/watch?v=00nfvN2UTZc" 9
        , Lesson "Matheus Battisti - Hora de Codar" "Curso React: Trabalhando com props - #05" "https://www.youtube.com/watch?v=ZLtBdpwg8tI" 12
        , Lesson "Matheus Battisti - Hora de Codar" "Curso React: useState na prática - #10" "https://www.youtube.com/watch?v=keEUn64Ceig" 10
        , Lesson "Rocketseat" "React básico: o useEffect p/ chamada de API" "https://www.youtube.com/watch?v=L6raE_UfweY" 6
        , Lesson "Matheus Battisti - Hora de Codar" "React Router: O guia completo para navegação em aplicativos React" "https://www.youtube.com/watch?v=7b42lVMdEjE" 25
        , Lesson "Matheus Battisti - Hora de Codar" "Deploy de projeto React na Vercel - React, Vite e Vercel" "https://www.youtube.com/watch?v=e_92Fz99q18" 13
        ]
      )
    , ( "apps-para-celular"
      , [ Lesson "Rodrigo Gonçalves" "ANTES DE CRIAR UM APP REACT NATIVE: TUDO QUE VOCÊ PRECISA SABER SOBRE O EXPO EM 5 MINUTOS" "https://www.youtube.com/watch?v=2xIpIwil3-I" 5
        , Lesson "Coffstack" "React Native (Expo) para Iniciantes - Seu Primeiro App do Zero!" "https://www.youtube.com/watch?v=FULK2o5TRiM" 42
        , Lesson "Filipe Deschamps" "A Primeira Aula de Flutter Que Todo Mundo Deveria Ter" "https://www.youtube.com/watch?v=J4BVaXkwmM8" 40
        , Lesson "Tiago Aguiar" "Como Criar Um Aplicativo Android Compose do Zero - Jetpack Compose Para Iniciantes Tutorial" "https://www.youtube.com/watch?v=WKz8SpPxZKk" 20
        , Lesson "Desvendando o Código" "Gerando APK no React Native com Expo Go (Funcionando em 2026)" "https://www.youtube.com/watch?v=9yhYKiq8RW4" 14
        , Lesson "Prof. Rogério Napoleão Jr." "COMO PUBLICAR UM APLICATIVO NA GOOGLE PLAY - PASSO-A-PASSO" "https://www.youtube.com/watch?v=9wNp4CUJAGk" 23
        ]
      )
    , ( "rust"
      , [ Lesson "Antonio Souza" "Aula 01 - Introdução ao Rust | Curso Rust do Zero ao Avançado" "https://www.youtube.com/watch?v=FCuL3BrVdds" 23
        , Lesson "Rustando" "Curso de Rust #4 (Parte 2): Ownership, Referências e Slices - Entenda o sistema de memória do Rust" "https://www.youtube.com/watch?v=0gmJARCCPO8" 19
        , Lesson "Antonio Souza" "Aula 31 - Lifetimes | Curso Rust do Zero ao Avançado" "https://www.youtube.com/watch?v=fOkW1sl8-zs" 15
        , Lesson "Rustando" "Curso de Rust #10: Tratamento de Erros - panic!, Result e o operador ?" "https://www.youtube.com/watch?v=IgOrxvzHmGE" 41
        , Lesson "Rustando" "Traits em Rust do zero (e por que generics não deixam o código lento) | Curso de Rust #11, Parte 3" "https://www.youtube.com/watch?v=1DJVTUTz9JM" 13
        ]
      )
    , ( "programacao-logica"
      , [ Lesson "UNIVESP" "Fundamentos Matemáticos para Computação - Programação Lógica" "https://www.youtube.com/watch?v=kX0UKwoD-cM" 18
        , Lesson "Bruno Ferreira" "02 - Prolog - Fatos e Regras" "https://www.youtube.com/watch?v=Qn1KKsaPD80" 23
        , Lesson "Edson Alves" "Paradigmas de Programação #14 - Paradigma Lógico: Unificação" "https://www.youtube.com/watch?v=aY_a61HUJhg" 26
        , Lesson "Bruno Ferreira" "06 - Prolog - Recursão" "https://www.youtube.com/watch?v=wXUOCDTWR9A" 27
        , Lesson "Bruno Ferreira" "09 - Prolog - Listas" "https://www.youtube.com/watch?v=1KfhlylEcLI" 26
        , Lesson "Bruno Ferreira" "07 - Prolog - Comando de corte" "https://www.youtube.com/watch?v=IjrSlcYZZqU" 30
        ]
      )
    , ( "computacao-quantica"
      , [ Lesson "Código Fonte TV" "​ Computação Quântica do Zero // Dicionário do Programador" "https://www.youtube.com/watch?v=SUTKLyJ-5bo" 14
        , Lesson "Física com Precisão - Prof. Felipe Fanchini" "Bits Quânticos" "https://www.youtube.com/watch?v=n1wQxA68Cws" 37
        , Lesson "Física com Precisão - Prof. Felipe Fanchini" "Teletransporte Quântico" "https://www.youtube.com/watch?v=1nBTY_f-KAA" 25
        , Lesson "Física com Precisão - Prof. Felipe Fanchini" "Algoritmo de Deutsch" "https://www.youtube.com/watch?v=Sb5WRs8XUuU" 39
        , Lesson "3Blue1Brown" "But what is quantum computing? (Grover's Algorithm)" "https://www.youtube.com/watch?v=RQWpF2Gb-gU" 37
        , Lesson "Minuto da Física" "Como computadores quânticos quebram a criptografia (Algoritmo de Shor Explicado)" "https://www.youtube.com/watch?v=jA2FxG95iU8" 20
        ]
      )
    , ( "codigo-aberto"
      , [ Lesson "Emilio Heinzmann" "Como começar a contribuir para projetos open source" "https://www.youtube.com/watch?v=TZN8aYmbLdA" 19
        , Lesson "Tiago Matos" "Curso gratuito Git e Github #15 - Fazendo Fork de um repositório" "https://www.youtube.com/watch?v=n_GEGPuNNRA" 8
        , Lesson "Dias de Dev" "Contribuindo para projetos open source - Criando um pull request real no GitHub | Dias de Dev" "https://www.youtube.com/watch?v=cdL_F3FiSWI" 10
        , Lesson "Código Fonte TV" "CODE REVIEW (Como Essa Prática Funciona?) // Dicionário do Programador" "https://www.youtube.com/watch?v=_7W9pqWPyfc" 14
        , Lesson "Código Fonte TV" "Licenças de Software (Você sabe diferenciar GNU, MIT e outros tipos?) // Dicionário do Programador" "https://www.youtube.com/watch?v=fPfzp6ov2bQ" 14
        ]
      )
    , ( "carreira-e-entrevistas"
      , [ Lesson "Larissa Kich" "Como colocar seu SITE no AR de GRAÇA com o GitHub Pages" "https://www.youtube.com/watch?v=q3vsAtijvgA" 6
        , Lesson "Dev Magro | Carrilho" "O currículo PERFEITO para ESTAGIÁRIO/JÚNIOR em programação (Passo a passo)" "https://www.youtube.com/watch?v=Gx1H330JOgQ" 9
        , Lesson "Augusto Galego" "LINKEDIN PARA DEVS (o mínimo pra conseguir vagas)" "https://www.youtube.com/watch?v=1VArcBQGTZw" 10
        , Lesson "João Piccinin" "Como eu tentaria conseguir um estágio na programação hoje" "https://www.youtube.com/watch?v=_OULi2CrSh4" 18
        , Lesson "Attekita Dev" "Leetcode para iniciantes (Como praticar algoritmos para passar nas melhores vagas)" "https://www.youtube.com/watch?v=koD6CbitGrY" 17
        , Lesson "Attekita Dev" "Dicas para ENTREVISTA TÉCNICA de programação ( Guia programador )" "https://www.youtube.com/watch?v=9qo7Gu1mfvM" 10
        ]
      )
    , ( "iniciacao-cientifica"
      , [ Lesson "Programação Dinâmica" "Como funciona INICIAÇÃO CIENTÍFICA + Como escolher ORIENTADOR? | Diário de Pesquisa #10" "https://www.youtube.com/watch?v=2j33N2u3NAA" 16
        , Lesson "Igor Eckert" "Como ler artigos científicos do ZERO (passo a passo ilustrado)" "https://www.youtube.com/watch?v=AX7nQt-eLZY" 11
        , Lesson "Lucas Picanço" "Como usar o Google Acadêmico para fazer uma Revisão de Literatura." "https://www.youtube.com/watch?v=B8bw8gWvOGM" 9
        , Lesson "Além do Lattes" "Problema de pesquisa - como definir" "https://www.youtube.com/watch?v=hCg8qfqXQOM" 8
        , Lesson "Matemática com Profa Jaqueline Silva" "[LaTeX] Introdução ao LaTeX e ao Overleaf | Aula 01" "https://www.youtube.com/watch?v=Y1vdXYttLSA" 10
        , Lesson "Além do Lattes" "Como ARRASAR na APRESENTAÇÃO de trabalho em EVENTO acadêmico" "https://www.youtube.com/watch?v=QgZc-zmKAzY" 9
        ]
      )
    ]
