{- FOURMOLU_DISABLE -}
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
      , [ Lesson "UNIVESP" "Noção de Algoritmos" "https://www.youtube.com/watch?v=MQMm7JuCJCc" 20
        , Lesson "UNIVESP" "Fluxogramas" "https://www.youtube.com/watch?v=d54piSlu4zs" 17
        , Lesson "UNIVESP" "Sobre Python" "https://www.youtube.com/watch?v=sBZUFk243n4" 23
        , Lesson "UNIVESP" "Expressões aritméticas e operadores" "https://www.youtube.com/watch?v=ecE0tLSDFQY" 20
        , Lesson "UNIVESP" "Expressões lógicas e operadores" "https://www.youtube.com/watch?v=qRXno770Mfs" 16
        , Lesson "UNIVESP" "Variáveis" "https://www.youtube.com/watch?v=dFYaWTAemck" 15
        , Lesson "UNIVESP" "Strings" "https://www.youtube.com/watch?v=0u27gmeqJZU" 19
        , Lesson "UNIVESP" "Listas, tuplas e operadores" "https://www.youtube.com/watch?v=jIvDyTz5xDk" 13
        , Lesson "UNIVESP" "Tipos de dados" "https://www.youtube.com/watch?v=M8B_fvO6SaA" 17
        , Lesson "UNIVESP" "Biblioteca padrão Python" "https://www.youtube.com/watch?v=7zZR8z3CcR4" 15
        , Lesson "UNIVESP" "Programas em Python" "https://www.youtube.com/watch?v=BZ3O39957Oc" 16
        , Lesson "UNIVESP" "print(), input() e eval()" "https://www.youtube.com/watch?v=Dow-n6hqX-0" 18
        , Lesson "UNIVESP" "Definição de funções" "https://www.youtube.com/watch?v=qCabcDN0LYI" 20
        , Lesson "UNIVESP" "Documentação de programas" "https://www.youtube.com/watch?v=Kn-ekrQxvb8" 16
        , Lesson "UNIVESP" "Estruturas de condição de uma ou duas vias" "https://www.youtube.com/watch?v=shoFjracm08" 15
        , Lesson "UNIVESP" "Estruturas de condição de três ou mais vias" "https://www.youtube.com/watch?v=KsVwmmb_Dv8" 20
        , Lesson "UNIVESP" "Estruturas de repetição - for" "https://www.youtube.com/watch?v=lBeAoYop1JE" 19
        , Lesson "UNIVESP" "Estruturas de repetição - while" "https://www.youtube.com/watch?v=1YaGMruipOk" 16
        , Lesson "UNIVESP" "Outros comandos: break, continue e pass" "https://www.youtube.com/watch?v=UrPTIgsBiCU" 15
        , Lesson "UNIVESP" "Listas Multidimensionais" "https://www.youtube.com/watch?v=KeefJErKf9I" 16
        , Lesson "UNIVESP" "Depuração de programas" "https://www.youtube.com/watch?v=RDC5Eu2PKU0" 23
        ]
      )
    , ( "terminal-git"
      , [ Lesson "Daniel Bergholz" "Introdução: O que você aprenderá nesse curso?" "https://www.youtube.com/watch?v=VRR3V42EdSg" 10
        , Lesson "Daniel Bergholz" "Aula 1: O que é o terminal? E por que utilizá-lo?" "https://www.youtube.com/watch?v=BKRi5K4Ouuo" 16
        , Lesson "Daniel Bergholz" "Aula 2: Movimentando-se pelo sistema de arquivos" "https://www.youtube.com/watch?v=uNcSM7-45fY" 42
        , Lesson "Daniel Bergholz" "Aula 3: Aprendendo a ler o manual e passando argumentos para os comandos" "https://www.youtube.com/watch?v=a6FwSg0hVnM" 50
        , Lesson "Daniel Bergholz" "Aula 4: Instalando softwares (APT, DPKG e SNAP)" "https://www.youtube.com/watch?v=pV8Yeg9S44I" 57
        , Lesson "Daniel Bergholz" "Aula 5: Editando arquivos no terminal (VIM e NANO)" "https://www.youtube.com/watch?v=Oqui8e0OJ2w" 87
        , Lesson "Daniel Bergholz" "Aula 6: Usuários, grupos e permissões" "https://www.youtube.com/watch?v=fs49n76pWv8" 74
        , Lesson "Daniel Bergholz" "Aula 7: Redirecionamento de entrada e saída" "https://www.youtube.com/watch?v=Ofg2WlrSLfs" 37
        ]
      )
    , ( "matematica-de-base"
      , [ Lesson "UNIVESP" "Aula 1 - Apresentação da disciplina" "https://www.youtube.com/watch?v=kRbtTfM79Ls" 19
        , Lesson "UNIVESP" "Aula 2 - Noções de Lógica" "https://www.youtube.com/watch?v=ImCatYKG8UI" 22
        , Lesson "UNIVESP" "Aula 3 - Conjuntos Numéricos" "https://www.youtube.com/watch?v=-AheSXxm_bE" 22
        , Lesson "UNIVESP" "Aula 4 - Grandezas Proporcionais" "https://www.youtube.com/watch?v=qGdxJyaudHA" 21
        , Lesson "UNIVESP" "Aula 5 - Frações e Porcentagem" "https://www.youtube.com/watch?v=MYJS5dJR73s" 21
        , Lesson "UNIVESP" "Aula 6 - Potenciação" "https://www.youtube.com/watch?v=mKi8HsOyPbg" 21
        , Lesson "UNIVESP" "Aula 7 - Notação Científica" "https://www.youtube.com/watch?v=qS-Krjqmods" 21
        , Lesson "UNIVESP" "Aula 8 - Raízes em R" "https://www.youtube.com/watch?v=LOLTsguKiok" 22
        , Lesson "UNIVESP" "Aula 9 - Logaritmos (Parte 1)" "https://www.youtube.com/watch?v=EU6fKjdm-5E" 21
        , Lesson "UNIVESP" "Aula 10 - Logaritmos (Parte 2)" "https://www.youtube.com/watch?v=kGvtBDCBwxY" 22
        , Lesson "UNIVESP" "Aula 11 - Gráficos das funções exponencial e logaritmo" "https://www.youtube.com/watch?v=5Ze5c0NBVLs" 21
        , Lesson "UNIVESP" "Aula 12 - Polinômios (parte 1)" "https://www.youtube.com/watch?v=7fjeWSdyi24" 21
        , Lesson "UNIVESP" "Aula 13 - Polinômios (parte 2)" "https://www.youtube.com/watch?v=W_zgoj2redw" 22
        , Lesson "UNIVESP" "Aula 14 - Produtos Notáveis e Fatoração" "https://www.youtube.com/watch?v=NJa8HzoJCWg" 19
        , Lesson "UNIVESP" "Aula 15 - Matrizes - parte 1" "https://www.youtube.com/watch?v=Mtz6Cthhhoc" 24
        , Lesson "UNIVESP" "Aula 16 - Matrizes - parte 2" "https://www.youtube.com/watch?v=ypwf0woDlec" 21
        , Lesson "UNIVESP" "Aula 17 - Função polinomial do 1º grau" "https://www.youtube.com/watch?v=Vkxrhm_UcJU" 22
        , Lesson "UNIVESP" "Aula 18 - Equações e inequações do 1º grau" "https://www.youtube.com/watch?v=s5NXtCqH_ds" 23
        , Lesson "UNIVESP" "Aula 19 - Função polinomial do 2º grau" "https://www.youtube.com/watch?v=2JyOb30cPvQ" 22
        , Lesson "UNIVESP" "Aula 20 - Inequações do 2º grau" "https://www.youtube.com/watch?v=xUjNbDSA1NE" 21
        , Lesson "UNIVESP" "Aula 21 - Inequações produto e inequações quociente" "https://www.youtube.com/watch?v=MW7A08TirRY" 23
        , Lesson "UNIVESP" "Aula 22 - Trigonometria - parte 1" "https://www.youtube.com/watch?v=mmh3MYmRAqc" 18
        , Lesson "UNIVESP" "Aula 23 - Trigonometria - parte 2" "https://www.youtube.com/watch?v=igFX-ymOF3E" 22
        , Lesson "UNIVESP" "Aula 24 - Números Complexos" "https://www.youtube.com/watch?v=ZKP8evESWcM" 23
        ]
      )
    , ( "como-computador-funciona"
      , [ Lesson "UNIVESP" "Introdução aos Circuitos Digitais" "https://www.youtube.com/watch?v=zqqYV3MUO2A" 14
        , Lesson "UNIVESP" "Sistemas de Numeração" "https://www.youtube.com/watch?v=af5vKBsOAos" 19
        , Lesson "UNIVESP" "Portas Lógicas" "https://www.youtube.com/watch?v=AKcVR09WhaA" 16
        , Lesson "UNIVESP" "Álgebra Booleana" "https://www.youtube.com/watch?v=IUuPUhvCJHA" 14
        , Lesson "UNIVESP" "Simulação de Circuitos I" "https://www.youtube.com/watch?v=zSZryTGc6Fs" 10
        , Lesson "UNIVESP" "Mapa de Karnaugh" "https://www.youtube.com/watch?v=hyCTj4WxkFY" 16
        , Lesson "UNIVESP" "Circuitos Combinacionais" "https://www.youtube.com/watch?v=HFXlJJsAWWI" 16
        , Lesson "UNIVESP" "Simulação de Circuitos II" "https://www.youtube.com/watch?v=FQul0mts6QM" 13
        , Lesson "UNIVESP" "Representação de números com sinal e aritmética binária" "https://www.youtube.com/watch?v=MyD2-GWd6kM" 19
        , Lesson "UNIVESP" "Circuitos Aritméticos" "https://www.youtube.com/watch?v=kPD7Aw1SrdY" 17
        , Lesson "UNIVESP" "Simulação de Circuitos III" "https://www.youtube.com/watch?v=42cCI3pQClM" 15
        , Lesson "UNIVESP" "Elementos de Armazenamento" "https://www.youtube.com/watch?v=EgfLscElTS8" 18
        , Lesson "UNIVESP" "Registradores" "https://www.youtube.com/watch?v=qUTuU9c-ovg" 14
        , Lesson "UNIVESP" "Simulação de Circuitos IV" "https://www.youtube.com/watch?v=NMHWe-7hbic" 14
        , Lesson "UNIVESP" "Máquinas de Estado" "https://www.youtube.com/watch?v=uGRKEoTOinI" 14
        , Lesson "UNIVESP" "Análise e síntese de circuitos sequenciais" "https://www.youtube.com/watch?v=StJ6GImXPDQ" 16
        , Lesson "UNIVESP" "Simulação de Circuitos V" "https://www.youtube.com/watch?v=vptxbsQtCmU" 14
        , Lesson "UNIVESP" "Contadores" "https://www.youtube.com/watch?v=-h5VpPw71PE" 16
        , Lesson "UNIVESP" "Memórias" "https://www.youtube.com/watch?v=5uAfTCp5vjs" 13
        ]
      )
    , ( "desenho-de-programas"
      , [ Lesson "Curso em Vídeo" "Aula 16 - Tuplas" "https://www.youtube.com/watch?v=0LB3FSfjvao" 54
        , Lesson "Curso em Vídeo" "Aula 17 - Listas (Parte 1)" "https://www.youtube.com/watch?v=N1hTsbW50eM" 40
        , Lesson "Curso em Vídeo" "Aula 17 - Listas (Parte 2)" "https://www.youtube.com/watch?v=YV_JQmZNFsk" 39
        , Lesson "Curso em Vídeo" "Aula 19 - Dicionários" "https://www.youtube.com/watch?v=ZWj8o692qGY" 45
        , Lesson "Curso em Vídeo" "Aula 20 - Funções (Parte 1)" "https://www.youtube.com/watch?v=ezfr9d7wd_k" 52
        , Lesson "Curso em Vídeo" "Aula 21 - Funções (Parte 2)" "https://www.youtube.com/watch?v=etjJ_4Eqrk8" 50
        , Lesson "Curso em Vídeo" "Aula 22 - Módulos e Pacotes" "https://www.youtube.com/watch?v=s3r8_Aug4y8" 38
        , Lesson "Curso em Vídeo" "Aula 23 - Tratamento de Erros e Exceções" "https://www.youtube.com/watch?v=xz2B3bfNjEk" 38
        ]
      )
    , ( "matematica-discreta"
      , [ Lesson "UNIVESP" "Aula 01 - Introdução à matemática discreta" "https://www.youtube.com/watch?v=ib3F1c2oKpA" 23
        , Lesson "UNIVESP" "Aula 02 - Lógica proposicional" "https://www.youtube.com/watch?v=THieoMyTrLs" 22
        , Lesson "UNIVESP" "Aula 03 - Manipulação lógica de proposições" "https://www.youtube.com/watch?v=a_PDPUmCZSI" 22
        , Lesson "UNIVESP" "Aula 04 - Lógica de Predicados" "https://www.youtube.com/watch?v=JVdRaJ5__tc" 23
        , Lesson "UNIVESP" "Aula 05 - Técnicas de prova" "https://www.youtube.com/watch?v=1jAOBgL6lbg" 23
        , Lesson "UNIVESP" "Aula 06 - Provas de teoremas" "https://www.youtube.com/watch?v=47txTvB4x9o" 23
        , Lesson "UNIVESP" "Aula 07 - Indução matemática" "https://www.youtube.com/watch?v=C3Qyl25a1h8" 25
        , Lesson "UNIVESP" "Aula 08 - Relações e composição" "https://www.youtube.com/watch?v=gcgyBrlH2Cc" 22
        , Lesson "UNIVESP" "Aula 09 - Fecho de relações" "https://www.youtube.com/watch?v=vWskxT8JcQ8" 22
        , Lesson "UNIVESP" "Aula 10 - Funções e permutações" "https://www.youtube.com/watch?v=W5zo2DM8XGs" 23
        , Lesson "UNIVESP" "Aula 11 - Sequências e contagem" "https://www.youtube.com/watch?v=0YemTlFxvsU" 24
        , Lesson "UNIVESP" "Aula 12 - Introdução aos grafos" "https://www.youtube.com/watch?v=Uu6zgVOAPuM" 19
        , Lesson "UNIVESP" "Aula 13 - Caminhos e circuitos em grafos" "https://www.youtube.com/watch?v=n9GvKxn45gU" 16
        , Lesson "UNIVESP" "Aula 14 - Isomorfismo de grafos" "https://www.youtube.com/watch?v=QWZqVfHxgO0" 24
        ]
      )
    , ( "calculo"
      , [ Lesson "UNIVESP" "Aula 01 - A importância do cálculo na formação do engenheiro" "https://www.youtube.com/watch?v=Utj5xUmUEvk" 21
        , Lesson "UNIVESP" "Aula 02 - Funções de uma variável e seus gráficos" "https://www.youtube.com/watch?v=msu-IxpSZG0" 22
        , Lesson "UNIVESP" "Aula 03 - Limites (Parte 1)" "https://www.youtube.com/watch?v=h8mn9FJUrZg" 22
        , Lesson "UNIVESP" "Aula 04 - Limites (Parte 2)" "https://www.youtube.com/watch?v=v8cG4IgCOMI" 21
        , Lesson "UNIVESP" "Aula 05 - Derivada" "https://www.youtube.com/watch?v=qTc8dgd0Otk" 19
        , Lesson "UNIVESP" "Aula 06 - Reta tangente e aproximação linear" "https://www.youtube.com/watch?v=SUUBdMvkei0" 20
        , Lesson "UNIVESP" "Aula 07 - Regras de Derivação (parte 1)" "https://www.youtube.com/watch?v=6LRuQCqIYls" 20
        , Lesson "UNIVESP" "Aula 08 - Regras de Derivação (parte 2)" "https://www.youtube.com/watch?v=4bP2E-4X6z8" 22
        , Lesson "UNIVESP" "Aula 09 - Aplicações de derivadas - Taxa de variação" "https://www.youtube.com/watch?v=I_QQTHgddYc" 25
        , Lesson "UNIVESP" "Aula 10 - Derivadas de ordem superior" "https://www.youtube.com/watch?v=In865MbZw-0" 19
        , Lesson "UNIVESP" "Aula 11 - Regra da Cadeia" "https://www.youtube.com/watch?v=QKofygxAZuk" 22
        , Lesson "UNIVESP" "Aula 12 - Regra de L'hôpital" "https://www.youtube.com/watch?v=HM-2zOZJZYM" 22
        , Lesson "UNIVESP" "Aula 13 - Crescimento de funções" "https://www.youtube.com/watch?v=w0kBLUcjg-M" 21
        , Lesson "UNIVESP" "Aula 14 - Pontos de máximo e pontos de mínimo" "https://www.youtube.com/watch?v=57KmW0Gne9s" 20
        , Lesson "UNIVESP" "Aula 15 - Concavidade. Gráficos" "https://www.youtube.com/watch?v=-ETX6lmX7E4" 21
        , Lesson "UNIVESP" "Aula 16 - Gráficos de funções" "https://www.youtube.com/watch?v=qMFd7lT00Ko" 19
        , Lesson "UNIVESP" "Aula 17 - Polinômio de Taylor" "https://www.youtube.com/watch?v=rYLIouXKYZk" 23
        , Lesson "UNIVESP" "Aula 18 - Primitivas" "https://www.youtube.com/watch?v=5QdPUXwKbLo" 23
        , Lesson "UNIVESP" "Aula 19 - Integral Definida - Teorema Fundamental do Cálculo" "https://www.youtube.com/watch?v=pJpUMUJlLpk" 22
        , Lesson "UNIVESP" "Aula 20 - Aplicações" "https://www.youtube.com/watch?v=xfVyZXD_hyg" 22
        , Lesson "UNIVESP" "Aula 21 - Técnicas de integração - parte 1" "https://www.youtube.com/watch?v=gwd8FmP2gOc" 23
        , Lesson "UNIVESP" "Aula 22 - Técnicas de integração - parte 2" "https://www.youtube.com/watch?v=y5Lmgs9_H4A" 22
        , Lesson "UNIVESP" "Aula 23 - Aplicações da integral definida" "https://www.youtube.com/watch?v=_C9H1Y8y_UY" 21
        , Lesson "UNIVESP" "Aula 24 - Integrais Impróprias" "https://www.youtube.com/watch?v=v9ypbwVMt-k" 21
        ]
      )
    , ( "paginas-web"
      , [ Lesson "Curso em Vídeo" "Como a Internet funciona?" "https://www.youtube.com/watch?v=nlO5hySqJFA" 22
        , Lesson "Curso em Vídeo" "O que é domínio e hospedagem?" "https://www.youtube.com/watch?v=RFHSt1PCy0k" 20
        , Lesson "Curso em Vídeo" "A diferença entre HTML, CSS e JavaScript" "https://www.youtube.com/watch?v=B4FU3NFRTDw" 27
        , Lesson "Curso em Vídeo" "Instalando todas as ferramentas" "https://www.youtube.com/watch?v=UForX7ehChM" 14
        , Lesson "Curso em Vídeo" "Seu primeiro código HTML" "https://www.youtube.com/watch?v=E6CdIawPTh0" 18
        , Lesson "Curso em Vídeo" "Parágrafos e Quebras" "https://www.youtube.com/watch?v=f6NTJdtEFOc" 10
        , Lesson "Curso em Vídeo" "A tag img em HTML5" "https://www.youtube.com/watch?v=CwOmEetWMnU" 18
        , Lesson "Curso em Vídeo" "Hierarquia de Títulos" "https://www.youtube.com/watch?v=aiOEBhozEOg" 16
        , Lesson "Curso em Vídeo" "Semântica na HTML5 é importante" "https://www.youtube.com/watch?v=HaSgt1hK2Fs" 15
        , Lesson "Curso em Vídeo" "Negrito e Itálico do jeito certo" "https://www.youtube.com/watch?v=T-d_hsO3hUI" 12
        , Lesson "Curso em Vídeo" "Listas OL e UL" "https://www.youtube.com/watch?v=JlE0pzESf5g" 13
        , Lesson "Curso em Vídeo" "Links e Âncoras em HTML5" "https://www.youtube.com/watch?v=LeOVXQDsAIY" 12
        , Lesson "Curso em Vídeo" "Links internos" "https://www.youtube.com/watch?v=LeLnlT-ZKw8" 15
        , Lesson "Curso em Vídeo" "Imagens que se adaptam sozinhas" "https://www.youtube.com/watch?v=cAgkwPWE4hU" 13
        , Lesson "Curso em Vídeo" "Estilos CSS inline" "https://www.youtube.com/watch?v=byqhpuVpvEI" 16
        , Lesson "Curso em Vídeo" "Estilos CSS internos" "https://www.youtube.com/watch?v=fzyab4P2pn8" 13
        , Lesson "Curso em Vídeo" "Estilos CSS externos" "https://www.youtube.com/watch?v=-i1JVMspDJQ" 17
        , Lesson "Curso em Vídeo" "Representando Cores com CSS3" "https://www.youtube.com/watch?v=uKjKnztS3cY" 21
        , Lesson "Curso em Vídeo" "Famílias de fonte com CSS" "https://www.youtube.com/watch?v=dMp1UFD8_lE" 12
        , Lesson "Curso em Vídeo" "Tamanho de fonte e suas medidas" "https://www.youtube.com/watch?v=NGfPXJGiNH8" 12
        , Lesson "Curso em Vídeo" "Usando Google Fonts" "https://www.youtube.com/watch?v=FLuQonci9wU" 15
        , Lesson "Curso em Vídeo" "As diferenças entre id e class" "https://www.youtube.com/watch?v=zXfTjPrMC_0" 13
        , Lesson "Curso em Vídeo" "Pseudo-classes em CSS" "https://www.youtube.com/watch?v=WPtRX4n0UJs" 14
        , Lesson "Curso em Vídeo" "Modelo de Caixas: primeiros passos" "https://www.youtube.com/watch?v=3ZFYXkzXhqE" 17
        , Lesson "Curso em Vídeo" "Modelo de Caixas na prática (parte 1)" "https://www.youtube.com/watch?v=rXF1okX0v9E" 20
        , Lesson "Curso em Vídeo" "Modelo de Caixas na prática (parte 2)" "https://www.youtube.com/watch?v=-CPoDvZLQ6k" 19
        , Lesson "Curso em Vídeo" "Grouping Tags em HTML5" "https://www.youtube.com/watch?v=JPMm-jyKOaM" 15
        , Lesson "Curso em Vídeo" "Variáveis em CSS" "https://www.youtube.com/watch?v=3S5ts5bzvzM" 20
        , Lesson "Curso em Vídeo" "Responsividade para sites" "https://www.youtube.com/watch?v=WcGPSeuJDJ0" 20
        , Lesson "Curso em Vídeo" "Responsividade na prática" "https://www.youtube.com/watch?v=rAdHLNBTCgs" 14
        , Lesson "Curso em Vídeo" "Primeiro repositório git e GitHub" "https://www.youtube.com/watch?v=P0Hvrf8T3zo" 14
        , Lesson "Curso em Vídeo" "Hospedando site gratuitamente com GitHub Pages" "https://www.youtube.com/watch?v=_jI3782DGDc" 15
        , Lesson "Curso em Vídeo" "Sua primeira tabela em HTML" "https://www.youtube.com/watch?v=lIiZu-94PBk" 18
        , Lesson "Curso em Vídeo" "Como criar formulários com HTML5" "https://www.youtube.com/watch?v=Wa1Ji2t2gmc" 13
        , Lesson "Curso em Vídeo" "Usar Label vai melhorar seus formulários" "https://www.youtube.com/watch?v=MqdSffM1HZc" 13
        , Lesson "Curso em Vídeo" "Criando caixas de texto e de senha" "https://www.youtube.com/watch?v=SinNyasc-zU" 18
        , Lesson "Curso em Vídeo" "Checkbox e Radio button em HTML" "https://www.youtube.com/watch?v=iGDHFa4znHE" 13
        , Lesson "Curso em Vídeo" "O que são Media Queries em CSS" "https://www.youtube.com/watch?v=9rY8V2rvP2o" 13
        , Lesson "Curso em Vídeo" "Mobile First" "https://www.youtube.com/watch?v=q6SZKTHUQiw" 13
        , Lesson "Curso em Vídeo" "Iniciando um site mobile first" "https://www.youtube.com/watch?v=wU80w4xbNxQ" 16
        , Lesson "Curso em Vídeo" "Device breakpoints" "https://www.youtube.com/watch?v=S8YXMqDsbhA" 18
        , Lesson "Curso em Vídeo" "Menu responsivo com HTML5 e CSS3" "https://www.youtube.com/watch?v=Zp3fnf99kTg" 11
        , Lesson "Curso em Vídeo" "Primeiros passos com Flexbox CSS" "https://www.youtube.com/watch?v=YeGn9nGies0" 22
        , Lesson "Curso em Vídeo" "Direções e Eixos Flexbox CSS" "https://www.youtube.com/watch?v=qtGI16QcV1U" 19
        , Lesson "Curso em Vídeo" "Alinhamento nos eixos Flexbox" "https://www.youtube.com/watch?v=KKdr1KZeFqk" 24
        ]
      )
    , ( "estruturas-dados"
      , [ Lesson "UNIVESP" "Aula 1 - Apresentação da disciplina" "https://www.youtube.com/watch?v=y0B-vQI6Tiw" 14
        , Lesson "UNIVESP" "Aula 2 - Criação de uma primeira estrutura" "https://www.youtube.com/watch?v=x2DwllnUZDg" 21
        , Lesson "UNIVESP" "Aula 3 - Lista linear sequencial" "https://www.youtube.com/watch?v=g_nbG7L5ou0" 20
        , Lesson "UNIVESP" "Aula 4 - Lista linear sequencial (continuação)" "https://www.youtube.com/watch?v=iBoWPFDQC_I" 18
        , Lesson "UNIVESP" "Aula 5 - Lista ligada (implementação estática)" "https://www.youtube.com/watch?v=bUAPkUGEPSE" 24
        , Lesson "UNIVESP" "Aula 6 - Lista ligada (implementação dinâmica)" "https://www.youtube.com/watch?v=C6WOW0L1XO4" 22
        , Lesson "UNIVESP" "Aula 7 - Lista ligada circular com nó cabeça" "https://www.youtube.com/watch?v=bxwIm3F6aaQ" 18
        , Lesson "UNIVESP" "Aula 8 - Pilha - implementação estática" "https://www.youtube.com/watch?v=ruOzUIA4rbs" 14
        , Lesson "UNIVESP" "Aula 9 - Pilha - implementação dinâmica" "https://www.youtube.com/watch?v=iphqkUNXxek" 18
        , Lesson "UNIVESP" "Aula 10 - Deque" "https://www.youtube.com/watch?v=LawD4fYlEVo" 16
        , Lesson "UNIVESP" "Aula 11 - Fila (implementação estática)" "https://www.youtube.com/watch?v=rIzGHX6ai70" 14
        , Lesson "UNIVESP" "Aula 12 - Fila (implementação dinâmica)" "https://www.youtube.com/watch?v=tdRx2UeXBK4" 18
        , Lesson "UNIVESP" "Aula 13 - Duas pilhas - implementação estática" "https://www.youtube.com/watch?v=YVvSYat-eqE" 17
        , Lesson "UNIVESP" "Aula 14 - Matriz esparsa" "https://www.youtube.com/watch?v=C_ePgrEbLs0" 23
        , Lesson "UNIVESP" "Aula 15 - Árvores - Conceitos básicos" "https://www.youtube.com/watch?v=eiMMtyRBYCE" 17
        , Lesson "UNIVESP" "Aula 16 - Árvores binárias de pesquisa - Parte 1" "https://www.youtube.com/watch?v=7IKXYhqipK8" 18
        , Lesson "UNIVESP" "Aula 17 - Árvores binárias de pesquisa - Parte 2" "https://www.youtube.com/watch?v=O4AqgoO42pc" 18
        , Lesson "UNIVESP" "Aula 18 - Árvores binárias de pesquisa - Parte 3" "https://www.youtube.com/watch?v=3koM42vL6js" 18
        , Lesson "UNIVESP" "Aula 19 - Árvores N-árias" "https://www.youtube.com/watch?v=cbOtqNKNZHw" 19
        , Lesson "UNIVESP" "Aula 20 - Árvores N-árias: Tries" "https://www.youtube.com/watch?v=zNNKeMHIq14" 17
        , Lesson "UNIVESP" "Aula 21 - Árvores AVL" "https://www.youtube.com/watch?v=YkF76cOgtMQ" 17
        , Lesson "UNIVESP" "Aula 22 - Árvores AVL" "https://www.youtube.com/watch?v=2tXA9-0z4iI" 19
        , Lesson "UNIVESP" "Aula 23 - Grafos - Conceitos básicos" "https://www.youtube.com/watch?v=MC0u4f334mI" 17
        , Lesson "UNIVESP" "Aula 24 - Grafos - Representação" "https://www.youtube.com/watch?v=9m8wDGYWlXA" 18
        , Lesson "UNIVESP" "Aula 25 - Grafos - Operações básicas" "https://www.youtube.com/watch?v=1bNHNG0s7ug" 16
        , Lesson "UNIVESP" "Aula 26 - Grafos - Busca em profundidade" "https://www.youtube.com/watch?v=doH9o1sO-Cw" 18
        , Lesson "UNIVESP" "Aula 27 - Grafos - Busca em largura" "https://www.youtube.com/watch?v=RNJxSV3BmcI" 19
        , Lesson "UNIVESP" "Aula 28 - Grafos - Algoritmo de Dijkstra" "https://www.youtube.com/watch?v=ovkITlgyJ2s" 24
        ]
      )
    , ( "orientacao-a-objetos"
      , [ Lesson "UNIVESP" "Apresentação" "https://www.youtube.com/watch?v=IldU6EJ-CVk" 3
        , Lesson "UNIVESP" "Paradigmas de Programação e Introdução ao Paradigma Orientado a Objetos" "https://www.youtube.com/watch?v=9czhqT7OyUs" 24
        , Lesson "UNIVESP" "Java e Frameworks de Desenvolvimento" "https://www.youtube.com/watch?v=Cd7yxV_wqHs" 26
        , Lesson "UNIVESP" "Classes e Objetos" "https://www.youtube.com/watch?v=GHLFEhdk7Ys" 16
        , Lesson "UNIVESP" "Encapsulamento e Ocultação de Informação" "https://www.youtube.com/watch?v=fzdLzuD7RAg" 13
        , Lesson "UNIVESP" "Herança e Polimorfismo - Parte 1" "https://www.youtube.com/watch?v=cmxIBX44Uws" 18
        , Lesson "UNIVESP" "Herança e Polimorfismo - Parte 2" "https://www.youtube.com/watch?v=07SgD8JMHnY" 19
        , Lesson "UNIVESP" "Interfaces e Classes Abstratas" "https://www.youtube.com/watch?v=bOZQ9q7WhaY" 23
        , Lesson "UNIVESP" "Classes e Métodos Genéricos" "https://www.youtube.com/watch?v=ufJkkwdw1C4" 17
        , Lesson "UNIVESP" "Coleções - Parte 1" "https://www.youtube.com/watch?v=vr581qxQ4SE" 22
        , Lesson "UNIVESP" "Coleções - Parte 2" "https://www.youtube.com/watch?v=WIUq0-JRM8A" 23
        , Lesson "UNIVESP" "Conjuntos" "https://www.youtube.com/watch?v=TZm-hxppNhM" 19
        , Lesson "UNIVESP" "Mapas (Maps)" "https://www.youtube.com/watch?v=m-Vfco5-MXc" 24
        , Lesson "UNIVESP" "Exceções - Parte 1" "https://www.youtube.com/watch?v=dicmUJ5A6NY" 14
        , Lesson "UNIVESP" "Exceções - Parte 2" "https://www.youtube.com/watch?v=M4l_6bV_Wgw" 21
        , Lesson "UNIVESP" "Streams, Serialização e Desserialização de Objetos - Parte 1" "https://www.youtube.com/watch?v=vtL2r-WrPd8" 24
        , Lesson "UNIVESP" "Streams, Serialização e Desserialização de Objetos - Parte 2" "https://www.youtube.com/watch?v=1L8pBIFlxYs" 21
        , Lesson "UNIVESP" "Threads em Java" "https://www.youtube.com/watch?v=EEkwS9NB8UE" 22
        , Lesson "UNIVESP" "Programação Java para Redes de Computadores - Parte 1" "https://www.youtube.com/watch?v=56GZv0RA5hI" 19
        , Lesson "UNIVESP" "Programação Java para Redes de Computadores - Parte 2" "https://www.youtube.com/watch?v=GTrpqriUxQI" 12
        ]
      )
    , ( "algebra-linear"
      , [ Lesson "UNIVESP" "Apresentação" "https://www.youtube.com/watch?v=WsLmdMPU3Rc" 3
        , Lesson "UNIVESP" "Aula 1 - Matrizes e Determinantes (Parte 1)" "https://www.youtube.com/watch?v=r1o7RryS8WM" 22
        , Lesson "UNIVESP" "Aula 2 - Matrizes e Determinantes (Parte 2)" "https://www.youtube.com/watch?v=u4xKswRO4bQ" 21
        , Lesson "UNIVESP" "Aula 3 - Equações" "https://www.youtube.com/watch?v=nPds6INVaEo" 8
        , Lesson "UNIVESP" "Aula 4 - Sistemas de Equações Lineares" "https://www.youtube.com/watch?v=oGYDPxcNMmw" 25
        , Lesson "UNIVESP" "Aula 5 - Vetores e espaço vetorial" "https://www.youtube.com/watch?v=FAJ5DFY6d0k" 20
        , Lesson "UNIVESP" "Aula 6 - Base, mudança de base" "https://www.youtube.com/watch?v=lQT17sdopbA" 22
        , Lesson "UNIVESP" "Aula 7 - Transformações Lineares" "https://www.youtube.com/watch?v=FcNZNzdOugY" 18
        , Lesson "UNIVESP" "Aula 8 - Transformações lineares planas" "https://www.youtube.com/watch?v=NrzNe_AJeCs" 15
        , Lesson "UNIVESP" "Aula 9 - Transformações lineares no espaço" "https://www.youtube.com/watch?v=FW7VQEubh3w" 17
        , Lesson "UNIVESP" "Aula 10 - Resolução de exercícios e operadores lineares" "https://www.youtube.com/watch?v=wm4Vlu9LFCg" 19
        , Lesson "UNIVESP" "Aula 11 - Autovalores e Autovetores" "https://www.youtube.com/watch?v=SazzwSJPd_g" 19
        , Lesson "UNIVESP" "Aula 12 - Autovalores e Autovetores - Aplicações" "https://www.youtube.com/watch?v=h_cKoTIEgHg" 8
        , Lesson "UNIVESP" "Aula 13 - Espaços vetoriais com produtos internos" "https://www.youtube.com/watch?v=0D-8NoSYPPk" 24
        , Lesson "UNIVESP" "Aula 14 - Espaços vetoriais com produtos internos - aplicações" "https://www.youtube.com/watch?v=ngQp4Uh84Pk" 12
        ]
      )
    , ( "arquitetura-de-computadores"
      , [ Lesson "UNIVESP" "Aula 1 - Abstrações e tecnologias computacionais" "https://www.youtube.com/watch?v=HgA-oXOV7kI" 25
        , Lesson "UNIVESP" "Aula 2 - Desempenho de Computadores" "https://www.youtube.com/watch?v=HJirZ2sHWgM" 21
        , Lesson "UNIVESP" "Aula 3 - Barreira de potência e multicores" "https://www.youtube.com/watch?v=0FK13IR3P9M" 22
        , Lesson "UNIVESP" "Aula 4 - Programa armazenado e organizações" "https://www.youtube.com/watch?v=Y8Rqq6f_Shs" 21
        , Lesson "UNIVESP" "Aula 5 - Arquitetura do conjunto de instruções" "https://www.youtube.com/watch?v=i01yuM5KyNg" 23
        , Lesson "UNIVESP" "Aula 6 - Conjunto de Instruções do MIPS" "https://www.youtube.com/watch?v=VYSy21RwNIc" 22
        , Lesson "UNIVESP" "Aula 7 - Conjunto de Instruções do MIPS (Parte 2)" "https://www.youtube.com/watch?v=i_NeQ2hblX0" 23
        , Lesson "UNIVESP" "Aula 8 - Tradução, compilação e desempenho" "https://www.youtube.com/watch?v=UnBiGE_8zaM" 25
        , Lesson "UNIVESP" "Aula 9 - Processador: fluxo de dados" "https://www.youtube.com/watch?v=x2UsuPvRD5k" 24
        , Lesson "UNIVESP" "Aula 10 - Organizações paralelas (pipeline) do processador" "https://www.youtube.com/watch?v=tiVY7TAIiSI" 26
        , Lesson "UNIVESP" "Aula 11 - Hierarquia de Memória: definições e desempenho" "https://www.youtube.com/watch?v=w3V4_x15cbU" 25
        , Lesson "UNIVESP" "Aula 12 - Memória Cache" "https://www.youtube.com/watch?v=7j7A88izk8E" 24
        , Lesson "UNIVESP" "Aula 13 - Armazenamento" "https://www.youtube.com/watch?v=xwj1sOe_11w" 23
        , Lesson "UNIVESP" "Aula 14 - Tópicos de entrada e saída" "https://www.youtube.com/watch?v=O2YILF5BfIE" 23
        ]
      )
    , ( "javascript-no-navegador"
      , [ Lesson "Curso em Vídeo" "Aula 1 - O que o JavaScript é capaz de fazer?" "https://www.youtube.com/watch?v=Ptbk2af68e8" 29
        , Lesson "Curso em Vídeo" "Aula 2 - JavaScript: como chegamos até aqui?" "https://www.youtube.com/watch?v=rUTKomc2gG8" 25
        , Lesson "Curso em Vídeo" "Aula 3 - Dando os primeiros passos" "https://www.youtube.com/watch?v=FdePtO5JSd0" 33
        , Lesson "Curso em Vídeo" "Aula 4 - Criando o seu primeiro script" "https://www.youtube.com/watch?v=OmmJBfcMJA8" 24
        , Lesson "Curso em Vídeo" "Aula 5 - Variáveis e Tipos Primitivos" "https://www.youtube.com/watch?v=Vbabsye7mWo" 32
        , Lesson "Curso em Vídeo" "Aula 6 - Tratamento de dados" "https://www.youtube.com/watch?v=OJgu_KCCUSY" 39
        , Lesson "Curso em Vídeo" "Aula 7 - Operadores (Parte 1)" "https://www.youtube.com/watch?v=hZG9ODUdxHo" 26
        , Lesson "Curso em Vídeo" "Aula 8 - Operadores (Parte 2)" "https://www.youtube.com/watch?v=BP63NhITvao" 24
        , Lesson "Curso em Vídeo" "Aula 9 - Introdução ao DOM" "https://www.youtube.com/watch?v=WWZX8RWLxIk" 28
        , Lesson "Curso em Vídeo" "Aula 10 - Eventos DOM" "https://www.youtube.com/watch?v=wWnBB-mZIvY" 29
        , Lesson "Curso em Vídeo" "Aula 11 - Condições (Parte 1)" "https://www.youtube.com/watch?v=cOdG4eACN2A" 28
        , Lesson "Curso em Vídeo" "Aula 12 - Condições (Parte 2)" "https://www.youtube.com/watch?v=EEStcIe8rAM" 29
        , Lesson "Curso em Vídeo" "Aula 13 - Repetições (Parte 1)" "https://www.youtube.com/watch?v=5rZqYPKIwkY" 20
        , Lesson "Curso em Vídeo" "Aula 14 - Repetições (Parte 2)" "https://www.youtube.com/watch?v=eX-lkN_Zahc" 20
        , Lesson "Curso em Vídeo" "Aula 15 - Variáveis Compostas" "https://www.youtube.com/watch?v=XdkW62tkAgU" 33
        , Lesson "Curso em Vídeo" "Aula 16 - Funções" "https://www.youtube.com/watch?v=mc3TKp2XzhI" 26
        , Lesson "Curso em Vídeo" "Aula 17 - Próximos Passos" "https://www.youtube.com/watch?v=roP93FA-NgU" 21
        ]
      )
    , ( "algoritmos"
      , [ Lesson "UNIVESP" "Introdução ao Projeto e Análise de Algoritmos" "https://www.youtube.com/watch?v=1IdzuBjQojI" 24
        , Lesson "UNIVESP" "Modelos computacionais" "https://www.youtube.com/watch?v=jf3UeWVb2AI" 20
        , Lesson "UNIVESP" "Estudo da complexidade dos algoritmos (notação assintótica)" "https://www.youtube.com/watch?v=WXI3xX90k0U" 22
        , Lesson "UNIVESP" "Indução matemática" "https://www.youtube.com/watch?v=_rf2e-UMyco" 21
        , Lesson "UNIVESP" "Algoritmos de Ordenação" "https://www.youtube.com/watch?v=xG-yi7wzaCI" 20
        , Lesson "UNIVESP" "Recorrência e relações de recorrência em algoritmos" "https://www.youtube.com/watch?v=CEg7Tl5Er30" 16
        , Lesson "UNIVESP" "Divisão e Conquista" "https://www.youtube.com/watch?v=OCFyu4q1YOw" 20
        , Lesson "UNIVESP" "Divisão e Conquista - Método da Substituição" "https://www.youtube.com/watch?v=-bsUqYj_fnU" 16
        , Lesson "UNIVESP" "Divisão e Conquista - Método da árvore de recursão e Método Mestre" "https://www.youtube.com/watch?v=op_5UakucUo" 23
        , Lesson "UNIVESP" "Grafos" "https://www.youtube.com/watch?v=wm_l4BMp2ko" 21
        , Lesson "UNIVESP" "Busca em Largura em Grafos" "https://www.youtube.com/watch?v=u-ragWef0ng" 15
        , Lesson "UNIVESP" "Busca em Profundidade em Grafos" "https://www.youtube.com/watch?v=_RGVxu-A8IE" 13
        , Lesson "UNIVESP" "Introdução aos Algoritmos Gulosos" "https://www.youtube.com/watch?v=f59qUePBc7s" 15
        , Lesson "UNIVESP" "Algoritmo de Dijkstra" "https://www.youtube.com/watch?v=bP0X4Akx3OE" 21
        , Lesson "UNIVESP" "A codificação de Huffman" "https://www.youtube.com/watch?v=aXgRrGew3pI" 18
        , Lesson "UNIVESP" "Introdução à Programação Dinâmica" "https://www.youtube.com/watch?v=G3pJMPqWeVw" 18
        , Lesson "UNIVESP" "Programação dinâmica aplicada a problemas de otimização (Parte 1)" "https://www.youtube.com/watch?v=PXapliCklS4" 16
        , Lesson "UNIVESP" "Programação dinâmica aplicada a problemas de otimização (Parte 2)" "https://www.youtube.com/watch?v=Fta5Wy8DB7k" 22
        , Lesson "UNIVESP" "Redução" "https://www.youtube.com/watch?v=gKLgLgAfbEE" 17
        , Lesson "UNIVESP" "Classes P e NP" "https://www.youtube.com/watch?v=7yAMl1ltKEs" 14
        , Lesson "UNIVESP" "NP Completude" "https://www.youtube.com/watch?v=uSgUqx49r4c" 18
        ]
      )
    , ( "probabilidade"
      , [ Lesson "UNIVESP" "Aula 01 - Introdução à estatística" "https://www.youtube.com/watch?v=FDN6lXBj5Oo" 21
        , Lesson "UNIVESP" "Aula 02 - Probabilidade. Conceitos fundamentais" "https://www.youtube.com/watch?v=yWJB3nMHRYE" 20
        , Lesson "UNIVESP" "Aula 03 - Exercícios sobre probabilidade" "https://www.youtube.com/watch?v=qPUjLQStxzc" 22
        , Lesson "UNIVESP" "Aula 04 - Contagem" "https://www.youtube.com/watch?v=U-x0-WCHFRo" 14
        , Lesson "UNIVESP" "Aula 05 - Teoremas de probabilidade" "https://www.youtube.com/watch?v=Q6PQkFYiCRs" 11
        , Lesson "UNIVESP" "Aula 06 - Exercícios sobre probabilidade" "https://www.youtube.com/watch?v=WEUzStGJIiQ" 19
        , Lesson "UNIVESP" "Aula 07 - Variáveis aleatórias" "https://www.youtube.com/watch?v=K1MXYc_89D8" 25
        , Lesson "UNIVESP" "Aula 08 - Exercícios sobre variáveis aleatórias" "https://www.youtube.com/watch?v=rsbhyTtwHfg" 18
        , Lesson "UNIVESP" "Aula 09 - Distribuições de probabilidade" "https://www.youtube.com/watch?v=ZAIBVL4koGQ" 25
        , Lesson "UNIVESP" "Aula 10 - Exercícios sobre distribuições de probabilidade" "https://www.youtube.com/watch?v=s28ss1X8W6Q" 23
        , Lesson "UNIVESP" "Aula 11 - Amostragem - Conceitos Fundamentais" "https://www.youtube.com/watch?v=Vq1HiVbq7Sc" 28
        , Lesson "UNIVESP" "Aula 12 - Exercícios amostragem" "https://www.youtube.com/watch?v=8ORL744-mog" 15
        , Lesson "UNIVESP" "Aula 13 - Distribuição de frequência" "https://www.youtube.com/watch?v=JI7Qg6-vkKM" 26
        , Lesson "UNIVESP" "Aula 14 - Exercícios - Distribuição de frequências" "https://www.youtube.com/watch?v=Ol6NpWnsU-c" 22
        , Lesson "UNIVESP" "Aula 15 - Medidas de posição e dispersão" "https://www.youtube.com/watch?v=UYxzHu6UHA8" 29
        , Lesson "UNIVESP" "Aula 16 - Exercícios medidas de posição e dispersão" "https://www.youtube.com/watch?v=0YG-J_7c13w" 31
        , Lesson "UNIVESP" "Aula 18 - Exercícios sobre intervalo de confiança para média" "https://www.youtube.com/watch?v=cDriIcDVeL4" 18
        , Lesson "UNIVESP" "Aula 19 - Intervalo de confiança para proporção e média com variância desconhecida" "https://www.youtube.com/watch?v=aCu4Ibc5dWU" 21
        , Lesson "UNIVESP" "Aula 20 - Exercícios sobre intervalo de confiança para proporção e média com variância desconhecida" "https://www.youtube.com/watch?v=RgurwuK_UZY" 20
        , Lesson "UNIVESP" "Aula 21 - Teste de Hipóteses para Média" "https://www.youtube.com/watch?v=9zMREPL93WA" 22
        , Lesson "UNIVESP" "Aula 22 - Exercícios sobre Teste de Hipóteses para Média" "https://www.youtube.com/watch?v=XFlQjItLTZs" 16
        , Lesson "UNIVESP" "Aula 23 - Teste de Hipóteses para Proporção" "https://www.youtube.com/watch?v=1N4-Su2XDgU" 17
        , Lesson "UNIVESP" "Aula 24 - Teste de Hipóteses para Média com Variância Desconhecida" "https://www.youtube.com/watch?v=T9EMGDIBX8E" 17
        , Lesson "UNIVESP" "Aula 25 - Correlação e Regressão" "https://www.youtube.com/watch?v=v6kI-9s2Qhk" 25
        , Lesson "UNIVESP" "Aula 26 - Exercícios sobre Correlação" "https://www.youtube.com/watch?v=sKchGCUYJ5A" 20
        , Lesson "UNIVESP" "Aula 27 - Correlação e Regressão" "https://www.youtube.com/watch?v=5WTiDaJg62k" 23
        , Lesson "UNIVESP" "Aula 28 - Exercícios sobre Regressão" "https://www.youtube.com/watch?v=15nIzjMjjEQ" 17
        ]
      )
    , ( "programar-em-c"
      , [ Lesson "Programação Descomplicada (André Backes)" "Aula 01 - Esqueleto de um programa em C" "https://www.youtube.com/watch?v=GiCt0Cwcp-U" 3
        , Lesson "Programação Descomplicada (André Backes)" "Aula 02 - Declaração de Variáveis" "https://www.youtube.com/watch?v=q51cHsgRHU4" 6
        , Lesson "Programação Descomplicada (André Backes)" "Aula 03 - Comando printf" "https://www.youtube.com/watch?v=07YPObbEpU8" 3
        , Lesson "Programação Descomplicada (André Backes)" "Aula 04 - Comando scanf" "https://www.youtube.com/watch?v=yQx8sD6vK6M" 4
        , Lesson "Programação Descomplicada (André Backes)" "Aula 25 - Array / Vetor" "https://www.youtube.com/watch?v=CtM7o2rsTic" 9
        , Lesson "Programação Descomplicada (André Backes)" "Aula 26 - Array / Matriz" "https://www.youtube.com/watch?v=3TP0e-bfdfw" 6
        , Lesson "Programação Descomplicada (André Backes)" "Aula 31 - Strings: conceitos básicos" "https://www.youtube.com/watch?v=5mJZh_ikDaQ" 7
        , Lesson "Programação Descomplicada (André Backes)" "Aula 32 - Strings: biblioteca string.h" "https://www.youtube.com/watch?v=MEkrf1O_CIU" 7
        , Lesson "Programação Descomplicada (André Backes)" "Aula 35 - Introdução as Estruturas (struct)" "https://www.youtube.com/watch?v=MatsUCe5uZw" 8
        , Lesson "Programação Descomplicada (André Backes)" "Aula 36 - Trabalhando com estruturas (struct)" "https://www.youtube.com/watch?v=CAnQ6i8OwJA" 6
        , Lesson "Programação Descomplicada (André Backes)" "Aula 37 - Arrays de struct" "https://www.youtube.com/watch?v=tbvo4QFyzqQ" 6
        , Lesson "Programação Descomplicada (André Backes)" "Aula 38 - Aninhamento de struct" "https://www.youtube.com/watch?v=34_5n_NkDYU" 5
        , Lesson "Programação Descomplicada (André Backes)" "Aula 41 - Enum" "https://www.youtube.com/watch?v=53onugS0M0A" 6
        , Lesson "Programação Descomplicada (André Backes)" "Aula 42 - Comando Typedef" "https://www.youtube.com/watch?v=JmarMwaT_KQ" 4
        , Lesson "Programação Descomplicada (André Backes)" "Aula 43 - Função: Visão Geral" "https://www.youtube.com/watch?v=OrF2ydZIELk" 5
        , Lesson "Programação Descomplicada (André Backes)" "Aula 44 - Parâmetros da função" "https://www.youtube.com/watch?v=5BBD_IfFUtk" 5
        , Lesson "Programação Descomplicada (André Backes)" "Aula 46 - Retorno de uma Função" "https://www.youtube.com/watch?v=E3zGQKc0BX4" 7
        , Lesson "Programação Descomplicada (André Backes)" "Aula 47 - Função: Passagem por Valor" "https://www.youtube.com/watch?v=4Astcs8IW3s" 4
        , Lesson "Programação Descomplicada (André Backes)" "Aula 48 - Função: Passagem por Referência" "https://www.youtube.com/watch?v=E-r4WkkwbVI" 7
        , Lesson "Programação Descomplicada (André Backes)" "Aula 49 - Função: Array como parâmetro" "https://www.youtube.com/watch?v=SAhR1h3LpDY" 8
        , Lesson "Programação Descomplicada (André Backes)" "Aula 50 - Função: struct como parâmetro" "https://www.youtube.com/watch?v=QuSHZ2IOYB4" 6
        , Lesson "Programação Descomplicada (André Backes)" "Aula 55 - Ponteiros: Conceitos" "https://www.youtube.com/watch?v=SJzd9x2S2yg" 9
        , Lesson "Programação Descomplicada (André Backes)" "Aula 56 - Ponteiros: Operações" "https://www.youtube.com/watch?v=cg1mnWupbTE" 8
        , Lesson "Programação Descomplicada (André Backes)" "Aula 57 - Ponteiro Genérico" "https://www.youtube.com/watch?v=bqw-GebrvEU" 8
        , Lesson "Programação Descomplicada (André Backes)" "Aula 58 - Ponteiros e Arrays" "https://www.youtube.com/watch?v=w_BBUJWS-50" 10
        , Lesson "Programação Descomplicada (André Backes)" "Aula 59 - Ponteiro para Ponteiro" "https://www.youtube.com/watch?v=2-GllOuAYFE" 7
        , Lesson "Programação Descomplicada (André Backes)" "Aula 60 - Alocação Dinâmica: Introdução" "https://www.youtube.com/watch?v=ErOmueylikM" 5
        , Lesson "Programação Descomplicada (André Backes)" "Aula 61 - Alocação Dinâmica: sizeof()" "https://www.youtube.com/watch?v=p2ihD9uDZs4" 5
        , Lesson "Programação Descomplicada (André Backes)" "Aula 62 - Alocação Dinâmica: malloc()" "https://www.youtube.com/watch?v=iU9CL5d-P5U" 7
        , Lesson "Programação Descomplicada (André Backes)" "Aula 63 - Alocação Dinâmica: calloc()" "https://www.youtube.com/watch?v=34uZMXVQd08" 7
        , Lesson "Programação Descomplicada (André Backes)" "Aula 64 - Alocação Dinâmica: Realloc" "https://www.youtube.com/watch?v=vEMTGkANXM4" 7
        , Lesson "Programação Descomplicada (André Backes)" "Aula 65 - Alocação Dinâmica: Alocação de Matrizes" "https://www.youtube.com/watch?v=W4vbwEJn11U" 7
        , Lesson "Programação Descomplicada (André Backes)" "Aula 66 - Arquivos: Introdução" "https://www.youtube.com/watch?v=LNu-0bzxpos" 4
        , Lesson "Programação Descomplicada (André Backes)" "Aula 67 - Arquivos: Arquivos texto e binário" "https://www.youtube.com/watch?v=ueg-IE8cZH4" 6
        , Lesson "Programação Descomplicada (André Backes)" "Aula 68 - Arquivos: Abrir e Fechar" "https://www.youtube.com/watch?v=uYymG_oUPeY" 8
        , Lesson "Programação Descomplicada (André Backes)" "Aula 69 - Arquivos: fputc()" "https://www.youtube.com/watch?v=X6BcBhRCR8M" 5
        , Lesson "Programação Descomplicada (André Backes)" "Aula 70 - Arquivos: fgetc()" "https://www.youtube.com/watch?v=FwW2T3jGvdg" 5
        , Lesson "Programação Descomplicada (André Backes)" "Aula 73 - Arquivos: fputs()" "https://www.youtube.com/watch?v=ODjgyg6WbPk" 5
        , Lesson "Programação Descomplicada (André Backes)" "Aula 74 - Arquivos: fgets()" "https://www.youtube.com/watch?v=GDVPYnD-T_w" 6
        , Lesson "Programação Descomplicada (André Backes)" "Aula 75 - Arquivos: fwrite()" "https://www.youtube.com/watch?v=rBnZTxbWqZQ" 7
        , Lesson "Programação Descomplicada (André Backes)" "Aula 76 - Arquivos: fread()" "https://www.youtube.com/watch?v=ZxuacsaCdaI" 7
        , Lesson "Programação Descomplicada (André Backes)" "Aula 79 - Arquivos: fseek() e rewind()" "https://www.youtube.com/watch?v=cdXGEy-6jMU" 7
        , Lesson "Programação Descomplicada (André Backes)" "Aula 80 - Parâmetros da função main()" "https://www.youtube.com/watch?v=QsDFm8mtyJg" 7
        , Lesson "Programação Descomplicada (André Backes)" "Aula 94 - Ponteiro para função" "https://www.youtube.com/watch?v=naNqY-3Tha4" 8
        , Lesson "Programação Descomplicada (André Backes)" "Aula 100 - Manipulação de memória - Parte 1" "https://www.youtube.com/watch?v=TQYYLTCoOTY" 10
        ]
      )
    , ( "modelagem-e-sql"
      , [ Lesson "UNIVESP" "Aula 01 - Visão geral sobre banco de dados e motivação" "https://www.youtube.com/watch?v=pmAxIs5U1KI" 23
        , Lesson "UNIVESP" "Aula 02 - Modelo Entidade-Relacionamento (MER) - Parte I" "https://www.youtube.com/watch?v=oPlXecD-gZM" 19
        , Lesson "UNIVESP" "Aula 03 - Modelo Entidade-Relacionamento (MER) - Parte II" "https://www.youtube.com/watch?v=KFIATc9nTrQ" 24
        , Lesson "UNIVESP" "Aula 04 - Modelo Entidade - Relacionamento estendido" "https://www.youtube.com/watch?v=39058AQgBuA" 17
        , Lesson "UNIVESP" "Aula 05 - Modelo Relacional (R) - características, formalização e restrições" "https://www.youtube.com/watch?v=yLuJbXcAvoc" 26
        , Lesson "UNIVESP" "Aula 06 - Mapeamento MER para Relacional - Parte I: entidades, atributos, chaves" "https://www.youtube.com/watch?v=cQP-k9farRk" 19
        , Lesson "UNIVESP" "Aula 07 - Mapeamento MER para Relacional - Parte II: relacionamentos, cardinalidades" "https://www.youtube.com/watch?v=HXNQEfG4-mA" 15
        , Lesson "UNIVESP" "Aula 08 - Mapeamento MER para Relacional - Parte III" "https://www.youtube.com/watch?v=JKOGucl3KF0" 23
        , Lesson "UNIVESP" "Aula 09 - Ferramentas CASE para modelagem de banco de dados" "https://www.youtube.com/watch?v=sau3lHggfwE" 24
        , Lesson "UNIVESP" "Aula 10 - Linguagem de consulta - Álgebra Relacional - Parte I" "https://www.youtube.com/watch?v=jhD9WYNWorA" 31
        , Lesson "UNIVESP" "Aula 11 - Linguagem de consulta - Álgebra Relacional - Parte II" "https://www.youtube.com/watch?v=mjjjwrh6_6Q" 21
        , Lesson "UNIVESP" "Aula 12 - Linguagem de consulta - Cálculo Relacional" "https://www.youtube.com/watch?v=doJ1dI00Xbg" 28
        , Lesson "UNIVESP" "Aula 13 - Linguagem de consulta - SQL Parte I" "https://www.youtube.com/watch?v=-HSyOYvksVw" 20
        , Lesson "UNIVESP" "Aula 14 - Linguagem de consulta - SQL Parte II" "https://www.youtube.com/watch?v=XnS8XCXPkuk" 24
        , Lesson "UNIVESP" "Aula 15 - Linguagem de consulta - SQL Parte III" "https://www.youtube.com/watch?v=oFti3s_Lc_o" 19
        , Lesson "UNIVESP" "Aula 16 - Linguagem de consulta - SQL Parte IV" "https://www.youtube.com/watch?v=qxoBxi7LpXk" 25
        , Lesson "UNIVESP" "Aula 17 - Diretrizes informais para um bom projeto de banco de dados" "https://www.youtube.com/watch?v=1Pcgwf5q9d4" 25
        , Lesson "UNIVESP" "Aula 18 - Dependências Funcionais" "https://www.youtube.com/watch?v=KuakqxxghF8" 26
        , Lesson "UNIVESP" "Aula 19 - Formas Normais - Parte I" "https://www.youtube.com/watch?v=Bt4UzD6yjF4" 23
        , Lesson "UNIVESP" "Aula 20 - Formas Normais - Parte II" "https://www.youtube.com/watch?v=pIvuT6YMtDI" 23
        , Lesson "UNIVESP" "Aula 21 - Aspectos de Segurança para Bancos de Dados" "https://www.youtube.com/watch?v=tvEpRQinYk4" 23
        , Lesson "UNIVESP" "Aula 22 - Noções sobre Processamento de Consultas" "https://www.youtube.com/watch?v=pKlSEKNhYfc" 26
        , Lesson "UNIVESP" "Aula 23 - Arquiteturas de Bancos de Dados" "https://www.youtube.com/watch?v=FgxWsxXXYD8" 30
        , Lesson "UNIVESP" "Aula 24 - Transações" "https://www.youtube.com/watch?v=3FgsyHRG4SQ" 27
        , Lesson "UNIVESP" "Aula 25 - Controle de concorrência - Parte I" "https://www.youtube.com/watch?v=zhL3pp4NdDY" 23
        , Lesson "UNIVESP" "Aula 26 - Controle de concorrência - Parte II" "https://www.youtube.com/watch?v=5IlGUIvRu3k" 24
        , Lesson "UNIVESP" "Aula 27 - Recuperação de falhas - Parte I" "https://www.youtube.com/watch?v=YgaOjbVeza0" 23
        , Lesson "UNIVESP" "Aula 28 - Recuperação de falhas - Parte II" "https://www.youtube.com/watch?v=r0wbNxHhAW8" 28
        ]
      )
    , ( "engenharia-de-software"
      , [ Lesson "UNIVESP" "Aula 01 - Modelos de processo de software e atividades de software" "https://www.youtube.com/watch?v=kO1PSkzTsYc" 23
        , Lesson "UNIVESP" "Aula 02 - Processo unificado" "https://www.youtube.com/watch?v=o-09AFlJZTo" 20
        , Lesson "UNIVESP" "Aula 03 - Métodos ágeis, desenvolvimento ágil e dirigido a planos" "https://www.youtube.com/watch?v=3vwne84TMgI" 25
        , Lesson "UNIVESP" "Aula 04 - Programação extrema e escalamento de métodos ágeis" "https://www.youtube.com/watch?v=hF50lDTLYpo" 22
        , Lesson "UNIVESP" "Aula 05 - Tipos de requisitos" "https://www.youtube.com/watch?v=Pn93e2fgIro" 18
        , Lesson "UNIVESP" "Aula 06 - Processo de engenharia de requisitos" "https://www.youtube.com/watch?v=KT8HIqryUV8" 15
        , Lesson "UNIVESP" "Aula 07 - Elicitação e análise de requisitos" "https://www.youtube.com/watch?v=ME0LrcqbeO0" 20
        , Lesson "UNIVESP" "Aula 08 - Validação e gerenciamento de requisitos" "https://www.youtube.com/watch?v=WOyF1_dEiTA" 20
        , Lesson "UNIVESP" "Aula 09 - Modelos de contexto e modelos de interação" "https://www.youtube.com/watch?v=KFTkzZ0Vfw0" 22
        , Lesson "UNIVESP" "Aula 10 - Modelos estruturais" "https://www.youtube.com/watch?v=0uhwR0ieLaM" 17
        , Lesson "UNIVESP" "Aula 11 - Modelos comportamentais e Engenharia dirigida a modelos" "https://www.youtube.com/watch?v=i6iCstibmtI" 24
        , Lesson "UNIVESP" "Aula 12 - Projeto de software e Padrões de projeto" "https://www.youtube.com/watch?v=Zywc5kZyscg" 23
        , Lesson "UNIVESP" "Aula 13 - Projeto de arquitetura de software (parte 1)" "https://www.youtube.com/watch?v=2R4l995J2Jw" 20
        , Lesson "UNIVESP" "Aula 14 - Projeto de arquitetura de software (parte 2)" "https://www.youtube.com/watch?v=PwRvSNgbibU" 21
        , Lesson "UNIVESP" "Aula 15 - Arquitetura orientada a serviços" "https://www.youtube.com/watch?v=jjv3Cati4NY" 22
        , Lesson "UNIVESP" "Aula 16 - Gerenciamento de configurações (Parte 1)" "https://www.youtube.com/watch?v=eNYNv156YlY" 19
        , Lesson "UNIVESP" "Aula 17 - Gerenciamento de configurações (Parte 2)" "https://www.youtube.com/watch?v=Rflg8-dBd_c" 22
        , Lesson "UNIVESP" "Aula 18 - Visão geral de teste de software" "https://www.youtube.com/watch?v=rYBiuN02hls" 20
        , Lesson "UNIVESP" "Aula 19 - Caracterização de teste de software" "https://www.youtube.com/watch?v=KzVyzmpRBBM" 23
        , Lesson "UNIVESP" "Aula 20 - Níveis de teste e Desenvolvimento dirigido a testes" "https://www.youtube.com/watch?v=3NjdV_-UTWo" 15
        , Lesson "UNIVESP" "Aula 21 - Visão geral de reúso de software" "https://www.youtube.com/watch?v=vSXV5egMeU8" 18
        , Lesson "UNIVESP" "Aula 22 - Linha de produto de software, COTS" "https://www.youtube.com/watch?v=hv0IHmQ1CzU" 17
        , Lesson "UNIVESP" "Aula 23 - Desenvolvimento baseado em componentes" "https://www.youtube.com/watch?v=_lBEYvZMJfI" 20
        ]
      )
    , ( "sistemas-operacionais"
      , [ Lesson "UNIVESP" "Aula 01 - Conceito de SO e Histórico" "https://www.youtube.com/watch?v=CCHZ_06DoEA" 25
        , Lesson "UNIVESP" "Aula 02 - Tipos e Estruturas de SO" "https://www.youtube.com/watch?v=_J4CVHgXQ1c" 26
        , Lesson "UNIVESP" "Aula 03 - Chamada de Sistema e Interrupção" "https://www.youtube.com/watch?v=IE9EVxy8Ups" 23
        , Lesson "UNIVESP" "Aula 04 - Processos" "https://www.youtube.com/watch?v=Yb0rViAwVQ0" 24
        , Lesson "UNIVESP" "Aula 05 - Processos e Escalonamento" "https://www.youtube.com/watch?v=mVz3s_03GkA" 23
        , Lesson "UNIVESP" "Aula 06 - Escalonamento de Processo" "https://www.youtube.com/watch?v=MWbPgxOCrFk" 26
        , Lesson "UNIVESP" "Aula 07 - Threads" "https://www.youtube.com/watch?v=Tbwu55Iov5s" 24
        , Lesson "UNIVESP" "Aula 08 - Comunicação entre Processos" "https://www.youtube.com/watch?v=uPMaNFlBXzI" 22
        , Lesson "UNIVESP" "Aula 09 - Soluções de Espera Ocupada" "https://www.youtube.com/watch?v=6wFCoa7x9BY" 22
        , Lesson "UNIVESP" "Aula 10 - Soluções de Dormir e Acordar" "https://www.youtube.com/watch?v=LZM-9A8jWeg" 24
        , Lesson "UNIVESP" "Aula 11 - Semáforos e Monitores" "https://www.youtube.com/watch?v=JaXr15a5cPA" 26
        , Lesson "UNIVESP" "Aula 12 - Passagem de Mensagem" "https://www.youtube.com/watch?v=zhBJEtT9SCE" 27
        , Lesson "UNIVESP" "Aula 13 - Problemas com Comunicação de Processos" "https://www.youtube.com/watch?v=Bh3erX2Lfzk" 24
        , Lesson "UNIVESP" "Aula 14 - Deadlocks (Introdução)" "https://www.youtube.com/watch?v=V8969_UJA8U" 21
        , Lesson "UNIVESP" "Aula 15 - Tratamento de Deadlocks I" "https://www.youtube.com/watch?v=o9wbX9vAlfA" 23
        , Lesson "UNIVESP" "Aula 16 - Tratamento de Deadlocks II" "https://www.youtube.com/watch?v=nsAVa0cMgAc" 25
        , Lesson "UNIVESP" "Aula 17 - Introdução ao Gerenciamento de Memória" "https://www.youtube.com/watch?v=Q8ZqjEafmNc" 26
        , Lesson "UNIVESP" "Aula 18 - Técnicas de Memória Virtual" "https://www.youtube.com/watch?v=QjieJPckuDI" 25
        , Lesson "UNIVESP" "Aula 19 - Paginação" "https://www.youtube.com/watch?v=4EaBN98dk40" 22
        , Lesson "UNIVESP" "Aula 20 - Algoritmos de Substituição de Páginas" "https://www.youtube.com/watch?v=j6RMVMUxYmc" 19
        , Lesson "UNIVESP" "Aula 21 - Introdução à E/S" "https://www.youtube.com/watch?v=E0HHKJPIwmg" 27
        , Lesson "UNIVESP" "Aula 22 - Técnicas de E/S I" "https://www.youtube.com/watch?v=z-LNdajnk3E" 26
        , Lesson "UNIVESP" "Aula 23 - Técnicas de E/S II" "https://www.youtube.com/watch?v=emkHtHpz6HQ" 26
        , Lesson "UNIVESP" "Aula 24 - Hardware do disco e clocks" "https://www.youtube.com/watch?v=jq-1WHsvd6I" 28
        , Lesson "UNIVESP" "Aula 25 - Introdução ao sistema de arquivos" "https://www.youtube.com/watch?v=PKox6AlVTT8" 23
        , Lesson "UNIVESP" "Aula 26 - Arquivos e diretórios" "https://www.youtube.com/watch?v=iO_zTC2f0kA" 24
        , Lesson "UNIVESP" "Aula 27 - Implementação do sistema de arquivos I" "https://www.youtube.com/watch?v=Jz7pt74tVuQ" 25
        , Lesson "UNIVESP" "Aula 28 - Implementação do sistema de arquivos II" "https://www.youtube.com/watch?v=pXuk4Lot-TE" 26
        ]
      )
    , ( "redes"
      , [ Lesson "UNIVESP" "Aula 01 - Introdução às Redes de Computadores" "https://www.youtube.com/watch?v=1csTmCZj-io" 26
        , Lesson "UNIVESP" "Aula 02 - Protocolos e Camadas" "https://www.youtube.com/watch?v=6-RzPthCSns" 27
        , Lesson "UNIVESP" "Aula 03 - Camada da Aplicação" "https://www.youtube.com/watch?v=dngOrvAD0gY" 27
        , Lesson "UNIVESP" "Aula 04 - Protocolos da Camada de Aplicação" "https://www.youtube.com/watch?v=0x4nEYyFjV8" 26
        , Lesson "UNIVESP" "Aula 05 - Camada de Transporte" "https://www.youtube.com/watch?v=yMyKt68c_1E" 23
        , Lesson "UNIVESP" "Aula 06 - Protocolo confiável e não confiável: TCP e o UDP" "https://www.youtube.com/watch?v=3MvynTbLPIw" 24
        , Lesson "UNIVESP" "Aula 07 - Controle de Fluxo no TCP" "https://www.youtube.com/watch?v=SMLSB28RJ1c" 22
        , Lesson "UNIVESP" "Aula 08 - Controle de Congestionamento no TCP" "https://www.youtube.com/watch?v=O7npnZXvTKw" 23
        , Lesson "UNIVESP" "Aula 09 - Camada de Rede: Princípios" "https://www.youtube.com/watch?v=GuIxQmw75a4" 30
        , Lesson "UNIVESP" "Aula 10 - Camada de Rede na Internet" "https://www.youtube.com/watch?v=yKxGZoYMxAo" 27
        , Lesson "UNIVESP" "Aula 11 - Protocolos de Roteamento" "https://www.youtube.com/watch?v=hZF0Xco3144" 24
        , Lesson "UNIVESP" "Aula 12 - Protocolos de Roteamento na Internet" "https://www.youtube.com/watch?v=Bb9U_e1Al7A" 27
        , Lesson "UNIVESP" "Aula 13 - Camada de Enlace" "https://www.youtube.com/watch?v=zp9mQbGvndw" 20
        , Lesson "UNIVESP" "Aula 14 - Camada de Enlace na Internet" "https://www.youtube.com/watch?v=l93e4P4d9mk" 29
        ]
      )
    , ( "automatos-computabilidade"
      , [ Lesson "Felipe Louza (UFU)" "Aula 1.1 - Introdução à Teoria da Computação" "https://www.youtube.com/watch?v=fM3YNiEoQds" 9
        , Lesson "Felipe Louza (UFU)" "Aula 1.2 - Autômatos, Computabilidade e Complexidade" "https://www.youtube.com/watch?v=WeRREvG6UfE" 7
        , Lesson "Felipe Louza (UFU)" "Aula 1.3 - Alfabetos, Palavras e Linguagens" "https://www.youtube.com/watch?v=vPsn8FYmTKA" 13
        , Lesson "Felipe Louza (UFU)" "Aula 2.1 - Autômatos Finitos Determinísticos (AFDs)" "https://www.youtube.com/watch?v=0jC59NBgyxU" 8
        , Lesson "Felipe Louza (UFU)" "Aula 2.2 - Definição formal de um AFD" "https://www.youtube.com/watch?v=X54H61tIATw" 8
        , Lesson "Felipe Louza (UFU)" "Aula 2.3 - Exemplos de Autômatos Finitos Determinísticos" "https://www.youtube.com/watch?v=rWwajoDjPa0" 20
        , Lesson "Felipe Louza (UFU)" "Aula 2.6 - Introdução aos Autômatos Finitos Não-determinísticos (AFNs)" "https://www.youtube.com/watch?v=69pu-0Nr6RE" 15
        , Lesson "Felipe Louza (UFU)" "Aula 2.7 - Definição formal de um AFN" "https://www.youtube.com/watch?v=2lok-m5ogKc" 8
        , Lesson "Felipe Louza (UFU)" "Aula 2.8 - Convertendo AFNs para AFDs" "https://www.youtube.com/watch?v=koC9UzULrtg" 29
        , Lesson "Felipe Louza (UFU)" "Aula 3.1 - Autômatos Finitos com Movimentos Vazios (AFNe)" "https://www.youtube.com/watch?v=dDKpUkovwEU" 6
        , Lesson "Felipe Louza (UFU)" "Aula 3.4 - Expressões Regulares (ERs)" "https://www.youtube.com/watch?v=XLgXzfCE88Q" 11
        , Lesson "Felipe Louza (UFU)" "Aula 3.6 - Convertendo ER para AFNe" "https://www.youtube.com/watch?v=b3_ahe49pas" 14
        , Lesson "Felipe Louza (UFU)" "Aula 4.1 - Limitações dos AFs" "https://www.youtube.com/watch?v=n0ZCdLZsSHs" 13
        , Lesson "Felipe Louza (UFU)" "Aula 4.2 - Lema do Bombeamento para Linguagens Regulares" "https://www.youtube.com/watch?v=DesSk8lDFQs" 23
        , Lesson "Felipe Louza (UFU)" "Aula 4.4 - Lema do Bombeamento (Exemplo 1)" "https://www.youtube.com/watch?v=B78qlHymW-0" 15
        , Lesson "Felipe Louza (UFU)" "Aula 4.6 - Operações Regulares" "https://www.youtube.com/watch?v=wlRFlqgTWKs" 21
        , Lesson "Felipe Louza (UFU)" "Aula 5.1 - Gramáticas e Linguagens" "https://www.youtube.com/watch?v=CMVkufkjSko" 8
        , Lesson "Felipe Louza (UFU)" "Aula 5.2 - Definição formal de uma Gramática" "https://www.youtube.com/watch?v=NvL3qRQLMVI" 16
        , Lesson "Felipe Louza (UFU)" "Aula 5.4 - Hierarquia de Chomsky" "https://www.youtube.com/watch?v=ATq4ut2bO9Y" 8
        , Lesson "Felipe Louza (UFU)" "Aula 5.5 - Gramáticas Lineares" "https://www.youtube.com/watch?v=rUcpMRQar_c" 22
        , Lesson "Felipe Louza (UFU)" "Aula 6.1 - Gramáticas Livres de Contexto (GLC)" "https://www.youtube.com/watch?v=_KKTzrwsgxk" 14
        , Lesson "Felipe Louza (UFU)" "Aula 6.2 - Linguagens Livres de Contexto (LLC)" "https://www.youtube.com/watch?v=F31f2D6HlTE" 15
        , Lesson "Felipe Louza (UFU)" "Aula 6.4 - Árvore de Derivação (ou árvore sintática)" "https://www.youtube.com/watch?v=5y03GaQpiAg" 14
        , Lesson "Felipe Louza (UFU)" "Aula 6.5 - Ambiguidade em GLCs" "https://www.youtube.com/watch?v=gM6_X-zedyQ" 16
        , Lesson "Felipe Louza (UFU)" "Aula 7.1 - Introdução aos Autômatos de Pilha (AP)" "https://www.youtube.com/watch?v=Y6A-Q15ge6Q" 20
        , Lesson "Felipe Louza (UFU)" "Aula 7.2 - Autômato de Pilha (Exemplo a^nb^n)" "https://www.youtube.com/watch?v=wkpK4oxElsg" 16
        , Lesson "Felipe Louza (UFU)" "Aula 7.3 - Definição formal de um Autômato de Pilha" "https://www.youtube.com/watch?v=O8YFw0PfiSQ" 14
        , Lesson "Felipe Louza (UFU)" "Aula 7.6 - Aceitação por Estado Final e por Pilha Vazia" "https://www.youtube.com/watch?v=IgL-1oPX2Mw" 6
        , Lesson "Felipe Louza (UFU)" "Aula 8.2 - Convertendo uma GLC para um AP" "https://www.youtube.com/watch?v=wjSwFbGnmHM" 11
        , Lesson "Felipe Louza (UFU)" "Aula 8.6 - Lema do Bombeamento para as LLCs" "https://www.youtube.com/watch?v=dgY9dufVUgM" 18
        , Lesson "Felipe Louza (UFU)" "Aula 9.1 - Máquinas de Turing" "https://www.youtube.com/watch?v=jaygKjE4dZc" 10
        , Lesson "Felipe Louza (UFU)" "Aula 9.2 - Exemplo de Máquina de Turing (descrição de alto nível)" "https://www.youtube.com/watch?v=6a1mUjBYbiU" 13
        , Lesson "Felipe Louza (UFU)" "Aula 9.3 - Formalização da Máquina de Turing" "https://www.youtube.com/watch?v=2pk1esl1G2I" 10
        , Lesson "Felipe Louza (UFU)" "Aula 9.6 - Linguagem Recursivamente Enumerável (Turing-reconhecível)" "https://www.youtube.com/watch?v=fZLvEDODwOw" 9
        , Lesson "Felipe Louza (UFU)" "Aula 10.2 - Máquinas de Turing multifita" "https://www.youtube.com/watch?v=knKY-a7EbzQ" 16
        , Lesson "Felipe Louza (UFU)" "Aula 10.3 - Máquinas de Turing não-determinísticas" "https://www.youtube.com/watch?v=-6zyI9WNM70" 16
        , Lesson "Felipe Louza (UFU)" "Aula 10.6 - A tese de Church-Turing" "https://www.youtube.com/watch?v=3KzeEazHeF4" 11
        , Lesson "Felipe Louza (UFU)" "Aula 11.1 - Decidibilidade e o Método da Diagonalização de Cantor" "https://www.youtube.com/watch?v=Xj5On32iNl0" 16
        , Lesson "Felipe Louza (UFU)" "Aula 11.3 - O problema da aceitação para MTs e a Máquina de Turing Universal" "https://www.youtube.com/watch?v=i2PA-vQLL58" 19
        , Lesson "Felipe Louza (UFU)" "Aula 11.4 - Redutibilidade e o Problema da Parada" "https://www.youtube.com/watch?v=i4oJe0PAVxk" 9
        , Lesson "Felipe Louza (UFU)" "Aula 12.1 - Teoria de Complexidade" "https://www.youtube.com/watch?v=LtPQgRxgyE4" 26
        , Lesson "Felipe Louza (UFU)" "Aula 12.2 - A Classe P" "https://www.youtube.com/watch?v=FjjTnXOyY_E" 12
        , Lesson "Felipe Louza (UFU)" "Aula 12.3 - A classe NP" "https://www.youtube.com/watch?v=6s2uDRyh7bM" 11
        , Lesson "Felipe Louza (UFU)" "Aula 12.4 - A questão P versus NP" "https://www.youtube.com/watch?v=3dYYaRDCQYw" 6
        , Lesson "Felipe Louza (UFU)" "Aula 12.5 - NP-completude e o problema da satisfabilidade (SAT)" "https://www.youtube.com/watch?v=lG6dcDy66gM" 18
        ]
      )
    , ( "servicos-web"
      , [ Lesson "Lucas Souza Dev" "Aula 00 - Apresentação do curso, tecnologias usadas e muito mais" "https://www.youtube.com/watch?v=SVepTuBK4V0" 21
        , Lesson "Lucas Souza Dev" "Aula 01 - Apresentando projeto em NodeJS funcionando" "https://www.youtube.com/watch?v=DiwCBNiSLrk" 19
        , Lesson "Lucas Souza Dev" "Aula 02 - Setup inicial do projeto em NodeJS com Typescript" "https://www.youtube.com/watch?v=LtFGFhzh11s" 26
        , Lesson "Lucas Souza Dev" "Aula 03 - Setup inicial do ESLINT no Node JS com Typescript" "https://www.youtube.com/watch?v=IplYklyQPAo" 18
        , Lesson "Lucas Souza Dev" "Aula 04 - Métodos HTTP e ferramentas para testar API Rest" "https://www.youtube.com/watch?v=vznHPfLma6U" 22
        , Lesson "Lucas Souza Dev" "Aula 05 - Endpoints e status codes" "https://www.youtube.com/watch?v=ZGzyIN474vI" 28
        , Lesson "Lucas Souza Dev" "Aula 06 - Variáveis ambiente e build" "https://www.youtube.com/watch?v=W4SlAHajAeA" 24
        , Lesson "Lucas Souza Dev" "Aula 07 - Estrutura de pastas no NodeJS e Typescript" "https://www.youtube.com/watch?v=0NCnwiXCks4" 22
        , Lesson "Lucas Souza Dev" "Aula 08 - Criando controller, tipando entrada de dados e melhoria no ESLINT" "https://www.youtube.com/watch?v=xyjvNhoyVkI" 30
        , Lesson "Lucas Souza Dev" "Aula 09 - Validação do body, query, params e headers com YUP e express" "https://www.youtube.com/watch?v=W-k7h_Ypk6o" 27
        , Lesson "Lucas Souza Dev" "Aula 10 - Tradução do Yup e validação de múltiplos erros" "https://www.youtube.com/watch?v=BpdwZNIyt4o" 22
        , Lesson "Lucas Souza Dev" "Aula 11 - Middleware de validação com Yup" "https://www.youtube.com/watch?v=0qLDbXV7Y1w" 22
        , Lesson "Lucas Souza Dev" "Aula 12 - Melhorando a construção das validações" "https://www.youtube.com/watch?v=dC3ID_Zu2nI" 56
        , Lesson "Lucas Souza Dev" "Aula 13 - Criando o método de GetAll" "https://www.youtube.com/watch?v=QAXwzIfW6Rk" 19
        , Lesson "Lucas Souza Dev" "Aula 14 - Finalizando controller de cidades" "https://www.youtube.com/watch?v=Hkt_5QGnMw0" 22
        , Lesson "Lucas Souza Dev" "Aula 15 - Setup completo do Jest com NodeJS e Typescript" "https://www.youtube.com/watch?v=G6Lo8wk4Y5w" 23
        , Lesson "Lucas Souza Dev" "Aula 16 - Criando primeiro teste para cidades" "https://www.youtube.com/watch?v=rNhK8hZncGw" 33
        , Lesson "Lucas Souza Dev" "Aula 17 - Adicionando todos os testes para controller de cidades" "https://www.youtube.com/watch?v=fsAR3dPBOg0" 20
        , Lesson "Lucas Souza Dev" "Aula 18 - Deploy do NODEJS no HEROKU" "https://www.youtube.com/watch?v=nR1h_G0HzOk" 38
        , Lesson "Lucas Souza Dev" "Aula 19 - Configuração inicial do Knex" "https://www.youtube.com/watch?v=5O76dkLXR14" 43
        , Lesson "Lucas Souza Dev" "Aula 20 - Como criar MIGRATIONS com KNEX, NODE e TYPESCRIPT" "https://www.youtube.com/watch?v=STy5rhev-6U" 32
        , Lesson "Lucas Souza Dev" "Aula 21 - Como criar um model de cidades no NodeJS e Typescript" "https://www.youtube.com/watch?v=7_14b9ABFDk" 15
        , Lesson "Lucas Souza Dev" "Aula 22 - Criando provider para cidade" "https://www.youtube.com/watch?v=m3O3VF_VVpw" 29
        , Lesson "Lucas Souza Dev" "Aula 23 - Knex em memória para jest" "https://www.youtube.com/watch?v=-BM826QDIXE" 10
        , Lesson "Lucas Souza Dev" "Aula 24 - Finalizando provider de cidade" "https://www.youtube.com/watch?v=9eothz8c9N8" 26
        , Lesson "Lucas Souza Dev" "Aula 25 - Refatorando a controller de cidade" "https://www.youtube.com/watch?v=YQvsI9xJEO8" 20
        , Lesson "Lucas Souza Dev" "Aula 26 - Bugs em produção? Como resolvemos" "https://www.youtube.com/watch?v=lPsQc5ZioZc" 21
        , Lesson "Lucas Souza Dev" "Aula 27 - Adicionar seed para cidades" "https://www.youtube.com/watch?v=zR8KkhfROqk" 23
        , Lesson "Lucas Souza Dev" "Aula 28 - Adicionar model e migration de pessoas" "https://www.youtube.com/watch?v=EGx-WQ_n6jU" 24
        , Lesson "Lucas Souza Dev" "Aula 29 - Criando provider de pessoas" "https://www.youtube.com/watch?v=E5D9f-3WSxo" 24
        , Lesson "Lucas Souza Dev" "Aula 30 - Criando controller de pessoas" "https://www.youtube.com/watch?v=zO-O7V2RFYQ" 23
        , Lesson "Lucas Souza Dev" "Aula 31 - Criando testes de pessoas" "https://www.youtube.com/watch?v=C62gHKtBNsM" 33
        , Lesson "Lucas Souza Dev" "Aula 32 - Criando controle de usuário no NodeJS e Typescript" "https://www.youtube.com/watch?v=M-V5Ht-GeFo" 20
        , Lesson "Lucas Souza Dev" "Aula 33 - Criando providers para usuários" "https://www.youtube.com/watch?v=-nP9rclMUxM" 12
        , Lesson "Lucas Souza Dev" "Aula 34 - Criando providers para usuários" "https://www.youtube.com/watch?v=1DzA0_HVIlg" 36
        , Lesson "Lucas Souza Dev" "Aula 35 - Criando testes para usuários e controle de usuários" "https://www.youtube.com/watch?v=ZyklT3szO2U" 17
        , Lesson "Lucas Souza Dev" "Aula 36 - Como criptografar senhas" "https://www.youtube.com/watch?v=rTGgrRqfjN4" 31
        , Lesson "Lucas Souza Dev" "Aula 37 - Adicionar autenticação em rotas com express" "https://www.youtube.com/watch?v=Hyua4gGlaKk" 26
        , Lesson "Lucas Souza Dev" "Aula 38 - Como gerar JWT válido em NodeJS" "https://www.youtube.com/watch?v=JDUhym0iEkY" 45
        , Lesson "Lucas Souza Dev" "Aula 39 - Adicionando autenticação nos testes" "https://www.youtube.com/watch?v=-dQjGp553qw" 19
        , Lesson "Lucas Souza Dev" "Aula 40 - Redeploy para produção" "https://www.youtube.com/watch?v=BHkcXQti8TI" 10
        , Lesson "Lucas Souza Dev" "Aula 41 - PostgreSQL em produção" "https://www.youtube.com/watch?v=drRnlp3sKBw" 43
        , Lesson "Lucas Souza Dev" "Aula 42 - Configurando o CORS" "https://www.youtube.com/watch?v=tGMJCnv8hls" 16
        , Lesson "Lucas Souza Dev" "Aula 43 - Conectando com o frontend" "https://www.youtube.com/watch?v=avfnIOtV5tA" 30
        , Lesson "Lucas Souza Dev" "Aula 44 - Dicas extras, recomendações e no mais, foi um prazer" "https://www.youtube.com/watch?v=cbmy2eFd3W4" 16
        ]
      )
    , ( "interacao-humano-computador"
      , [ Lesson "UNIVESP" "Fundamentos de IHC" "https://www.youtube.com/watch?v=cMdbD7PKCqc" 17
        , Lesson "UNIVESP" "Histórico de IHC" "https://www.youtube.com/watch?v=FQymNVFnx6w" 16
        , Lesson "UNIVESP" "Exemplos bons e ruins" "https://www.youtube.com/watch?v=OdhH0jW-_VI" 17
        , Lesson "UNIVESP" "Fatores humanos para IHC - Parte 1" "https://www.youtube.com/watch?v=TjHbnkA7_oA" 32
        , Lesson "UNIVESP" "Fatores humanos para IHC - Parte 2" "https://www.youtube.com/watch?v=uFp2hkiFA-E" 25
        , Lesson "UNIVESP" "Uso de Informações de usuários" "https://www.youtube.com/watch?v=EHm_C-zZo_M" 19
        , Lesson "UNIVESP" "Processos e Modelos de Design de Sistemas Interativos" "https://www.youtube.com/watch?v=Rzlx9WQ98c8" 24
        , Lesson "UNIVESP" "Design Centrado no Humano: Concepção e Prototipação" "https://www.youtube.com/watch?v=Go7-wtGCFbE" 18
        , Lesson "UNIVESP" "Prototipagem em Design de Sistemas Interativos" "https://www.youtube.com/watch?v=MBIm1UNFVwc" 34
        , Lesson "UNIVESP" "Qualidade e desenvolvimento de sistemas interativos" "https://www.youtube.com/watch?v=no5v7odffic" 18
        , Lesson "UNIVESP" "Acessibilidade" "https://www.youtube.com/watch?v=dYym2_dPgUg" 15
        , Lesson "UNIVESP" "Aceitabilidade e Usabilidade" "https://www.youtube.com/watch?v=3VDx5UBQoQA" 20
        , Lesson "UNIVESP" "Modelos e paradigmas de design" "https://www.youtube.com/watch?v=CtsXslWEyB0" 19
        , Lesson "UNIVESP" "Regras de design" "https://www.youtube.com/watch?v=n06vdWNHWgI" 23
        , Lesson "UNIVESP" "Regras de Design para aplicativo móvel" "https://www.youtube.com/watch?v=sJ7CFmcc9m0" 20
        , Lesson "UNIVESP" "Aplicações web e aplicações ricas para a internet" "https://www.youtube.com/watch?v=yc_xPsViBYE" 28
        , Lesson "UNIVESP" "Projetando a interação de aplicações ricas para a internet" "https://www.youtube.com/watch?v=ni3GBruiI1U" 29
        , Lesson "UNIVESP" "Aplicações web e aplicações ricas para a internet - Demonstração" "https://www.youtube.com/watch?v=eOq8OYPreps" 16
        , Lesson "UNIVESP" "Avaliação em IHC" "https://www.youtube.com/watch?v=06zOoBS3HLY" 22
        , Lesson "UNIVESP" "Avaliação Heurística" "https://www.youtube.com/watch?v=I2qzdRpBEc4" 24
        , Lesson "UNIVESP" "Teste de usabilidade" "https://www.youtube.com/watch?v=Gx7bmh6OIE4" 24
        ]
      )
    , ( "paradigmas-de-programacao"
      , [ Lesson "João Paulo Leite" "Aula 1 - Introdução aos Paradigmas de Programação - Parte 1" "https://www.youtube.com/watch?v=LsOZixsZ0ZM" 39
        , Lesson "João Paulo Leite" "Aula 2 - Introdução aos Paradigmas de Programação - Parte 2" "https://www.youtube.com/watch?v=3HCZCP-HY1c" 46
        , Lesson "João Paulo Leite" "Aula 3 - Programação Imperativa" "https://www.youtube.com/watch?v=gRYNq5E8g5E" 38
        , Lesson "João Paulo Leite" "Aula 4 - Python - Parte 1" "https://www.youtube.com/watch?v=l4OzEX6vNdA" 53
        , Lesson "João Paulo Leite" "Aula 5 - Programação Orientada a Objetos" "https://www.youtube.com/watch?v=sCOkwTdM1Wk" 48
        , Lesson "João Paulo Leite" "Aula 6 - Python - Parte 2" "https://www.youtube.com/watch?v=BxsiWwbzbnY" 52
        , Lesson "João Paulo Leite" "Aula 7 - Programação Funcional - Parte 1" "https://www.youtube.com/watch?v=uoDKPw9MV0c" 49
        , Lesson "João Paulo Leite" "Aula 8 - Programação Funcional - Parte 2" "https://www.youtube.com/watch?v=UaGUfG2UHnY" 51
        , Lesson "João Paulo Leite" "Aula 9 - Programação Lógica" "https://www.youtube.com/watch?v=l-sgCBjuuxI" 8
        , Lesson "João Paulo Leite" "Aula 10 - Programação Orientada a Eventos" "https://www.youtube.com/watch?v=hkVF-t50oi0" 32
        ]
      )
    , ( "compiladores"
      , [ Lesson "Wilson Castello" "Aula 1 - Introdução à Compilação" "https://www.youtube.com/watch?v=D60k4gxc9oI" 19
        , Lesson "Wilson Castello" "Aula 2 - Etapas do Compilador" "https://www.youtube.com/watch?v=IJIhExim8JQ" 19
        , Lesson "Wilson Castello" "Aula 3 - Introdução à Análise Léxica" "https://www.youtube.com/watch?v=QMCNsBCgvWw" 29
        , Lesson "Wilson Castello" "Aula 4 - Lista de Tokens e Tabela de Símbolos" "https://www.youtube.com/watch?v=jQBQDhnT4XM" 14
        , Lesson "Wilson Castello" "Aula 5 - Especificação de Tokens - Parte 1" "https://www.youtube.com/watch?v=ljTZprGdkVo" 11
        , Lesson "Wilson Castello" "Aula 5 - Especificação de Tokens - Parte 2" "https://www.youtube.com/watch?v=u6MenCD2P0Y" 11
        , Lesson "Wilson Castello" "Aula 6 - Reconhecimento de Tokens e Implementação de Analisadores Léxicos" "https://www.youtube.com/watch?v=wePpRg2B86Y" 32
        , Lesson "Wilson Castello" "Aula 7 - Introdução à Análise Sintática" "https://www.youtube.com/watch?v=PUHu9hX3o0g" 13
        , Lesson "Wilson Castello" "Aula 8 - Gramáticas Livres de Contexto" "https://www.youtube.com/watch?v=xY6woD0pk2E" 20
        , Lesson "Wilson Castello" "Aula 9 - Classes de Gramáticas Livres de Contexto" "https://www.youtube.com/watch?v=87aWmBC9cww" 26
        , Lesson "Wilson Castello" "Aula 10 - Análise Sintática Descendente" "https://www.youtube.com/watch?v=pYb6lIO4p8o" 22
        , Lesson "Wilson Castello" "Aula 11 - Exemplos de Análise Preditiva com Erro" "https://www.youtube.com/watch?v=iTILle-nMzY" 12
        , Lesson "Wilson Castello" "Aula 12 - First, Follow e Tabela de Análise" "https://www.youtube.com/watch?v=9y95etb7_e0" 24
        , Lesson "Wilson Castello" "Aula 13 - Análise Sintática Ascendente" "https://www.youtube.com/watch?v=U5TlpXnwCgA" 18
        , Lesson "Wilson Castello" "Aula 13 - Análise Ascendente - Exemplo 1" "https://www.youtube.com/watch?v=ZPRQS9-DVLM" 7
        , Lesson "Wilson Castello" "Aula 13 - Análise Ascendente - Exemplo 2 - Parte 1" "https://www.youtube.com/watch?v=4AvPjsVXGdc" 12
        , Lesson "Wilson Castello" "Aula 13 - Análise Ascendente - Exemplo 2 - Parte 2" "https://www.youtube.com/watch?v=gXiElYuCeAM" 13
        , Lesson "Wilson Castello" "Aula 14 - Análise Sintática Ascendente LR e SLR" "https://www.youtube.com/watch?v=z_28lcS2RWw" 17
        , Lesson "Wilson Castello" "Aula 15 - Exemplo de Análise SLR com Erro" "https://www.youtube.com/watch?v=o2W9pHO_9FI" 9
        , Lesson "Wilson Castello" "Aula 16 - Tradução Dirigida pela Sintaxe - Introdução" "https://www.youtube.com/watch?v=XbqDehOADZ8" 22
        , Lesson "Wilson Castello" "Aula 16 - Tradução Dirigida pela Sintaxe - Exemplos 1 e 2" "https://www.youtube.com/watch?v=yE6I_5B1u18" 18
        , Lesson "Wilson Castello" "Aula 17 - Atributos e Tipos de SDD e SDT" "https://www.youtube.com/watch?v=KJYAQ5ie8rI" 11
        , Lesson "Wilson Castello" "Aula 18 - Análise Semântica" "https://www.youtube.com/watch?v=V1ywblw97Do" 19
        , Lesson "Wilson Castello" "Aula 19 - Geração de Código Intermediário" "https://www.youtube.com/watch?v=gtpkCNBZfZk" 42
        , Lesson "Wilson Castello" "Aula 19 - Geração de Código Intermediário - Exemplo Parte 1" "https://www.youtube.com/watch?v=l78ytODoI8Y" 25
        , Lesson "Wilson Castello" "Aula 19 - Geração de Código Intermediário - Exemplo Parte 2" "https://www.youtube.com/watch?v=ll634qbCwpo" 25
        , Lesson "Wilson Castello" "Aula 19 - Geração de Código Intermediário - Exemplo Parte 3" "https://www.youtube.com/watch?v=9FNCafxiHrI" 29
        , Lesson "Wilson Castello" "Aula 20 - Otimização de Código" "https://www.youtube.com/watch?v=0jX0Ahojo1Y" 44
        , Lesson "Wilson Castello" "Aula 21 - Ambientes em Tempo de Execução" "https://www.youtube.com/watch?v=VBwc28pd4Z0" 56
        , Lesson "Wilson Castello" "Aula 22 - Geração de Código" "https://www.youtube.com/watch?v=TSzoELWXUns" 41
        ]
      )
    , ( "seguranca"
      , [ Lesson "UNIVESP" "Apresentação" "https://www.youtube.com/watch?v=cVb-3WnZo0k" 3
        , Lesson "UNIVESP" "Introdução" "https://www.youtube.com/watch?v=y8bdRXbXE00" 22
        , Lesson "UNIVESP" "Visões da Segurança" "https://www.youtube.com/watch?v=S8AnhPzkqgQ" 21
        , Lesson "UNIVESP" "O que é criptografia?" "https://www.youtube.com/watch?v=hKlNCWDUaZ0" 21
        , Lesson "UNIVESP" "Cifras simétricas" "https://www.youtube.com/watch?v=dM77yjDLGzk" 21
        , Lesson "UNIVESP" "Códigos de autenticação de mensagens e funções Hash" "https://www.youtube.com/watch?v=3WDK9HGUr7s" 22
        , Lesson "UNIVESP" "Criptografia Assimétrica" "https://www.youtube.com/watch?v=cArwsknvFgM" 17
        , Lesson "UNIVESP" "Certificados e Assinaturas Digitais" "https://www.youtube.com/watch?v=HmacIyU6Wmg" 21
        , Lesson "UNIVESP" "Mecanismos de Autenticação" "https://www.youtube.com/watch?v=oflB6OqccbY" 22
        , Lesson "UNIVESP" "Softwares Maliciosos" "https://www.youtube.com/watch?v=SdxQ3txtHnQ" 21
        , Lesson "UNIVESP" "Firewalls" "https://www.youtube.com/watch?v=TbjhWIhLQDU" 20
        , Lesson "UNIVESP" "IDS e Honeypot" "https://www.youtube.com/watch?v=U6O5nuWkIkk" 16
        , Lesson "UNIVESP" "Segurança em Nuvem" "https://www.youtube.com/watch?v=3sVoaU03ANI" 23
        , Lesson "UNIVESP" "Segurança em IoT" "https://www.youtube.com/watch?v=8oFcjJi7mp8" 19
        ]
      )
    , ( "inteligencia-artificial"
      , [ Lesson "AlgoritmoZ" "Aula 1 - Introdução" "https://www.youtube.com/watch?v=ucoFLlasfIo" 10
        , Lesson "AlgoritmoZ" "Aula 2 - Agentes e Racionalidade" "https://www.youtube.com/watch?v=z173gTz8GWI" 7
        , Lesson "AlgoritmoZ" "Aula 3 - Ambiente de Tarefas e PEAS" "https://www.youtube.com/watch?v=VTvwxylnOPo" 10
        , Lesson "AlgoritmoZ" "Aula 4 - Propriedades de Ambientes de Tarefa" "https://www.youtube.com/watch?v=Ia4vG61TDOI" 11
        , Lesson "AlgoritmoZ" "Aula 5 - Tipos Básicos de Agentes" "https://www.youtube.com/watch?v=HLiUGes6_gw" 12
        , Lesson "AlgoritmoZ" "Aula 6 - Agentes de Resolução de Problemas" "https://www.youtube.com/watch?v=v_BsEpQ46do" 16
        , Lesson "AlgoritmoZ" "Aula 7 - Introdução à Busca Sem Informação" "https://www.youtube.com/watch?v=flvL6LS1wK0" 6
        , Lesson "AlgoritmoZ" "Aula 8 - Busca em Extensão" "https://www.youtube.com/watch?v=t6H3Djp2c2k" 8
        , Lesson "AlgoritmoZ" "Aula 9 - Busca em Profundidade" "https://www.youtube.com/watch?v=zbwWd_gfRiE" 9
        , Lesson "AlgoritmoZ" "Aula 10 - Busca em Profundidade Limitada" "https://www.youtube.com/watch?v=UItr20UWd48" 3
        , Lesson "AlgoritmoZ" "Aula 11 - Busca de Aprofundamento Iterativo" "https://www.youtube.com/watch?v=AkdCKN2YAPU" 8
        , Lesson "AlgoritmoZ" "Aula 12 - Busca de Custo Uniforme" "https://www.youtube.com/watch?v=KgHq64w0jVI" 12
        , Lesson "AlgoritmoZ" "Aula 13 - Introdução à Busca Com Informação" "https://www.youtube.com/watch?v=yq8Itg-dFhU" 4
        , Lesson "AlgoritmoZ" "Aula 14 - Busca Gulosa pela Melhor Escolha" "https://www.youtube.com/watch?v=BYKgG_5-aJ0" 8
        , Lesson "AlgoritmoZ" "Aula 15 - Busca A*" "https://www.youtube.com/watch?v=Wg-8mG6q9gE" 10
        , Lesson "AlgoritmoZ" "Aula 16 - Busca de Subida de Encosta" "https://www.youtube.com/watch?v=esimOd-lKN4" 8
        , Lesson "AlgoritmoZ" "Aula 17 - Busca de Têmpera Simulada" "https://www.youtube.com/watch?v=ieILSPm1MSo" 6
        , Lesson "AlgoritmoZ" "Aula 18 - Busca Competitiva" "https://www.youtube.com/watch?v=_zvWrOaxC8Q" 9
        , Lesson "AlgoritmoZ" "Aula 19 - Minimax, Poda Alfa-Beta e Decisões Imperfeitas" "https://www.youtube.com/watch?v=s4bMDrH_zKU" 24
        , Lesson "AlgoritmoZ" "Prática - Jogo da Velha com Minimax em Python" "https://www.youtube.com/watch?v=yki9DpPCXCQ" 10
        , Lesson "AlgoritmoZ" "Aula 20 - Introdução a Agentes Lógicos" "https://www.youtube.com/watch?v=4RJGzTrGj80" 3
        , Lesson "AlgoritmoZ" "Aula 21 - Agente Lógico Genérico" "https://www.youtube.com/watch?v=ycJoMXXtsRo" 4
        , Lesson "AlgoritmoZ" "Aula 22 - Níveis de Descrição de Agentes Lógicos" "https://www.youtube.com/watch?v=GXpuasDo8mo" 3
        , Lesson "AlgoritmoZ" "Aula 23 - O Mundo do Wumpus" "https://www.youtube.com/watch?v=t_bTU7OqmnA" 10
        , Lesson "AlgoritmoZ" "Aula 24 - Representação de Conhecimento" "https://www.youtube.com/watch?v=R3t-8ZG6Ubs" 11
        , Lesson "AlgoritmoZ" "Aula 25 - Inferência no Mundo do Wumpus" "https://www.youtube.com/watch?v=PjM4aPmOaUo" 6
        , Lesson "AlgoritmoZ" "Aula 26 - Lógica Proposicional" "https://www.youtube.com/watch?v=JuFlUOUSv9s" 9
        , Lesson "AlgoritmoZ" "Aula 27 - Lógica Proposicional no Mundo do Wumpus" "https://www.youtube.com/watch?v=0LyUnu-_3qQ" 10
        , Lesson "AlgoritmoZ" "Aula 28 - Introdução à Incerteza" "https://www.youtube.com/watch?v=v016hvX8DHw" 7
        , Lesson "AlgoritmoZ" "Aula 29 - Probabilidade" "https://www.youtube.com/watch?v=AH5S4YASeh0" 9
        , Lesson "AlgoritmoZ" "Aula 30 - Inferência Probabilística" "https://www.youtube.com/watch?v=wZhz1xSsRCw" 6
        , Lesson "AlgoritmoZ" "Aula 31 - Introdução a Redes Bayesianas" "https://www.youtube.com/watch?v=aDlp4JloXbM" 7
        , Lesson "AlgoritmoZ" "Prática - Naive Bayes em Python no Colab" "https://www.youtube.com/watch?v=BjzX5LZCBmg" 9
        , Lesson "AlgoritmoZ" "Aula 33 - Introdução às Redes Neurais Artificiais" "https://www.youtube.com/watch?v=q06j-AQVfBU" 12
        , Lesson "AlgoritmoZ" "Aula 34 - Arquiteturas e Topologias" "https://www.youtube.com/watch?v=ix36Pr0yqaM" 6
        , Lesson "AlgoritmoZ" "Aula 35 - Multilayer Perceptron" "https://www.youtube.com/watch?v=qHb6OujugkE" 18
        , Lesson "AlgoritmoZ" "Prática - Multilayer Perceptron para Classificação em Python no Colab" "https://www.youtube.com/watch?v=YNaAKmUy9FI" 13
        , Lesson "AlgoritmoZ" "Prática - Lógica Fuzzy em Python" "https://www.youtube.com/watch?v=EnfSJZU4MCU" 20
        , Lesson "AlgoritmoZ" "Prática - Multilayer Perceptron para Regressão em Python no Colab" "https://www.youtube.com/watch?v=buUX9xyQdGY" 9
        , Lesson "AlgoritmoZ" "Prática - Algoritmos Genéticos em Python" "https://www.youtube.com/watch?v=Trbjlxma_PE" 23
        ]
      )
    , ( "machine-learning"
      , [ Lesson "Rafael Izbicki" "Introdução" "https://www.youtube.com/watch?v=DayjLIje9to" 21
        , Lesson "Rafael Izbicki" "Elementos de um problema de predição" "https://www.youtube.com/watch?v=q2wb4tvEwpw" 50
        , Lesson "Rafael Izbicki" "Overfitting" "https://www.youtube.com/watch?v=QfpW4ZEiGLg" 19
        , Lesson "Rafael Izbicki" "Seleção de modelos de predição" "https://www.youtube.com/watch?v=_UaAxnzkRkA" 34
        , Lesson "Rafael Izbicki" "Mais sobre data-splitting" "https://www.youtube.com/watch?v=J6J2eQWIYYI" 22
        , Lesson "Rafael Izbicki" "Lasso e seleção de variáveis" "https://www.youtube.com/watch?v=NP9mVewUVSw" 47
        , Lesson "Rafael Izbicki" "KNN, Nadaraya Watson, Regressão polinomial" "https://www.youtube.com/watch?v=p7tQ_cqfLBk" 29
        , Lesson "Rafael Izbicki" "Árvores de regressão, Bagging e Florestas Aleatórias" "https://www.youtube.com/watch?v=80hT0_8LTGU" 50
        , Lesson "Rafael Izbicki" "Redes neurais e Deep learning" "https://www.youtube.com/watch?v=b73pxvFvTV0" 37
        , Lesson "Rafael Izbicki" "Interpretabilidade/ExplainableML" "https://www.youtube.com/watch?v=12OkqR9FdA8" 40
        , Lesson "Rafael Izbicki" "Introdução à classificação" "https://www.youtube.com/watch?v=8Gz7Bz_Cs5E" 30
        , Lesson "Rafael Izbicki" "Seleção de modelos de classificação e desbalanceamento" "https://www.youtube.com/watch?v=hIrJAG9hp0g" 47
        , Lesson "Rafael Izbicki" "Naive Bayes e Análise Discriminante" "https://www.youtube.com/watch?v=LUtkIamL6sw" 32
        , Lesson "Rafael Izbicki" "Classificação: KNN, árvores, florestas e redes neurais" "https://www.youtube.com/watch?v=1UQ6jhH10Iw" 25
        , Lesson "Rafael Izbicki" "Manipulando textos e Imagens" "https://www.youtube.com/watch?v=hS8yMYS36ko" 34
        , Lesson "Rafael Izbicki" "Truque do Kernel" "https://www.youtube.com/watch?v=97b3vLMBcuc" 32
        , Lesson "Rafael Izbicki" "Regras de associação" "https://www.youtube.com/watch?v=S1Jey3_SmfU" 25
        , Lesson "Rafael Izbicki" "Redução de dimensionalidade e mudança de representação" "https://www.youtube.com/watch?v=X3qpViqVs6I" 44
        , Lesson "Rafael Izbicki" "Análise de agrupamento (kmédias, clustering espectral e métodos hierárquicos)" "https://www.youtube.com/watch?v=1PFlutsdjGM" 65
        , Lesson "Rafael Izbicki" "Mais sobre penalização" "https://www.youtube.com/watch?v=CVwVTJ3JW7c" 25
        , Lesson "Rafael Izbicki" "Reproducing Kernel Hilbert Spaces (RKHS)" "https://www.youtube.com/watch?v=vhXfUj0Wy3k" 47
        ]
      )
    , ( "sistemas-distribuidos"
      , [ Lesson "Marcus Carvalho (UFPB)" "1.1 Introdução: O que é um sistema distribuído?" "https://www.youtube.com/watch?v=hE9ksH4kOlQ" 14
        , Lesson "Marcus Carvalho (UFPB)" "1.2 Introdução: Objetivos de projeto" "https://www.youtube.com/watch?v=7_xbEjy7p7k" 12
        , Lesson "Marcus Carvalho (UFPB)" "1.3 Introdução: Desafios e soluções - parte 1" "https://www.youtube.com/watch?v=I1ASeoh3TeU" 13
        , Lesson "Marcus Carvalho (UFPB)" "1.4 Introdução: Desafios e soluções - parte 2" "https://www.youtube.com/watch?v=Hmj7cIu63p4" 17
        , Lesson "Marcus Carvalho (UFPB)" "2.1 Arquitetura: tipos de sistemas distribuídos" "https://www.youtube.com/watch?v=ObauyAwmz4I" 27
        , Lesson "Marcus Carvalho (UFPB)" "2.2 Arquitetura: estilos de arquitetura de sistemas distribuídos" "https://www.youtube.com/watch?v=s-KtV8WsxDE" 27
        , Lesson "Marcus Carvalho (UFPB)" "2.3 Arquitetura: organização de sistemas distribuídos" "https://www.youtube.com/watch?v=jebtzqza-oM" 22
        , Lesson "Marcus Carvalho (UFPB)" "3.1 Comunicação: fundamentos da comunicação entre processos" "https://www.youtube.com/watch?v=ZPuvCrSL4_E" 30
        , Lesson "Marcus Carvalho (UFPB)" "3.2 Comunicação: chamada remota de procedimentos (RPC)" "https://www.youtube.com/watch?v=ud34nSwkXaw" 33
        , Lesson "Marcus Carvalho (UFPB)" "4.1 Nomeação: tipos de sistemas de nomes" "https://www.youtube.com/watch?v=WG054hAjMsU" 21
        , Lesson "Marcus Carvalho (UFPB)" "4.2 Nomeação: Distributed Hash Table (DHT)" "https://www.youtube.com/watch?v=GQFRJdruWQ0" 23
        , Lesson "Marcus Carvalho (UFPB)" "4.3 Nomeação: Domain Name System (DNS)" "https://www.youtube.com/watch?v=-ZkdcdrrSh8" 24
        , Lesson "Marcus Carvalho (UFPB)" "5.1 Sincronização de relógios" "https://www.youtube.com/watch?v=PvHdCDzr-LA" 41
        , Lesson "Marcus Carvalho (UFPB)" "5.2 Relógios lógicos" "https://www.youtube.com/watch?v=xK0K3RY5xco" 44
        , Lesson "Marcus Carvalho (UFPB)" "6.1 Coordenação: exclusão mútua distribuída" "https://www.youtube.com/watch?v=d8a7852TUsw" 50
        , Lesson "Marcus Carvalho (UFPB)" "6.2 Coordenação: eleição de líder" "https://www.youtube.com/watch?v=hVdBOhJtEzI" 38
        , Lesson "Marcus Carvalho (UFPB)" "7.1 Replicação e consistência" "https://www.youtube.com/watch?v=totXTVGvlzM" 51
        ]
      )
    , ( "metodos-numericos"
      , [ Lesson "UNIVESP" "Aula 01 - Introdução: motivação e exemplos iniciais" "https://www.youtube.com/watch?v=OXPKrTqAXuw" 19
        , Lesson "UNIVESP" "Aula 02 - Aritmética de ponto flutuante" "https://www.youtube.com/watch?v=FeTKNRqsPbc" 21
        , Lesson "UNIVESP" "Aula 03 - Aritmética de ponto flutuante" "https://www.youtube.com/watch?v=ZKc78kanK40" 18
        , Lesson "UNIVESP" "Aula 04 - Aritmética de ponto flutuante" "https://www.youtube.com/watch?v=lqcJtfXK62o" 18
        , Lesson "UNIVESP" "Aula 05 - Zeros de funções reais" "https://www.youtube.com/watch?v=8al9UeWF8j4" 23
        , Lesson "UNIVESP" "Aula 06 - Zeros de funções reais" "https://www.youtube.com/watch?v=sGXFOT1S3eo" 13
        , Lesson "UNIVESP" "Aula 07 - Zeros de funções reais" "https://www.youtube.com/watch?v=Lgmul9a5AMI" 22
        , Lesson "UNIVESP" "Aula 08 - Zeros de funções reais" "https://www.youtube.com/watch?v=TvQJFWf0Qww" 19
        , Lesson "UNIVESP" "Aula 09 - Zeros de funções reais" "https://www.youtube.com/watch?v=CqcxBdBBujQ" 18
        , Lesson "UNIVESP" "Aula 10 - Introdução: colocando a \"mão na massa\"" "https://www.youtube.com/watch?v=vRJayykAagY" 24
        , Lesson "UNIVESP" "Aula 11 - Sistemas lineares" "https://www.youtube.com/watch?v=23bb6z0HvT4" 22
        , Lesson "UNIVESP" "Aula 12 - Sistemas lineares" "https://www.youtube.com/watch?v=dK83KQ3rtFY" 20
        , Lesson "UNIVESP" "Aula 13 - Sistemas lineares" "https://www.youtube.com/watch?v=MV7aJ6o5M_M" 15
        , Lesson "UNIVESP" "Aula 14 - Sistemas lineares" "https://www.youtube.com/watch?v=VaesZaja8JM" 25
        , Lesson "UNIVESP" "Aula 15 - Sistemas lineares" "https://www.youtube.com/watch?v=Hq98guOul60" 21
        , Lesson "UNIVESP" "Aula 16 - Interpolação" "https://www.youtube.com/watch?v=jER8-xIKdfQ" 26
        , Lesson "UNIVESP" "Aula 17 - Interpolação" "https://www.youtube.com/watch?v=QJOqYGBSniM" 25
        , Lesson "UNIVESP" "Aula 18 - Interpolação e quadrados mínimos" "https://www.youtube.com/watch?v=sod4AcGrMN0" 25
        , Lesson "UNIVESP" "Aula 19 - Interpolação" "https://www.youtube.com/watch?v=OJnHtKFjZcw" 24
        , Lesson "UNIVESP" "Aula 20 - Interpolação" "https://www.youtube.com/watch?v=7OYA1bTlpxI" 24
        , Lesson "UNIVESP" "Aula 21 - Interpolação" "https://www.youtube.com/watch?v=v5XnTUSBmBs" 27
        , Lesson "UNIVESP" "Aula 22 - Quadrados mínimos" "https://www.youtube.com/watch?v=zcfurWjNnWI" 22
        , Lesson "UNIVESP" "Aula 23 - Quadrados mínimos" "https://www.youtube.com/watch?v=ts3PhGfLTXA" 24
        , Lesson "UNIVESP" "Aula 24 - Quadrados mínimos" "https://www.youtube.com/watch?v=p27B2fszXIk" 22
        , Lesson "UNIVESP" "Aula 25 - Integração numérica" "https://www.youtube.com/watch?v=DJjr6t8nKaE" 25
        , Lesson "UNIVESP" "Aula 26 - Integração numérica" "https://www.youtube.com/watch?v=oCoRt4p717M" 20
        , Lesson "UNIVESP" "Aula 27 - Integração numérica" "https://www.youtube.com/watch?v=la-F_w5v2t0" 19
        , Lesson "UNIVESP" "Aula 28 - Revisando alguns conceitos" "https://www.youtube.com/watch?v=xZ9KmTdUQhk" 20
        ]
      )
    , ( "etica-e-privacidade"
      , [ Lesson "UNIVESP" "A Formação em Computação" "https://www.youtube.com/watch?v=p0vktBZdzao" 21
        , Lesson "UNIVESP" "Regulamentação da Profissão" "https://www.youtube.com/watch?v=NF1rFr1gpd0" 21
        , Lesson "UNIVESP" "A Ética profissional em Computação" "https://www.youtube.com/watch?v=gtO20bGQgbY" 21
        , Lesson "UNIVESP" "Gênero e Tecnologias" "https://www.youtube.com/watch?v=YiOpkj_pMws" 21
        , Lesson "UNIVESP" "Mulheres na Computação" "https://www.youtube.com/watch?v=zbMXPXeCPG8" 20
        , Lesson "UNIVESP" "Impactos sociais das novas tecnologias" "https://www.youtube.com/watch?v=wWslvRe-mR0" 23
        , Lesson "UNIVESP" "As cidades do futuro e a computação" "https://www.youtube.com/watch?v=tYCJwMB5dHk" 20
        , Lesson "UNIVESP" "Sustentabilidade e computação" "https://www.youtube.com/watch?v=qnlEBlXi1v0" 17
        , Lesson "UNIVESP" "Lixo Eletrônico" "https://www.youtube.com/watch?v=TwnbBJPce5g" 21
        , Lesson "UNIVESP" "Lixo Eletrônico - Entrevista" "https://www.youtube.com/watch?v=hAhFaKvw4e4" 26
        , Lesson "UNIVESP" "Acessibilidade" "https://www.youtube.com/watch?v=Av71Ixmk_KI" 23
        , Lesson "UNIVESP" "Tecnologias computacionais e acessibilidade" "https://www.youtube.com/watch?v=Wn961Gr0deY" 23
        , Lesson "UNIVESP" "Direitos Autorais, Licenças e Patentes" "https://www.youtube.com/watch?v=NmUEXqVEZDs" 21
        , Lesson "UNIVESP" "Propriedade Intelectual (Entrevista)" "https://www.youtube.com/watch?v=CMWMtD8JV4E" 26
        , Lesson "UNIVESP" "Software livre" "https://www.youtube.com/watch?v=ys0bTJFrccI" 21
        , Lesson "UNIVESP" "Software livre no mundo e no Brasil" "https://www.youtube.com/watch?v=E8a6avKhZgA" 19
        , Lesson "UNIVESP" "Ética e Inteligência Artificial" "https://www.youtube.com/watch?v=p4QwU2Y5JGE" 22
        , Lesson "UNIVESP" "Ética e Inteligência Artificial (Entrevista)" "https://www.youtube.com/watch?v=Y-Dz8z3CgEQ" 25
        ]
      )
    , ( "projeto-final"
      , [ Lesson "UNIVESP" "Aula 1 - Introdução" "https://www.youtube.com/watch?v=7uFgLMqYMj0" 12
        , Lesson "UNIVESP" "Aula 2 - Princípios da Pesquisa Científica" "https://www.youtube.com/watch?v=ddgIon2LEVQ" 16
        , Lesson "UNIVESP" "Aula 3 - Definindo o Problema de Pesquisa e o Planejamento do Projeto" "https://www.youtube.com/watch?v=qb-GWBrZ0XA" 20
        , Lesson "UNIVESP" "Aula 4 - Encontrando e utilizando a teoria" "https://www.youtube.com/watch?v=_Y6orSalq80" 18
        , Lesson "UNIVESP" "Aula 5 - Levantando dados e informações" "https://www.youtube.com/watch?v=IuRvyMKwR9w" 14
        , Lesson "UNIVESP" "Aula 6 - Interpretando dados e informações" "https://www.youtube.com/watch?v=6ieulJ6V4xQ" 16
        , Lesson "UNIVESP" "Aula 7 - Concluindo o projeto de pesquisa" "https://www.youtube.com/watch?v=ypEOLAGsqs0" 15
        ]
      )
    , ( "carreira-e-entrevistas"
      , [ Lesson "Daniel Carneiro" "O plano completo para conseguir sua vaga dev" "https://www.youtube.com/watch?v=tgunKT1M3sI" 13
        , Lesson "Daniel Carneiro" "Se eu quisesse minha primeira vaga em TI, faria isso" "https://www.youtube.com/watch?v=PaNoWNgwnd0" 13
        , Lesson "Daniel Carneiro" "Como conseguir emprego em TI em 4 passos" "https://www.youtube.com/watch?v=SV7hAHihfEM" 11
        , Lesson "Daniel Carneiro" "Encontre o seu diferencial em programação" "https://www.youtube.com/watch?v=StrqrGbMVGk" 10
        , Lesson "Daniel Carneiro" "Como ser um programador destaque" "https://www.youtube.com/watch?v=5XG4fiV2Aq0" 7
        , Lesson "Daniel Carneiro" "Como conseguir uma vaga sem experiência" "https://www.youtube.com/watch?v=yVk4pLC4V5Q" 11
        , Lesson "Daniel Carneiro" "Como fazer um currículo de TI (com modelo grátis)" "https://www.youtube.com/watch?v=ZoX1b6FoOLQ" 11
        , Lesson "Daniel Carneiro" "LinkedIn para devs: como melhorar seu perfil" "https://www.youtube.com/watch?v=Swxq_vQ27rQ" 18
        , Lesson "Daniel Carneiro" "Como encontrar as melhores vagas dev no LinkedIn" "https://www.youtube.com/watch?v=rYav_NmD7zc" 14
        , Lesson "Daniel Carneiro" "Como conseguir estágio em TI" "https://www.youtube.com/watch?v=EPyL87qLh60" 10
        , Lesson "Daniel Carneiro" "Como conquistei estágio em empresa grande em 6 meses" "https://www.youtube.com/watch?v=yb8ZBxfOrzg" 10
        , Lesson "Daniel Carneiro" "Como passar na entrevista com RH em TI" "https://www.youtube.com/watch?v=AeXPEwszHEo" 16
        , Lesson "Daniel Carneiro" "Entrevista técnica de estágio em TI" "https://www.youtube.com/watch?v=RPdia_6mM1c" 13
        , Lesson "Daniel Carneiro" "7 sinais que fazem a empresa te escolher" "https://www.youtube.com/watch?v=TVhUVT5iSFA" 12
        ]
      )
    , ( "haskell-basico"
      , [ Lesson "UFABC" "1.1 - Paradigmas de Programação" "https://www.youtube.com/watch?v=CzGSaXbPFRA" 27
        , Lesson "UFABC" "1.2 - Paradigma de Programação Funcional" "https://www.youtube.com/watch?v=T980iXAlWAY" 29
        , Lesson "UFABC" "2.1 - Cálculo λ - Parte 1 - Uma (Brevíssima) Introdução" "https://www.youtube.com/watch?v=AG0LtzDQrZ0" 45
        , Lesson "UFABC" "2.2 - Cálculo λ - Parte 2 - Programando com Lambdas" "https://www.youtube.com/watch?v=a32y4ma10x4" 34
        , Lesson "UFABC" "2.3 - Cálculo λ - Parte 3 - O combinador Y" "https://www.youtube.com/watch?v=yHDdRy2bWZE" 31
        , Lesson "UFABC" "3.1 - Haskell Básico - Parte 1" "https://www.youtube.com/watch?v=rrBMYho3frs" 22
        , Lesson "UFABC" "3.2 - Haskell Básico - Parte 2 - Tipos Básicos" "https://www.youtube.com/watch?v=WUGlBL9Fagw" 21
        , Lesson "UFABC" "4.1 - Assinaturas de Funções e Cláusula Where" "https://www.youtube.com/watch?v=dS5qmvxI7Us" 21
        , Lesson "UFABC" "4.2 - Condicionais, Guards e Pattern Matching" "https://www.youtube.com/watch?v=u5b75ENDpdY" 20
        , Lesson "UFABC" "4.3 - Listas" "https://www.youtube.com/watch?v=SNgTSnYjQHo" 18
        , Lesson "UFABC" "4.4 - Compreensão de Listas" "https://www.youtube.com/watch?v=B7OcmmL4ous" 18
        , Lesson "UFABC" "4.5 - Recursão simples e em listas" "https://www.youtube.com/watch?v=bJg0fkvGdNQ" 12
        , Lesson "UFABC" "5.1 - Testes de Propriedades - QuickCheck" "https://www.youtube.com/watch?v=w1N9ecrABBA" 39
        , Lesson "UFABC" "6.1 - Funções de Alta Ordem" "https://www.youtube.com/watch?v=TqLtexmxdko" 32
        , Lesson "UFABC" "6.2 - Dobrando sua lista: foldr, foldl, foldl'" "https://www.youtube.com/watch?v=tO-F4hYX7lg" 32
        , Lesson "UFABC" "6.3 - Composição de Funções" "https://www.youtube.com/watch?v=nQoEbUpXIG4" 8
        , Lesson "UFABC" "7.1 - Criando apelidos de tipos com type" "https://www.youtube.com/watch?v=Ii5uQ74daQI" 20
        , Lesson "UFABC" "7.2 - Tipos de Dados Algébricos" "https://www.youtube.com/watch?v=u3TRRMQKnf8" 40
        , Lesson "UFABC" "7.3 - Tipos de Dados Recursivos" "https://www.youtube.com/watch?v=xADDRW7LPgY" 15
        , Lesson "UFABC" "7.4 - A Álgebra dos Tipos" "https://www.youtube.com/watch?v=uAaIoauk7Jk" 43
        , Lesson "UFABC" "7.5 - Estrutura Zipper" "https://www.youtube.com/watch?v=ir_qrcjVXEU" 46
        , Lesson "UFABC" "7.6 - Classe de Tipos" "https://www.youtube.com/watch?v=7HosJvLdeY0" 24
        , Lesson "UFABC" "8.1 - Classe de Tipos Monoid" "https://www.youtube.com/watch?v=E_ng7pVl3SE" 53
        , Lesson "UFABC" "8.2 - Tipo de Dado Fold" "https://www.youtube.com/watch?v=6e-C6ESOgg8" 32
        , Lesson "UFABC" "9.1 - Classe Functor" "https://www.youtube.com/watch?v=7SuH3ymEG9M" 21
        , Lesson "UFABC" "9.2 - Receita para criar instâncias de Functor" "https://www.youtube.com/watch?v=HgQ8p4V-53U" 13
        , Lesson "UFABC" "9.3 - Estudo de caso: Functor SafeNum" "https://www.youtube.com/watch?v=nowE1MWZcu8" 34
        , Lesson "UFABC" "10.1 - Classe Functor Applicative" "https://www.youtube.com/watch?v=DUmGOabTgnc" 21
        , Lesson "UFABC" "10.2 - Estudo de caso: Applicative SafeNum" "https://www.youtube.com/watch?v=Rq1TOaROXnA" 5
        , Lesson "UFABC" "10.3 - Classe Traversable" "https://www.youtube.com/watch?v=lqyaWEHBmiw" 14
        , Lesson "UFABC" "10.4 - Exemplo de uso do Traversable" "https://www.youtube.com/watch?v=H7CatTDfyO0" 21
        , Lesson "UFABC" "10.5 - Instância de Applicative para a ADT Folds" "https://www.youtube.com/watch?v=3EneadBLko8" 18
        , Lesson "UFABC" "11.1 - Classe Monad" "https://www.youtube.com/watch?v=GTWZbeuOwb8" 22
        , Lesson "UFABC" "11.2 - Estudo de Caso: Monad SafeNum" "https://www.youtube.com/watch?v=DTj0bFdo7Us" 6
        , Lesson "UFABC" "11.3 - Monad Lista" "https://www.youtube.com/watch?v=LUOvVPXvA9k" 16
        , Lesson "UFABC" "11.4 - Monad Either" "https://www.youtube.com/watch?v=3CRqf13q7p4" 9
        , Lesson "UFABC" "11.5 - Monad Reader" "https://www.youtube.com/watch?v=JGPz38LoOwQ" 25
        , Lesson "UFABC" "11.6 - Monad Writer" "https://www.youtube.com/watch?v=rLkYB8Y2f-E" 18
        , Lesson "UFABC" "11.7 - Monad State" "https://www.youtube.com/watch?v=_yKJ2ft9Lg4" 30
        , Lesson "UFABC" "11.8 - Monad IO" "https://www.youtube.com/watch?v=zsOFMbNPryM" 18
        , Lesson "UFABC" "11.9 - Funções de Alta Ordem para Monads" "https://www.youtube.com/watch?v=1KKehjj4D1w" 16
        , Lesson "UFABC" "12.1 - Laziness" "https://www.youtube.com/watch?v=YjeLCT9h4Rk" 21
        , Lesson "UFABC" "12.2 - Primo Folgado" "https://www.youtube.com/watch?v=YS1VH4fB2lY" 18
        , Lesson "UFABC" "12.3 - Fibonacci Preguiçoso" "https://www.youtube.com/watch?v=A_x_gtdS6f0" 8
        ]
      )
    , ( "redes-neurais"
      , [ Lesson "João Guilherme Madeira Araújo" "Apresentação do Curso" "https://www.youtube.com/watch?v=bFKf3t15pJs" 18
        , Lesson "João Guilherme Madeira Araújo" "Aula 0 Parte 1: O Que é IA? e ML?" "https://www.youtube.com/watch?v=kjjwbYCjkpQ" 25
        , Lesson "João Guilherme Madeira Araújo" "Aula 0 Parte 2: Deep Learning" "https://www.youtube.com/watch?v=CDpHsSa3L8o" 25
        , Lesson "João Guilherme Madeira Araújo" "Aula 0 Parte 3: Regressões" "https://www.youtube.com/watch?v=vkkBINLcVhw" 22
        , Lesson "João Guilherme Madeira Araújo" "Aula 0 Parte Prática: Google Colab" "https://www.youtube.com/watch?v=SMm76L7TfKk" 13
        , Lesson "João Guilherme Madeira Araújo" "Aula 1 Parte 1: Redes Neurais" "https://www.youtube.com/watch?v=Q0A0d4Gx7QM" 24
        , Lesson "João Guilherme Madeira Araújo" "Aula 1 Parte 2: Treinamento" "https://www.youtube.com/watch?v=10jgK7IY_xM" 26
        , Lesson "João Guilherme Madeira Araújo" "Aula 1 Parte 3: Grafos Computacionais" "https://www.youtube.com/watch?v=TnYtcfKi7cg" 26
        , Lesson "João Guilherme Madeira Araújo" "Aula 1 Parte Prática: Regressão e MLP" "https://www.youtube.com/watch?v=KjPs2CsgVuc" 21
        , Lesson "João Guilherme Madeira Araújo" "Aula 2 Parte 1: Convolução e Pooling" "https://www.youtube.com/watch?v=ozx5JcUFGTE" 25
        , Lesson "João Guilherme Madeira Araújo" "Aula 2 Parte 2: Arquiteturas Famosas" "https://www.youtube.com/watch?v=w0yPt2cxN0s" 24
        , Lesson "João Guilherme Madeira Araújo" "Aula 2 Parte 3: Visualizando CNNs" "https://www.youtube.com/watch?v=Rv0QY_Vlxjg" 23
        , Lesson "João Guilherme Madeira Araújo" "Aula 2 Parte Prática: Redes Convolucionais" "https://www.youtube.com/watch?v=DY8dSO1NUvU" 22
        , Lesson "João Guilherme Madeira Araújo" "Aula 3 Parte 1: Otimizadores" "https://www.youtube.com/watch?v=7hBYv8jcees" 26
        , Lesson "João Guilherme Madeira Araújo" "Aula 3 Parte 2: Regularização" "https://www.youtube.com/watch?v=xnStaZlRvIo" 25
        , Lesson "João Guilherme Madeira Araújo" "Aula 3 Parte 3: Normalização e Transferência" "https://www.youtube.com/watch?v=krlRNK7PQYE" 28
        , Lesson "João Guilherme Madeira Araújo" "Aula 3 Parte Prática: Treinando Redes Neurais" "https://www.youtube.com/watch?v=ZkH6xpQy_Ro" 18
        , Lesson "João Guilherme Madeira Araújo" "Aula 4 Parte 1: Redes Neurais Recorrentes" "https://www.youtube.com/watch?v=RD35po6Ph1c" 21
        , Lesson "João Guilherme Madeira Araújo" "Aula 4 Parte 2: LSTMs e GRUs" "https://www.youtube.com/watch?v=i2GGEt8tt7k" 18
        , Lesson "João Guilherme Madeira Araújo" "Aula 4 Parte 3: Seq2Seq" "https://www.youtube.com/watch?v=8M6Qnjyb3AY" 23
        , Lesson "João Guilherme Madeira Araújo" "Aula 4 Parte Prática: Classificando Resenhas de Filmes" "https://www.youtube.com/watch?v=wK8eSa091oA" 15
        , Lesson "João Guilherme Madeira Araújo" "Aula 5 Parte 1: Atenção" "https://www.youtube.com/watch?v=M6EUq9kxEBM" 30
        , Lesson "João Guilherme Madeira Araújo" "Aula 5 Parte 2: Transformers" "https://www.youtube.com/watch?v=WEGbtANJF4Q" 27
        , Lesson "João Guilherme Madeira Araújo" "Aula 5 Parte 3: Aplicações de Atenção" "https://www.youtube.com/watch?v=MkvYK9mq_2s" 22
        ]
      )
    , ( "computacao-grafica"
      , [ Lesson "Eduardo Gastal (UFRGS)" "Aula 02 - Fundamentos Matemáticos" "https://www.youtube.com/watch?v=AVSAesOiKYY" 45
        , Lesson "Eduardo Gastal (UFRGS)" "Aula 03 - Rendering - Pipeline Gráfico" "https://www.youtube.com/watch?v=bC4vTYlxxpY" 28
        , Lesson "Eduardo Gastal (UFRGS)" "Aula 04 - Modelagem Geométrica 3D" "https://www.youtube.com/watch?v=wH9qoJ5iRzg" 20
        , Lesson "Eduardo Gastal (UFRGS)" "Aula 05 - Laboratório 1 - OpenGL" "https://www.youtube.com/watch?v=pfuGQBVkb3M" 5
        , Lesson "Eduardo Gastal (UFRGS)" "Aula 06 - Transformações Geométricas 2D" "https://www.youtube.com/watch?v=h_8jQjdlQQE" 37
        , Lesson "Eduardo Gastal (UFRGS)" "Aula 07 - Transformações Geométricas 3D" "https://www.youtube.com/watch?v=jdnPOs0ztyM" 34
        , Lesson "Eduardo Gastal (UFRGS)" "Aula 08 - Sistemas de Coordenadas" "https://www.youtube.com/watch?v=6_AQD8fwN-o" 41
        , Lesson "Eduardo Gastal (UFRGS)" "Aula 09 - Projeções" "https://www.youtube.com/watch?v=Cd-jmrEKW4k" 31
        , Lesson "Eduardo Gastal (UFRGS)" "Aula 10 - Laboratório 2 - Biblioteca GLM, Divisão por w" "https://www.youtube.com/watch?v=uyYLdDXoVCI" 7
        , Lesson "Eduardo Gastal (UFRGS)" "Aula 11 - Rasterização de Linhas" "https://www.youtube.com/watch?v=NuKhTpC3rLQ" 26
        , Lesson "Eduardo Gastal (UFRGS)" "Aula 12 - Rasterização de Triângulos" "https://www.youtube.com/watch?v=0NOFJnn3IMk" 26
        , Lesson "Eduardo Gastal (UFRGS)" "Aula 13 - Clipping e Culling" "https://www.youtube.com/watch?v=Wdm47oB0UKw" 36
        , Lesson "Eduardo Gastal (UFRGS)" "Aula 16 - Curvas e Superficies" "https://www.youtube.com/watch?v=e1g_z696aG8" 25
        , Lesson "Eduardo Gastal (UFRGS)" "Aula 17 - Cor" "https://www.youtube.com/watch?v=g7Byl6pWlzE" 9
        , Lesson "Eduardo Gastal (UFRGS)" "Aula 18 - Modelos de Iluminação" "https://www.youtube.com/watch?v=44cTddXlc2s" 31
        , Lesson "Eduardo Gastal (UFRGS)" "Aula 20 - Mapeamento de Texturas" "https://www.youtube.com/watch?v=89TyBovmIZU" 29
        , Lesson "Eduardo Gastal (UFRGS)" "Aula 21 - Mapeamento de Texturas - Aplicações" "https://www.youtube.com/watch?v=BsAOnFGJ2OA" 18
        , Lesson "Eduardo Gastal (UFRGS)" "Aula 24 - Animação" "https://www.youtube.com/watch?v=GdbzqEFF3G4" 6
        , Lesson "Eduardo Gastal (UFRGS)" "Aula 25 - Iluminação Global (Parte 1)" "https://www.youtube.com/watch?v=4vhUoQs9Cwg" 28
        , Lesson "Eduardo Gastal (UFRGS)" "Aula 26 - Iluminação Global (parte 2)" "https://www.youtube.com/watch?v=82P0sHxxIrI" 31
        ]
      )
    , ( "jogos-digitais"
      , [ Lesson "Rafael Forbeck" "#1 - Instalando a Engine e Preparando o Projeto" "https://www.youtube.com/watch?v=O7R87B_xCs8" 7
        , Lesson "Rafael Forbeck" "#2 - Movimentação Básica do Jogador - Andar e Pular" "https://www.youtube.com/watch?v=S_SygFSQRE8" 17
        , Lesson "Rafael Forbeck" "#3 - Criando Animações para o Jogador - Andando e Pulando" "https://www.youtube.com/watch?v=Tk-pI6yO1Fw" 18
        , Lesson "Rafael Forbeck" "#4 - Animações via Código com AnimatedSprite2D" "https://www.youtube.com/watch?v=IftDRm7PiYY" 14
        , Lesson "Rafael Forbeck" "#5 - Câmera Seguindo o Jogador" "https://www.youtube.com/watch?v=EUvb_WsarDY" 11
        , Lesson "Rafael Forbeck" "#6 - Como Configurar as Teclas de Controle do Jogador" "https://www.youtube.com/watch?v=HOpf2jmSHYc" 4
        , Lesson "Rafael Forbeck" "#7 - Princípios de Tile Map - Criando o Mapa da Fase Usando Tiles" "https://www.youtube.com/watch?v=cdLzd30vXmA" 10
        , Lesson "Rafael Forbeck" "#8 - Colisores do Tile Map - Mapa da Fase com Colisão nas Plataformas" "https://www.youtube.com/watch?v=C_inHtA5P_U" 9
        , Lesson "Rafael Forbeck" "#9 - Decoração do Cenário com Tile Maps - A Estética da Fase" "https://www.youtube.com/watch?v=UY-S2_wEVvY" 12
        , Lesson "Rafael Forbeck" "#10 - Salvando e Reutilizando Tile Map Layer" "https://www.youtube.com/watch?v=RquxWcmRPg8" 4
        , Lesson "Rafael Forbeck" "#11 - Background com Paralaxe - Cenário com Efeito de Profundidade" "https://www.youtube.com/watch?v=Q-4Y1EaAlp8" 16
        , Lesson "Rafael Forbeck" "#12 - Correção de Bug na Renderização de Sprites com Paralaxe" "https://www.youtube.com/watch?v=yrIgnn89bhU" 6
        , Lesson "Rafael Forbeck" "#13 - Tiles Map com Animação" "https://www.youtube.com/watch?v=xrUNAy-EEP0" 11
        , Lesson "Rafael Forbeck" "#14 - Background com Paralaxe Vertical e Animação" "https://www.youtube.com/watch?v=rQZE9GYvklI" 14
        , Lesson "Rafael Forbeck" "#15 - Câmera com Script e Grupos (seguindo o player)" "https://www.youtube.com/watch?v=pJguv5-fCWc" 30
        , Lesson "Rafael Forbeck" "#15.1 - Como Fazer uma Passagem Secreta" "https://www.youtube.com/watch?v=3zlAFfaw0KM" 9
        , Lesson "Rafael Forbeck" "#16 - Preparando a Cena para Passar de Fase" "https://www.youtube.com/watch?v=hrB6jLU14cc" 7
        , Lesson "Rafael Forbeck" "#17 - Detectando quando o Player chega no Final da Fase" "https://www.youtube.com/watch?v=2iP-SJ8bh4o" 14
        , Lesson "Rafael Forbeck" "#18 - Fazendo o Player Passar de Fase" "https://www.youtube.com/watch?v=TrO8LbGT_jA" 12
        , Lesson "Rafael Forbeck" "#19 - Como Implementar uma Máquina de Estados Simples para o Player" "https://www.youtube.com/watch?v=CU-0wcJpuxA" 31
        , Lesson "Rafael Forbeck" "#20 - Novo Estado: Agachar com Animação e Lógica" "https://www.youtube.com/watch?v=5t4LwaE5q6o" 11
        , Lesson "Rafael Forbeck" "#21 - Alterando o Colisor do Player Via Código quando Agachado" "https://www.youtube.com/watch?v=RnOuFTQBrQY" 12
        , Lesson "Rafael Forbeck" "#22 - Pulo Duplo com Máquina de Estados" "https://www.youtube.com/watch?v=R8F9iIipI3I" 6
        , Lesson "Rafael Forbeck" "#23 - Criando o Estado de Queda (Fall) na Máquina de Estados" "https://www.youtube.com/watch?v=BX3JpVAADvk" 14
        , Lesson "Rafael Forbeck" "#24 - Movimentação Suave - Acelerando e Desacelerando o Personagem" "https://www.youtube.com/watch?v=xtkLuvVqQRc" 14
        , Lesson "Rafael Forbeck" "#25 - Criando o Estado de Deslizar (Slide) para o Jogador" "https://www.youtube.com/watch?v=kKH2LRUKcXo" 16
        , Lesson "Rafael Forbeck" "#26 - Primeiro Inimigo! A Lógica da Colisão e a Primeira Batalha" "https://www.youtube.com/watch?v=Hkg5-y0AOiY" 17
        , Lesson "Rafael Forbeck" "#27 - Máquina de Estados para o Inimigo" "https://www.youtube.com/watch?v=cwTIynVpKzA" 14
        , Lesson "Rafael Forbeck" "#28 - Inteligência Simples para Inimigos com RayCast2D" "https://www.youtube.com/watch?v=sHpY8OPdndE" 18
        , Lesson "Rafael Forbeck" "#29 - Reload da Cena e Ajustes Importantes Antes do Ataque do Inimigo" "https://www.youtube.com/watch?v=2eAQsPM_GsY" 9
        , Lesson "Rafael Forbeck" "#30 - Criando o Projétil dos Inimigos e Usando o Delta Corretamente" "https://www.youtube.com/watch?v=FzCXKg-pXAM" 10
        , Lesson "Rafael Forbeck" "#31 - Como Atirar ou Arremessar Projéteis ou Dropar Itens com Precisão" "https://www.youtube.com/watch?v=pJoPh9DWZSs" 35
        , Lesson "Rafael Forbeck" "#32 - Colisão de Projéteis com o Player e Ajuste Dinâmico da Hitbox" "https://www.youtube.com/watch?v=Ysi9BxRsQNc" 21
        , Lesson "Rafael Forbeck" "#33 - Como Criar Tiles de Lava com Colisão e Dano ao Tocar" "https://www.youtube.com/watch?v=N-fVOegoTVo" 11
        , Lesson "Rafael Forbeck" "#34 - Polindo o Jogo: Animação, Movimento e Limites de Fase" "https://www.youtube.com/watch?v=ajOXlGimU3A" 8
        , Lesson "Rafael Forbeck" "#35 - Fazer o Player Agarrar, Deslizar e Pular de Paredes (Wall Jump)" "https://www.youtube.com/watch?v=m1jf80ez24s" 31
        , Lesson "Rafael Forbeck" "#36 - De Volta! Correção na Mecânica de Parede + Atualização Godot 4.5" "https://www.youtube.com/watch?v=dbcszxhurPk" 5
        , Lesson "Rafael Forbeck" "#37 - Preparando o Cenário para Mecânica de Nadar" "https://www.youtube.com/watch?v=ZWQ0w47demA" 6
        , Lesson "Rafael Forbeck" "#38 - Ajustando o Cenário para o Ambiente Subaquático" "https://www.youtube.com/watch?v=_k7trVZRsBw" 10
        , Lesson "Rafael Forbeck" "#39 - Mecânica de Nadar: Estado Swimming e Colisão com a Água" "https://www.youtube.com/watch?v=Ea6ezXauloU" 9
        , Lesson "Rafael Forbeck" "#40 - Controle e Física de Nado: Movimento Suave Debaixo da Água" "https://www.youtube.com/watch?v=3kgZoJWs32Q" 17
        , Lesson "Rafael Forbeck" "#40.1 - Nado estilo Mario!" "https://www.youtube.com/watch?v=1f1lULBF2e4" 7
        , Lesson "Rafael Forbeck" "#41 - O jeito PRO de Fazer Plataformas Móveis (Simples e Visual!)" "https://www.youtube.com/watch?v=WRsu17Yeet4" 23
        , Lesson "Rafael Forbeck" "#42 - Aprenda Como Fazer Plataformas que Quebram ao Pisar" "https://www.youtube.com/watch?v=vrS1drLwXRU" 30
        ]
      )
    , ( "aplicacoes-front-end"
      , [ Lesson "Matheus Battisti - Hora de Codar" "#01 - Introdução" "https://www.youtube.com/watch?v=FXqX7oof0I4" 12
        , Lesson "Matheus Battisti - Hora de Codar" "#02 - Instalando o React (create-react-app)" "https://www.youtube.com/watch?v=Jg6JaEjovJk" 15
        , Lesson "Matheus Battisti - Hora de Codar" "#03 - Entendendo o JSX" "https://www.youtube.com/watch?v=9iKNxnFJY_Q" 13
        , Lesson "Matheus Battisti - Hora de Codar" "#04 - Criando componentes no React" "https://www.youtube.com/watch?v=-wrsG0IGc-M" 13
        , Lesson "Matheus Battisti - Hora de Codar" "#05 - Trabalhando com props" "https://www.youtube.com/watch?v=ZLtBdpwg8tI" 12
        , Lesson "Matheus Battisti - Hora de Codar" "#06 - Inserindo CSS no React (CSS modules)" "https://www.youtube.com/watch?v=20hlPRPVMoU" 12
        , Lesson "Matheus Battisti - Hora de Codar" "#07 - Utilizando React fragments" "https://www.youtube.com/watch?v=2cNLJlbudPU" 9
        , Lesson "Matheus Battisti - Hora de Codar" "#08 - Avançando em props" "https://www.youtube.com/watch?v=hcp1LqP2OCE" 9
        , Lesson "Matheus Battisti - Hora de Codar" "#09 - Eventos no React (onClick, onChange e onSubmit)" "https://www.youtube.com/watch?v=uqmRi4JXk3s" 11
        , Lesson "Matheus Battisti - Hora de Codar" "#10 - useState na prática" "https://www.youtube.com/watch?v=keEUn64Ceig" 10
        , Lesson "Matheus Battisti - Hora de Codar" "#11 - Passar eventos por props" "https://www.youtube.com/watch?v=obUEByaiwtY" 10
        , Lesson "Matheus Battisti - Hora de Codar" "#12 - Renderização condicional (if)" "https://www.youtube.com/watch?v=7ewepbLCvHc" 12
        , Lesson "Matheus Battisti - Hora de Codar" "#13 - Renderização de listas" "https://www.youtube.com/watch?v=yEhuRXccoGE" 11
        , Lesson "Matheus Battisti - Hora de Codar" "#14 - State Lift" "https://www.youtube.com/watch?v=01Gj6i2wlS4" 11
        , Lesson "Matheus Battisti - Hora de Codar" "#15 - Implementando o React Router" "https://www.youtube.com/watch?v=eJ8W3l371Jg" 15
        , Lesson "Matheus Battisti - Hora de Codar" "#16 - React Icons" "https://www.youtube.com/watch?v=ZC8Bqa2AKyY" 8
        , Lesson "Matheus Battisti - Hora de Codar" "#16.5 - Apresentação do projeto do curso" "https://www.youtube.com/watch?v=OinwLJg8k88" 5
        , Lesson "Matheus Battisti - Hora de Codar" "#17 - Criando o projeto do curso" "https://www.youtube.com/watch?v=QGoAigY0y54" 9
        , Lesson "Matheus Battisti - Hora de Codar" "#18 - Estruturando o projeto" "https://www.youtube.com/watch?v=yBWOIq_1i_Y" 16
        , Lesson "Matheus Battisti - Hora de Codar" "#19 - Navbar e footer" "https://www.youtube.com/watch?v=WzLEISV2wa0" 17
        , Lesson "Matheus Battisti - Hora de Codar" "#20 - Criando a home" "https://www.youtube.com/watch?v=IO5cQagjhYk" 10
        , Lesson "Matheus Battisti - Hora de Codar" "#21 - Página para o formulário de projeto" "https://www.youtube.com/watch?v=jMmnXL64kqs" 8
        , Lesson "Matheus Battisti - Hora de Codar" "#22 - Componentização de formulário" "https://www.youtube.com/watch?v=dZtuJ2Ns7q8" 17
        , Lesson "Matheus Battisti - Hora de Codar" "#23 - Conectando com API pelo React" "https://www.youtube.com/watch?v=KCcSzv1RmuI" 12
        , Lesson "Matheus Battisti - Hora de Codar" "#24 - Inserindo dados no banco via API" "https://www.youtube.com/watch?v=gIWmB3EV4Bo" 18
        , Lesson "Matheus Battisti - Hora de Codar" "#25 - Mensagens do Sistema" "https://www.youtube.com/watch?v=UihbmA0pTCE" 14
        , Lesson "Matheus Battisti - Hora de Codar" "#26 - Criando Dashboard" "https://www.youtube.com/watch?v=p9sXaDSOJ5k" 8
        , Lesson "Matheus Battisti - Hora de Codar" "#27 - Resgatando projetos do banco de dados" "https://www.youtube.com/watch?v=bTIncEaBvEY" 20
        , Lesson "Matheus Battisti - Hora de Codar" "#28 - Criando componente de loader" "https://www.youtube.com/watch?v=CG_rFXX1o98" 8
        , Lesson "Matheus Battisti - Hora de Codar" "#29 - Removendo projetos" "https://www.youtube.com/watch?v=614dYjgtjMM" 9
        , Lesson "Matheus Battisti - Hora de Codar" "#30 - Página de edição de dados" "https://www.youtube.com/watch?v=fKJlHy81JCE" 8
        , Lesson "Matheus Battisti - Hora de Codar" "#31 - Exibindo detalhes do projeto" "https://www.youtube.com/watch?v=aeXMIq8t4AM" 15
        , Lesson "Matheus Battisti - Hora de Codar" "#32 - Atualização do projeto" "https://www.youtube.com/watch?v=SqdiaUamYX8" 12
        , Lesson "Matheus Battisti - Hora de Codar" "#33 - Criando área de serviços" "https://www.youtube.com/watch?v=M18rC4ceYsM" 8
        , Lesson "Matheus Battisti - Hora de Codar" "#34 - Adicionando novos serviços" "https://www.youtube.com/watch?v=2HN9n8lrfQk" 20
        , Lesson "Matheus Battisti - Hora de Codar" "#35 - Exibindo os serviços" "https://www.youtube.com/watch?v=B9fGJ8EY-Ow" 11
        , Lesson "Matheus Battisti - Hora de Codar" "#36 - Removendo serviços" "https://www.youtube.com/watch?v=tiQ1hH8i6OQ" 8
        , Lesson "Matheus Battisti - Hora de Codar" "#37 - Conclusão do curso" "https://www.youtube.com/watch?v=fg_RYCSi288" 6
        , Lesson "Matheus Battisti - Hora de Codar" "Ajustando o projeto para o React Router 6" "https://www.youtube.com/watch?v=q-xNgSgIoFA" 8
        , Lesson "Matheus Battisti - Hora de Codar" "React Router 6: como atualizar e novos recursos" "https://www.youtube.com/watch?v=IC71Y214Xcc" 13
        ]
      )
    , ( "apps-para-celular"
      , [ Lesson "Lucas Souza Dev" "#00 - Crie Seu Primeiro App em Minutos" "https://www.youtube.com/watch?v=6hEX0VUtslk" 21
        , Lesson "Lucas Souza Dev" "#01 - Apresentação do protótipo do aplicativo que será feito" "https://www.youtube.com/watch?v=VWPsC-JgKVM" 4
        , Lesson "Lucas Souza Dev" "#02 - Devo utilizar o EXPO ou React Native puro?" "https://www.youtube.com/watch?v=xNJ__Y32ZOk" 10
        , Lesson "Lucas Souza Dev" "#03 - Diferença entre Bare Flow e Managed Flow" "https://www.youtube.com/watch?v=ZIqWv146MBM" 12
        , Lesson "Lucas Souza Dev" "#04 - Diferença entre apps nativos e híbridos" "https://www.youtube.com/watch?v=ngPsgNmYi1I" 16
        , Lesson "Lucas Souza Dev" "#05 - Criando o projeto do humor-tracker" "https://www.youtube.com/watch?v=z-UsP24WZ1E" 12
        , Lesson "Lucas Souza Dev" "#06 - Estrutura de arquivos inicial do projeto" "https://www.youtube.com/watch?v=3iXMMCEKGKY" 12
        , Lesson "Lucas Souza Dev" "#07 - Diferença entre hooks, componentes e funções simples" "https://www.youtube.com/watch?v=n2oEfYm09mc" 18
        , Lesson "Lucas Souza Dev" "#08 - Criando o primeiro componente" "https://www.youtube.com/watch?v=KCKV7oDazJ0" 19
        , Lesson "Lucas Souza Dev" "#09 - Entendendo tudo sobre props, eventos e filhos nos componentes" "https://www.youtube.com/watch?v=XVAM7kL0Cz4" 11
        , Lesson "Lucas Souza Dev" "#10 - Interface dinâmica com useState" "https://www.youtube.com/watch?v=W_J_koT32Z8" 17
        , Lesson "Lucas Souza Dev" "#11 - Renderização condicional" "https://www.youtube.com/watch?v=mPqf_pDcaK4" 8
        , Lesson "Lucas Souza Dev" "#12 - Renderizando listas com ScrollView" "https://www.youtube.com/watch?v=WtnfJq3MjT0" 9
        , Lesson "Lucas Souza Dev" "#13 - Trabalhando com o Flatlist" "https://www.youtube.com/watch?v=052p4J0EnXw" 8
        , Lesson "Lucas Souza Dev" "#14 - Estilização no React Native, Styles, NativeWind e NativeBase" "https://www.youtube.com/watch?v=IUsM7nl89Bo" 16
        , Lesson "Lucas Souza Dev" "#15 - Tipos de navegação e React Navigation" "https://www.youtube.com/watch?v=537gG65zVus" 19
        , Lesson "Lucas Souza Dev" "#16 - Navegando entre telas e passando parâmetros" "https://www.youtube.com/watch?v=6fwBdwm27ls" 10
        , Lesson "Lucas Souza Dev" "#17 - Tipando os parâmetros do React Navigation" "https://www.youtube.com/watch?v=6cO-7bBTYiE" 10
        , Lesson "Lucas Souza Dev" "#18 - Alterando a navegação entre telas com o FormSheet" "https://www.youtube.com/watch?v=0DPP8qfZf4o" 10
        , Lesson "Lucas Souza Dev" "#19 - Configurando tokens de cores" "https://www.youtube.com/watch?v=qVwX1y62NG0" 11
        , Lesson "Lucas Souza Dev" "#20 - Configurando fontes customizadas no aplicativo" "https://www.youtube.com/watch?v=cUEIm-yKUUw" 16
        , Lesson "Lucas Souza Dev" "#21 - Criando o componente de header" "https://www.youtube.com/watch?v=1fxL6lhxz1Y" 15
        , Lesson "Lucas Souza Dev" "#22 - Criando o componente de footer" "https://www.youtube.com/watch?v=YEQLvAo86P0" 16
        , Lesson "Lucas Souza Dev" "#23 - Criando o componente de base input" "https://www.youtube.com/watch?v=TvsfX1rRsxA" 22
        , Lesson "Lucas Souza Dev" "#24 - Criando o componente de TextInput" "https://www.youtube.com/watch?v=APBMUTQC_4o" 21
        , Lesson "Lucas Souza Dev" "#25 - Criando o componente de Botão" "https://www.youtube.com/watch?v=yDTEEe1FdoQ" 22
        , Lesson "Lucas Souza Dev" "#26 - Passar parâmetro de volta para tela anterior React Navigation" "https://www.youtube.com/watch?v=z7dOojTckYY" 21
        , Lesson "Lucas Souza Dev" "#27 - Como salvar dados no async storage" "https://www.youtube.com/watch?v=2lD2Vef4aOE" 19
        , Lesson "Lucas Souza Dev" "#28 - Finalizando tela inicial do app e adicionar ícones no EXPO" "https://www.youtube.com/watch?v=KtWaatX-OxQ" 17
        , Lesson "Lucas Souza Dev" "#29 - Criando formulários no React Native" "https://www.youtube.com/watch?v=GPlSSSpxy3c" 15
        , Lesson "Lucas Souza Dev" "#30 - Criando variantes de botões" "https://www.youtube.com/watch?v=F4Gkg4-jPzA" 17
        , Lesson "Lucas Souza Dev" "#31 - Configurando STATES no FORMULÁRIO" "https://www.youtube.com/watch?v=tRdtmUZO9_A" 8
        , Lesson "Lucas Souza Dev" "#32 - Como adicionar um DATE TIMER PICKER no REACT NATIVE com Expo" "https://www.youtube.com/watch?v=I3EufflAVxU" 17
        , Lesson "Lucas Souza Dev" "#33 - Criando COMPONENTE de LISTA para listagem de HUMORES" "https://www.youtube.com/watch?v=JLJNbE3oOg4" 32
        , Lesson "Lucas Souza Dev" "#34 - Configurando a LISTAGEM dinâmica com FLATLIST" "https://www.youtube.com/watch?v=0U76_CfSTEI" 16
        , Lesson "Lucas Souza Dev" "#35 - Retornando o item cadastrado para a tela inicial" "https://www.youtube.com/watch?v=1HHQ4ly8BFk" 25
        , Lesson "Lucas Souza Dev" "#36 - SALVANDO a lista de ITENS no ASYNC STORAGE" "https://www.youtube.com/watch?v=86R7cswQy_k" 10
        , Lesson "Lucas Souza Dev" "#37 - Editando e excluindo registros" "https://www.youtube.com/watch?v=18JPM_hTIJI" 17
        , Lesson "Lucas Souza Dev" "#38 - Finalizando ajuste na listagem e formatação de datas" "https://www.youtube.com/watch?v=M6-eDFOsAyQ" 8
        ]
      )
    , ( "nuvem-e-conteineres"
      , [ Lesson "Lucas Santos" "Módulo 0 - Aula 1: Introdução" "https://www.youtube.com/watch?v=jTHQPdUkG8g" 2
        , Lesson "Lucas Santos" "Módulo 0 - Aula 2: Objetivos do curso e agenda" "https://www.youtube.com/watch?v=YAFtP3I2BTE" 6
        , Lesson "Lucas Santos" "Módulo 0 - Aula 3: Pré-requisitos" "https://www.youtube.com/watch?v=q3i-BTz45qs" 4
        , Lesson "Lucas Santos" "Módulo 0 - Aula 4 Containers" "https://www.youtube.com/watch?v=1gUqvN-POlU" 5
        , Lesson "Lucas Santos" "Módulo 0 - Aula 5: Docker" "https://www.youtube.com/watch?v=YsVzeGZLXn8" 6
        , Lesson "Lucas Santos" "Módulo 0 - Aula 6: Imagens" "https://www.youtube.com/watch?v=T8_dWFxXJKA" 6
        , Lesson "Lucas Santos" "Módulo 0 - Aula 7: Criando uma imagem interativamente" "https://www.youtube.com/watch?v=fXNuf1s9rTQ" 16
        , Lesson "Lucas Santos" "Módulo 0 - Aula 8: Criando uma imagem declarativamente" "https://www.youtube.com/watch?v=q7Zgw8V181Q" 10
        , Lesson "Lucas Santos" "Módulo 0 - Aula 9: Container Registries" "https://www.youtube.com/watch?v=YqpLNSLJDyE" 5
        , Lesson "Lucas Santos" "Módulo 0 - Aula 10: Enviando imagens para o Docker Hub" "https://www.youtube.com/watch?v=hZJjTsjBSQs" 8
        , Lesson "Lucas Santos" "Módulo 0 - Aula 11: Criando e utilizando o ACR" "https://www.youtube.com/watch?v=Y4ycVGlVusE" 15
        , Lesson "Lucas Santos" "Módulo 1 - Aula 1: O que é kubernetes" "https://www.youtube.com/watch?v=ODgkqYy0UK0" 12
        , Lesson "Lucas Santos" "Módulo 1 - Aula 2: Criando um cluster AKS" "https://www.youtube.com/watch?v=lXwlYr5PfDk" 11
        , Lesson "Lucas Santos" "Módulo 1 - Aula 3: O que são workloads" "https://www.youtube.com/watch?v=uxDThDcrciA" 19
        , Lesson "Lucas Santos" "Módulo 1 - Aula 4: Criando nossas imagens para o Kubernetes" "https://www.youtube.com/watch?v=etitTcondhg" 19
        , Lesson "Lucas Santos" "Módulo 1 - Aula 5: Criando os manifestos" "https://www.youtube.com/watch?v=nwoLxty6HYc" 11
        , Lesson "Lucas Santos" "Módulo 1 - Aula 6: publicando a nossa aplicação" "https://www.youtube.com/watch?v=2i0W1mb_B1U" 5
        , Lesson "Lucas Santos" "Módulo 2 - Aula 2: Conceitos e arquitetura de rede" "https://www.youtube.com/watch?v=yRt_PwsakgY" 6
        , Lesson "Lucas Santos" "Módulo 2 - Aula 3: Services" "https://www.youtube.com/watch?v=_3xanq7DJ68" 9
        , Lesson "Lucas Santos" "Módulo 2 - Aula 4: Ingresses" "https://www.youtube.com/watch?v=N2mNmBbSVjE" 4
        , Lesson "Lucas Santos" "Módulo 2 - Aula 5: Ingress Controllers" "https://www.youtube.com/watch?v=mhvXo8P-oh4" 6
        , Lesson "Lucas Santos" "Módulo 2 - Aula 6: Exercício Expondo o IP para a Internet" "https://www.youtube.com/watch?v=jD4kVTD-bus" 8
        , Lesson "Lucas Santos" "Módulo 2 - Aula 7: Testando localmente com o port forward" "https://www.youtube.com/watch?v=wIBBmBDXQHg" 3
        , Lesson "Lucas Santos" "Módulo 2 - Aula 8: Exercício Substituindo IPs por domínios" "https://www.youtube.com/watch?v=mKYpENhmQm4" 13
        , Lesson "Lucas Santos" "Módulo 3 - Aula 2: Namespaces" "https://www.youtube.com/watch?v=uFuWAD-pAj0" 5
        , Lesson "Lucas Santos" "Módulo 3 - Aula 3: Roles e RBAC" "https://www.youtube.com/watch?v=VoGUBm02W5s" 5
        , Lesson "Lucas Santos" "Módulo 3 - Aula 4: Secrets" "https://www.youtube.com/watch?v=2Z2o_v2t_iQ" 8
        , Lesson "Lucas Santos" "Módulo 3 - Aula 5: Configmaps" "https://www.youtube.com/watch?v=E3UtndXcdGI" 5
        , Lesson "Lucas Santos" "Módulo 3 - Aula 6: Exercicio Secrets" "https://www.youtube.com/watch?v=Dq-Ea4hdGvk" 4
        , Lesson "Lucas Santos" "Módulo 3 - Aula 7: Exercício Configmaps" "https://www.youtube.com/watch?v=qp8rIqL1tMg" 11
        , Lesson "Lucas Santos" "Módulo 4 - Aula 2: O que é Helm" "https://www.youtube.com/watch?v=HdY-4usu1GE" 5
        , Lesson "Lucas Santos" "Módulo 4 - Aula 3: Helm Charts" "https://www.youtube.com/watch?v=cICoBOtVZ_E" 6
        , Lesson "Lucas Santos" "Módulo 4 - Aula 4: Instalando o Helm" "https://www.youtube.com/watch?v=ZVW8ItlhbAg" 7
        , Lesson "Lucas Santos" "Módulo 4 - Aula 5: Criando um chart" "https://www.youtube.com/watch?v=xWA8AXQdCcQ" 9
        , Lesson "Lucas Santos" "Módulo 4 - Aula 6: Criando uma release" "https://www.youtube.com/watch?v=TCv-bCpHvZY" 8
        , Lesson "Lucas Santos" "Módulo 4 - Aula 7: Aplicando templates no backend" "https://www.youtube.com/watch?v=l2Z1Qt2cnv0" 16
        , Lesson "Lucas Santos" "Módulo 4 - Aula 8: Aplicando templates no frontend" "https://www.youtube.com/watch?v=Mo_l6iuHQeg" 10
        , Lesson "Lucas Santos" "Módulo 4 - Aula 9: Criando um repositório Helm" "https://www.youtube.com/watch?v=TyJtaf2mx8M" 11
        , Lesson "Lucas Santos" "Módulo 5 - Aula 2: O que é escalabilidade" "https://www.youtube.com/watch?v=bRT6Obpx818" 8
        , Lesson "Lucas Santos" "Módulo 5 - Aula 3: Escalabilidade manual" "https://www.youtube.com/watch?v=_pA3A1dTGIw" 6
        , Lesson "Lucas Santos" "Módulo 5 - Aula 4: Autoscaling interativo" "https://www.youtube.com/watch?v=RYmNuQskFOs" 7
        , Lesson "Lucas Santos" "Módulo 5 - Aula 5: Autoscaling declarativo" "https://www.youtube.com/watch?v=A9C1cTd0Jxg" 6
        , Lesson "Lucas Santos" "Módulo 5 - Aula 6: Escalabilidade avançada" "https://www.youtube.com/watch?v=cmHjhIYHl74" 8
        , Lesson "Lucas Santos" "Módulo 5 - Aula 7: Cluster autoscaling" "https://www.youtube.com/watch?v=AnOZLFLqViA" 13
        ]
      )
    , ( "criptografia"
      , [ Lesson "Criptografia e Segurança da Informação" "Introdução à Criptografia e à Segurança da Informação: Conceitos Fundamentais" "https://www.youtube.com/watch?v=KZC7vQOTuEw" 32
        , Lesson "Criptografia e Segurança da Informação" "Princípios de Criptografia - Motivação, Definições e Sistemas Criptográficos" "https://www.youtube.com/watch?v=WQs6Ik-vZCU" 40
        , Lesson "Criptografia e Segurança da Informação" "Ataques aos Sistemas Criptográficos: Criptoanálise e Força-Bruta" "https://www.youtube.com/watch?v=G--UzTMvtzw" 26
        , Lesson "Criptografia e Segurança da Informação" "Criptografia Simétrica: Técnicas Clássicas: Substituição, Transposição e Rotor" "https://www.youtube.com/watch?v=w69FbXiiA-c" 50
        , Lesson "Criptografia e Segurança da Informação" "Criptografia Simétrica: Cifras de Bloco e Estrutura de Feistel" "https://www.youtube.com/watch?v=CPJCP8L-oNo" 55
        , Lesson "Criptografia e Segurança da Informação" "Criptografia Simétrica: DES (Parte 1): Estrutura Geral e Função F" "https://www.youtube.com/watch?v=vG0K2j9eZRU" 53
        , Lesson "Criptografia e Segurança da Informação" "Criptografia Simétrica: DES (Parte 2): Segurança, Decifragem e Princípios das Cifras de Bloco" "https://www.youtube.com/watch?v=B7jTXVCtX08" 32
        , Lesson "Criptografia e Segurança da Informação" "Criptografia Simétrica: AES (Parte 1): Histórico e Estrutura Básica" "https://www.youtube.com/watch?v=BxNBHs0mxns" 36
        , Lesson "Criptografia e Segurança da Informação" "Criptografia Simétrica: AES (Parte 2): Estrutura, Decifragem e Subchaves" "https://www.youtube.com/watch?v=4eXqr-w0PbU" 48
        , Lesson "Criptografia e Segurança da Informação" "Criptografia Simétrica: Modos de Cifra de Bloco: ECB, CBC e CFB" "https://www.youtube.com/watch?v=B2iZRg33jcA" 62
        , Lesson "Criptografia e Segurança da Informação" "Criptografia Assimétrica: Motivação, Princípios e Aplicações" "https://www.youtube.com/watch?v=MsoqnWQHtiM" 66
        , Lesson "Criptografia e Segurança da Informação" "Criptografia Assimétrica: RSA: Ideia e Descrição do Algoritmo" "https://www.youtube.com/watch?v=T6f1QH5lh6A" 65
        , Lesson "Criptografia e Segurança da Informação" "Funções de Hash Criptográficas: Ideia, Propriedades e Aplicações" "https://www.youtube.com/watch?v=nUAWSGy4_2E" 53
        , Lesson "Criptografia e Segurança da Informação" "Integridade, Autenticação e Não Repúdio: Funções Hash e MAC" "https://www.youtube.com/watch?v=2bdzy5M9H4Q" 42
        , Lesson "Criptografia e Segurança da Informação" "Infraestrutura de Chaves Públicas: Assinaturas Digitais e Certificados" "https://www.youtube.com/watch?v=lOnqq-H9VYI" 60
        , Lesson "Criptografia e Segurança da Informação" "Segurança na Camada de Transporte: SSL/TLS: Funcionamento e Protocolos" "https://www.youtube.com/watch?v=BFRLrfej9T0" 78
        ]
      )
    , ( "calculo-varias-variaveis"
      , [ Lesson "UNIVESP" "Aula 1 - Funções reais com valores vetoriais e curvas em Rn" "https://www.youtube.com/watch?v=BGRQtzMd0CY" 21
        , Lesson "UNIVESP" "Aula 2 - Funções reais com valores vetoriais" "https://www.youtube.com/watch?v=JXN9hLF1W3A" 23
        , Lesson "UNIVESP" "Aula 3 - Comprimento de arco e curvatura de uma curva" "https://www.youtube.com/watch?v=NcpjX0PIm7c" 26
        , Lesson "UNIVESP" "Aula 4 - Limites e Continuidade de Funções de Várias Variáveis com Valores Re" "https://www.youtube.com/watch?v=mcPWBJt08XM" 21
        , Lesson "UNIVESP" "Aula 5 - Limites e Continuidade de Funções de Várias Variáveis com Valores Re" "https://www.youtube.com/watch?v=m3DYHcwn9-4" 20
        , Lesson "UNIVESP" "Aula 6 - Derivadas Parciais de Funções de Várias Variáveis com Valores Reais" "https://www.youtube.com/watch?v=6_A6VNV-GiA" 19
        , Lesson "UNIVESP" "Aula 7 - Plano Tangente e Aproximação Linear" "https://www.youtube.com/watch?v=RRdNroVGdGU" 22
        , Lesson "UNIVESP" "Aula 8 - Regra da cadeia" "https://www.youtube.com/watch?v=qILe9VGy0Fw" 23
        , Lesson "UNIVESP" "Aula 9 - Derivada direcionada e vetor gradiente" "https://www.youtube.com/watch?v=WxDPItNIxdE" 25
        , Lesson "UNIVESP" "Aula 10 - Máximos e mínimos de funções reais de várias variáveis reais" "https://www.youtube.com/watch?v=wZsR9L9Enkg" 23
        , Lesson "UNIVESP" "Aula 11 - Multiplicadores de Lagrange" "https://www.youtube.com/watch?v=RuJHsfYPIg4" 24
        , Lesson "UNIVESP" "Aula 12 - Integrais duplas sobre retângulos: volumes" "https://www.youtube.com/watch?v=72EPlBkWs1s" 24
        , Lesson "UNIVESP" "Aula 13 - Integrais Iteradas e o Teorema de Fubini" "https://www.youtube.com/watch?v=y7meUg_p_WY" 19
        , Lesson "UNIVESP" "Aula 14 - Integrais duplas sobre regiões genéricas" "https://www.youtube.com/watch?v=-U6sepMMWZw" 19
        , Lesson "UNIVESP" "Aula 15 - Integrais duplas no sistema de coordenadas polares" "https://www.youtube.com/watch?v=pinYTq14afw" 22
        , Lesson "UNIVESP" "Aula 16 - Aplicações de Integrais Duplas" "https://www.youtube.com/watch?v=MEkKuM0ZsVA" 12
        , Lesson "UNIVESP" "Aula 17 - Integrais triplas" "https://www.youtube.com/watch?v=NDUD3a0T1dg" 23
        , Lesson "UNIVESP" "Aula 18 - Integrais triplas em coordenadas cilíndricas e esféricas" "https://www.youtube.com/watch?v=gmqsGla37z0" 23
        , Lesson "UNIVESP" "Aula 19 - Mudança de variáveis em integrais múltiplas" "https://www.youtube.com/watch?v=kbLDuhvGmzk" 25
        , Lesson "UNIVESP" "Aula 20 - Campos Vetoriais" "https://www.youtube.com/watch?v=1s7Fh86dOM0" 22
        , Lesson "UNIVESP" "Aula 21 - Integrais de Linha" "https://www.youtube.com/watch?v=WAgNalGNoc8" 23
        , Lesson "UNIVESP" "Aula 22 - Teorema Fundamental das Integrais de Linha" "https://www.youtube.com/watch?v=iRhuT1YflI0" 25
        , Lesson "UNIVESP" "Aula 23 - O Teorema de Green" "https://www.youtube.com/watch?v=_OC_yjX2MpM" 18
        , Lesson "UNIVESP" "Aula 24 - Rotacional e Divergência de um Campo Vetorial" "https://www.youtube.com/watch?v=yAEf3QQQ6bw" 26
        , Lesson "UNIVESP" "Aula 25 - Superfícies paramétricas" "https://www.youtube.com/watch?v=kJWZvWogVns" 18
        , Lesson "UNIVESP" "Aula 26 - Integrais de superfície" "https://www.youtube.com/watch?v=Oq7xjvXc7sY" 25
        , Lesson "UNIVESP" "Aula 27 - Teoremas de Stokes" "https://www.youtube.com/watch?v=dkZ9UntbdL8" 31
        , Lesson "UNIVESP" "Aula 28 - Teorema de divergência" "https://www.youtube.com/watch?v=FbaHinL0oHQ" 26
        ]
      )
    , ( "ciencia-de-dados"
      , [ Lesson "UNIVESP" "Introdução à Ciência de Dados" "https://www.youtube.com/watch?v=z6jbqkmshig" 23
        , Lesson "UNIVESP" "Ciência de Dados e a Indústria 4.0" "https://www.youtube.com/watch?v=mHKgXOJZgAw" 23
        , Lesson "UNIVESP" "Mercado Profissional para Ciência de Dados" "https://www.youtube.com/watch?v=NT8Ygf_Q1KQ" 21
        , Lesson "UNIVESP" "Jupyter Notebook e o Google Colab" "https://www.youtube.com/watch?v=ZC8bfSZLl80" 25
        , Lesson "UNIVESP" "Biblioteca NumPy" "https://www.youtube.com/watch?v=N0J4Cqn43t8" 30
        , Lesson "UNIVESP" "Biblioteca Pandas" "https://www.youtube.com/watch?v=zHlJY0xuu8M" 33
        , Lesson "UNIVESP" "Introdução às Bibliotecas Scikit-Learn, MatPlotLib e Seaborn" "https://www.youtube.com/watch?v=J4iwm0r2iwo" 26
        , Lesson "UNIVESP" "Introdução Web Scraping" "https://www.youtube.com/watch?v=WUOgfssS1cg" 21
        , Lesson "UNIVESP" "Arquivos" "https://www.youtube.com/watch?v=a8naV01S8ho" 27
        , Lesson "UNIVESP" "KDD e Análise de Dados" "https://www.youtube.com/watch?v=pNT304aI4uU" 29
        , Lesson "UNIVESP" "Preparação e Pré-Processamento de Dados - Parte 1" "https://www.youtube.com/watch?v=pbksL5cpeSk" 22
        , Lesson "UNIVESP" "Preparação e Pré-Processamento de Dados - Parte 2" "https://www.youtube.com/watch?v=8VwLb7M-5-g" 30
        , Lesson "UNIVESP" "Introdução à Machine Learning" "https://www.youtube.com/watch?v=tKx8E8pW0P0" 18
        , Lesson "UNIVESP" "Machine Learning: Ética e Privacidade" "https://www.youtube.com/watch?v=LkaAk5z12fU" 23
        , Lesson "UNIVESP" "Predição de Dados" "https://www.youtube.com/watch?v=wZ4XDI4PQ2E" 20
        , Lesson "UNIVESP" "Algoritmo KNN (K-Nearest Neighbors) e Avaliação de Modelos" "https://www.youtube.com/watch?v=4Dpf76AB9Js" 21
        , Lesson "UNIVESP" "Ciência de Dados na Prática - Projeto de Predição - Parte 1" "https://www.youtube.com/watch?v=KNs2FHvqjHc" 14
        , Lesson "UNIVESP" "Ciência de Dados na Prática - Projeto de Predição - Parte 2" "https://www.youtube.com/watch?v=DRFQYeyFu3c" 18
        , Lesson "UNIVESP" "Ciência de Dados na Prática - Projeto de Predição - Parte 3" "https://www.youtube.com/watch?v=o_DYoaC-wxA" 19
        ]
      )
    , ( "portugues-concursos"
      , [ Lesson "Português com Letícia" "Como estudar português do zero para concursos" "https://www.youtube.com/watch?v=zd8_NUqoZH4" 25
      , Lesson "Português com Letícia" "Fonética e fonologia" "https://www.youtube.com/watch?v=k0sM0Ovooo8" 21
      , Lesson "Português com Letícia" "Questão de fonética e fonologia (Cetrede)" "https://www.youtube.com/watch?v=HG67VSsvotM" 3
      , Lesson "Português com Letícia" "Superaula de fonética e fonologia (FGV, Fundatec e Ibade)" "https://www.youtube.com/watch?v=29ENwfkRr6Y" 51
      , Lesson "Português com Letícia" "Sílaba tônica" "https://www.youtube.com/watch?v=R7_Tv2Cr8HE" 8
      , Lesson "Português com Letícia" "Acentuação de oxítonas, paroxítonas e proparoxítonas" "https://www.youtube.com/watch?v=vmKggNWVvtU" 18
      , Lesson "Português com Letícia" "Questão do Cebraspe sobre crase, pronome relativo e acentuação" "https://www.youtube.com/watch?v=TEy0lqe6C7o" 14
      , Lesson "Português com Letícia" "Teste básico de português 1" "https://www.youtube.com/watch?v=yBjKjnHK-pA" 12
      , Lesson "Português com Letícia" "As 57 questões de português que mais caem em concursos" "https://www.youtube.com/watch?v=L5BoYEdd6Hg" 15
      , Lesson "Português com Letícia" "Hífen" "https://www.youtube.com/watch?v=UaYz46MpI3M" 16
      , Lesson "Português com Letícia" "Novo Acordo Ortográfico" "https://www.youtube.com/watch?v=qgR5kOpyIQc" 23
      , Lesson "Português com Letícia" "Teste de ortografia" "https://www.youtube.com/watch?v=Kxbb4YkOVrk" 13
      , Lesson "Português com Letícia" "Estrutura e formação de palavras" "https://www.youtube.com/watch?v=Gjv44CgF68Y" 23
      , Lesson "Português com Letícia" "Análise morfológica e análise sintática" "https://www.youtube.com/watch?v=MGT6BfJ19zI" 7
      , Lesson "Português com Letícia" "Artigos" "https://www.youtube.com/watch?v=Fs9JB8IZc74" 6
      , Lesson "Português com Letícia" "Pronome ou artigo (Avança SP)" "https://www.youtube.com/watch?v=hQpPm4O4F8k" 4
      , Lesson "Português com Letícia" "Substantivos" "https://www.youtube.com/watch?v=JWduxThfUOQ" 12
      , Lesson "Português com Letícia" "Plural dos substantivos compostos" "https://www.youtube.com/watch?v=0Ir5jOCIhgo" 12
      , Lesson "Português com Letícia" "Gênero dos substantivos" "https://www.youtube.com/watch?v=uZbIL_Xtlbc" 13
      , Lesson "Português com Letícia" "Adjetivos" "https://www.youtube.com/watch?v=_IbEwlfcVjI" 10
      , Lesson "Português com Letícia" "Adjetivos compostos" "https://www.youtube.com/watch?v=t-CZq6o4odw" 9
      , Lesson "Português com Letícia" "Pronomes" "https://www.youtube.com/watch?v=4LVbsP4v13c" 16
      , Lesson "Português com Letícia" "Pronomes relativos" "https://www.youtube.com/watch?v=70dyjrhTRKk" 17
      , Lesson "Português com Letícia" "Verbos" "https://www.youtube.com/watch?v=imQwvMrJ-Wg" 16
      , Lesson "Português com Letícia" "Questão de verbos (FCC)" "https://www.youtube.com/watch?v=xJcfo2N1Sr0" 8
      , Lesson "Português com Letícia" "Pretérito perfeito, imperfeito e mais-que-perfeito" "https://www.youtube.com/watch?v=5Gee-5FgPXo" 13
      , Lesson "Português com Letícia" "Futuro do presente e futuro do pretérito" "https://www.youtube.com/watch?v=7kFL8Thus-g" 11
      , Lesson "Português com Letícia" "Formação do imperativo" "https://www.youtube.com/watch?v=xwPJ42egbaQ" 15
      , Lesson "Português com Letícia" "Teste de imperativo" "https://www.youtube.com/watch?v=WY1-fc8nc94" 17
      , Lesson "Português com Letícia" "Advérbios" "https://www.youtube.com/watch?v=7Nx278kkuYE" 9
      , Lesson "Português com Letícia" "Preposições" "https://www.youtube.com/watch?v=Hv9J3HqejDM" 10
      , Lesson "Português com Letícia" "Conjunções" "https://www.youtube.com/watch?v=2Pk3W74Mh2o" 15
      , Lesson "Português com Letícia" "Questão de conjunções (Consulplan)" "https://www.youtube.com/watch?v=4QSsWy_FoSI" 4
      , Lesson "Português com Letícia" "Numerais" "https://www.youtube.com/watch?v=Rxo6xTWgZGI" 5
      , Lesson "Português com Letícia" "Interjeições" "https://www.youtube.com/watch?v=fCVBUAt71TA" 4
      , Lesson "Português com Letícia" "Questão de classes de palavras (Idecan)" "https://www.youtube.com/watch?v=GutwcpJW9CE" 3
      , Lesson "Português com Letícia" "Frase, oração e período" "https://www.youtube.com/watch?v=L-HyRNdfIhU" 13
      , Lesson "Português com Letícia" "Sujeito e predicado" "https://www.youtube.com/watch?v=zV1dJ2uPd8k" 10
      , Lesson "Português com Letícia" "Tipos de sujeito" "https://www.youtube.com/watch?v=nf500D6hHDc" 26
      , Lesson "Português com Letícia" "Questões de sujeito (Quadrix)" "https://www.youtube.com/watch?v=klmAGODZYNE" 14
      , Lesson "Português com Letícia" "Tipos de predicado" "https://www.youtube.com/watch?v=SBILjHB2lMs" 13
      , Lesson "Português com Letícia" "Predicado verbal, nominal e verbo-nominal" "https://www.youtube.com/watch?v=cXai9STatQg" 6
      , Lesson "Português com Letícia" "Transitividade verbal" "https://www.youtube.com/watch?v=DDrv95SEAsU" 18
      , Lesson "Português com Letícia" "Verbos de ligação" "https://www.youtube.com/watch?v=7lDPlidqHTk" 16
      , Lesson "Português com Letícia" "Predicativo e adjunto adnominal" "https://www.youtube.com/watch?v=ddHB0MO7SOw" 17
      , Lesson "Português com Letícia" "Questão de análise sintática" "https://www.youtube.com/watch?v=96OkElI7my8" 6
      , Lesson "Português com Letícia" "Objeto direto e objeto indireto" "https://www.youtube.com/watch?v=HsqM3NskCBc" 23
      , Lesson "Português com Letícia" "Complemento nominal" "https://www.youtube.com/watch?v=jLJqjODkEtc" 14
      , Lesson "Português com Letícia" "Adjuntos adnominais" "https://www.youtube.com/watch?v=EfzapVKp678" 12
      , Lesson "Português com Letícia" "Adjuntos adverbiais" "https://www.youtube.com/watch?v=Z8S0Bbax5Jo" 17
      , Lesson "Português com Letícia" "Sujeito, objeto, predicativo e adjunto nas provas" "https://www.youtube.com/watch?v=kxdQsSmMsHw" 4
      , Lesson "Português com Letícia" "Agente da passiva" "https://www.youtube.com/watch?v=pnHDAdm7toU" 6
      , Lesson "Português com Letícia" "Aposto" "https://www.youtube.com/watch?v=2M5CYYTcng0" 10
      , Lesson "Português com Letícia" "Vocativo" "https://www.youtube.com/watch?v=1dWUiHYDOOo" 8
      , Lesson "Português com Letícia" "Orações coordenadas e subordinadas" "https://www.youtube.com/watch?v=QBmeh_m26eQ" 10
      , Lesson "Português com Letícia" "Oração principal, coordenada e subordinada nas provas" "https://www.youtube.com/watch?v=JIlt83y0fTY" 6
      , Lesson "Português com Letícia" "Orações coordenadas sindéticas e assindéticas" "https://www.youtube.com/watch?v=3oO_ejhW7yM" 16
      , Lesson "Português com Letícia" "Orações subordinadas substantivas" "https://www.youtube.com/watch?v=3ut2uySWn9Y" 15
      , Lesson "Português com Letícia" "Orações subordinadas adjetivas restritivas e explicativas" "https://www.youtube.com/watch?v=CKNCaNvtanU" 17
      , Lesson "Português com Letícia" "Explicativas e restritivas nas provas" "https://www.youtube.com/watch?v=xCNLBDjY5L8" 9
      , Lesson "Português com Letícia" "Orações subordinadas adverbiais" "https://www.youtube.com/watch?v=ho4wV5ZbJBM" 14
      , Lesson "Português com Letícia" "Orações reduzidas" "https://www.youtube.com/watch?v=ZlRWfDVXgZM" 25
      , Lesson "Português com Letícia" "Concordância verbal" "https://www.youtube.com/watch?v=s2T9Ap2J7u0" 29
      , Lesson "Português com Letícia" "Questão de concordância (Cesgranrio)" "https://www.youtube.com/watch?v=J-NfOwSRQOE" 9
      , Lesson "Português com Letícia" "Concordância verbal com \"fui eu que fiz\"" "https://www.youtube.com/watch?v=-4DyA2VGwCU" 10
      , Lesson "Português com Letícia" "Concordância nominal" "https://www.youtube.com/watch?v=Ssb7v6KIYt8" 20
      , Lesson "Português com Letícia" "Regência verbal" "https://www.youtube.com/watch?v=oziOOkwah2E" 25
      , Lesson "Português com Letícia" "Regência nominal" "https://www.youtube.com/watch?v=ZGsd7O4Jge0" 14
      , Lesson "Português com Letícia" "Questão de regência (Vunesp)" "https://www.youtube.com/watch?v=w0Obi0g4gjo" 6
      , Lesson "Português com Letícia" "Vírgula" "https://www.youtube.com/watch?v=0Q6tIli7oJg" 20
      , Lesson "Português com Letícia" "Vírgula nos casos obrigatórios" "https://www.youtube.com/watch?v=zONGXynBdaY" 31
      , Lesson "Português com Letícia" "Questão de vírgula (Cebraspe)" "https://www.youtube.com/watch?v=IYpEqT4C2_c" 5
      , Lesson "Português com Letícia" "Ponto e vírgula" "https://www.youtube.com/watch?v=VSpcu-S2YDc" 8
      , Lesson "Português com Letícia" "Conotação e denotação" "https://www.youtube.com/watch?v=ujuLR31WhEM" 9
      , Lesson "Português com Letícia" "Figuras de linguagem 1" "https://www.youtube.com/watch?v=DZq92F2xg6c" 11
      , Lesson "Português com Letícia" "Figuras de linguagem 2" "https://www.youtube.com/watch?v=W57e0sdgbCU" 24
      , Lesson "Português com Letícia" "Figuras de linguagem 3" "https://www.youtube.com/watch?v=YS_573j9Vdo" 9
      , Lesson "Português com Letícia" "Questão de figuras de linguagem (Cetrede)" "https://www.youtube.com/watch?v=3-57jhkIt8Q" 3
      , Lesson "Português com Letícia" "Hiperônimos e hipônimos" "https://www.youtube.com/watch?v=rgMr3eZARoI" 7
      , Lesson "Português com Letícia" "Homônimos e parônimos" "https://www.youtube.com/watch?v=ioV6UHngoBU" 18
      , Lesson "Português com Letícia" "Crase" "https://www.youtube.com/watch?v=bOwq8PFHuKU" 26
      , Lesson "Português com Letícia" "Crase facultativa" "https://www.youtube.com/watch?v=5U1szfwblDA" 16
      , Lesson "Português com Letícia" "Crase do zero com questões" "https://www.youtube.com/watch?v=CmIwRP0EL8k" 96
      , Lesson "Português com Letícia" "Questão clássica de crase (Vunesp)" "https://www.youtube.com/watch?v=ieR3ANtWf_A" 7
      , Lesson "Português com Letícia" "Crase facultativa e obrigatória (Fundatec)" "https://www.youtube.com/watch?v=FIcoHhNUaHE" 9
      , Lesson "Português com Letícia" "Variação linguística" "https://www.youtube.com/watch?v=OWkrebsp8Ng" 12
      , Lesson "Português com Letícia" "Tipos e gêneros textuais" "https://www.youtube.com/watch?v=keri15mSleA" 11
      , Lesson "Português com Letícia" "Discurso direto, indireto e indireto livre" "https://www.youtube.com/watch?v=Z8v3Js8gfSA" 22
      , Lesson "Português com Letícia" "Coesão e coerência" "https://www.youtube.com/watch?v=cHcFDNkxpmQ" 20
      , Lesson "Português com Letícia" "Coesão nas provas da FGV" "https://www.youtube.com/watch?v=Auxofa-VboM" 13
      , Lesson "Português com Letícia" "Funções da linguagem" "https://www.youtube.com/watch?v=c4yBSJzIqmg" 16
      , Lesson "Português com Letícia" "Vozes verbais" "https://www.youtube.com/watch?v=6NmZ2B9F5ZA" 14
      , Lesson "Português com Letícia" "Questão de vozes verbais" "https://www.youtube.com/watch?v=4QIXDW0lQNY" 8
      , Lesson "Português com Letícia" "Colocação pronominal" "https://www.youtube.com/watch?v=baP8RkBYRNw" 24
      , Lesson "Português com Letícia" "Questões de crase, colocação pronominal e concordância" "https://www.youtube.com/watch?v=GiLyNU8OSfg" 16
      , Lesson "Português com Letícia" "Uso dos porquês" "https://www.youtube.com/watch?v=0mlxn9JJqww" 5
      , Lesson "Português com Letícia" "Questão dos porquês (FGV)" "https://www.youtube.com/watch?v=NeF6SJil8cs" 5
      , Lesson "Português com Letícia" "A palavra \"que\"" "https://www.youtube.com/watch?v=dpCmkvMuBZI" 17
      , Lesson "Português com Letícia" "A palavra \"se\"" "https://www.youtube.com/watch?v=Ww_1aBrhfYQ" 26
      , Lesson "Português com Letícia" "Teste avançado de português" "https://www.youtube.com/watch?v=fybpD5bm2Ks" 17
        ]
      )
    , ( "raciocinio-logico"
      , [ Lesson "Bizutemática" "Aula 01 - Proposições Lógicas. Aprenda do Zero" "https://www.youtube.com/watch?v=Zdh0HQsiin0" 10
      , Lesson "Bizutemática" "Aula 02 - Sentenças Abertas. Como Identificar" "https://www.youtube.com/watch?v=mQdoEylx8_A" 11
      , Lesson "Bizutemática" "Aula 03 - Proposição Simples e Composta. Aprenda a Diferença" "https://www.youtube.com/watch?v=1IoJ52LBh3s" 10
      , Lesson "Bizutemática" "Aula 04 - Proposição Simples e Composta. Exemplos Comentados" "https://www.youtube.com/watch?v=m7D02sjEtTo" 10
      , Lesson "Bizutemática" "Aula 05 - Conectivos Lógicos. Entenda Cada Operação" "https://www.youtube.com/watch?v=b3pItOSq9QE" 11
      , Lesson "Bizutemática" "Aula 06 - Conectivos Lógicos. Questões Comentadas 01" "https://www.youtube.com/watch?v=_0ciXKeQ_Uk" 10
      , Lesson "Bizutemática" "Aula 07 - Conectivos Lógicos. Questões Comentadas 02" "https://www.youtube.com/watch?v=SvlRCCoL5HM" 10
      , Lesson "Bizutemática" "Aula 08 - Conectivos Lógicos. Questões Comentadas 03" "https://www.youtube.com/watch?v=tb6rkYN4PEc" 11
      , Lesson "Bizutemática" "Aula 09 - Conectivos Lógicos. Questões Comentadas 04" "https://www.youtube.com/watch?v=NdgAFEK7egY" 11
      , Lesson "Bizutemática" "Aula 10 - Tabela-Verdade. Como Calcular o Número de Linhas" "https://www.youtube.com/watch?v=tAHkOEo8M9k" 9
      , Lesson "Bizutemática" "Aula 11 - Tabela-Verdade com 2 Proposições. Como Montar" "https://www.youtube.com/watch?v=l59ZiNrxKIA" 9
      , Lesson "Bizutemática" "Aula 12 - Tabela-Verdade com 3 Proposições. Como Montar" "https://www.youtube.com/watch?v=2BD6k-Yvi9k" 10
      , Lesson "Bizutemática" "Aula 13 - Tabela-Verdade. Questões Comentadas Passo a Passo" "https://www.youtube.com/watch?v=3_PqCFUu_d0" 11
      , Lesson "Bizutemática" "Aula 14 - Tautologia, Contradição e Contingência. Teoria, Exemplos e Questões" "https://www.youtube.com/watch?v=oGpootHEeQw" 16
      , Lesson "Bizutemática" "Aula 15 - Leis de Morgan. Negação da Conjunção e da Disjunção" "https://www.youtube.com/watch?v=DVit1OLGdoc" 11
      , Lesson "Bizutemática" "Aula 16 - Negação da Condicional. Regra do MANÉ + Questões" "https://www.youtube.com/watch?v=q-tQEF9btpo" 13
      , Lesson "Bizutemática" "Aula 17 - Negação da Disjunção Exclusiva e da Bicondicional" "https://www.youtube.com/watch?v=SJHXeqiHWR0" 13
      , Lesson "Bizutemática" "Aula 18 - Negação dos Quantificadores e Lógica de Primeira Ordem" "https://www.youtube.com/watch?v=1FhPUr1InQk" 12
      , Lesson "Bizutemática" "Aula 19 - Equivalência Lógica. Regra do Neymar e Regra do Nenê" "https://www.youtube.com/watch?v=lAXzJAzSUGg" 18
      , Lesson "Bizutemática" "Aula 20 - Equivalência da Disjunção. Macete NEMA + Regra do NENÊ" "https://www.youtube.com/watch?v=baKsXjNLqb8" 11
      , Lesson "Bizutemática" "Aula 21 - Diagramas Lógicos. Proposições Quantificadas + 5 Questões de Concurso" "https://www.youtube.com/watch?v=jrJvWcuEeTU" 18
      , Lesson "Bizutemática" "Aula 22 - Inferência Lógica. Método das Premissas Verdadeiras + Questões" "https://www.youtube.com/watch?v=hpHQkwoipnE" 17
      , Lesson "Bizutemática" "Aula 23 - Inferência Lógica. Método da Conclusão Falsa + Questão de Concurso" "https://www.youtube.com/watch?v=tEINOqiiXj4" 14
      , Lesson "Bizutemática" "Aula 24 - Relações Arbitrárias. Associação Lógica com Tabela + Questões" "https://www.youtube.com/watch?v=fDqgrcryumE" 15
      , Lesson "Bizutemática" "Aula 25 - Verdades ou Mentiras. Contradição, Tentativa e Erro + Questões" "https://www.youtube.com/watch?v=nBbG3W19OBM" 17
      , Lesson "Bizutemática" "Aula 26 - Orientação Espacial. Conceito, Tabela Auxiliar e Questões de Concurso" "https://www.youtube.com/watch?v=R79Vk6mrT40" 15
      , Lesson "Bizutemática" "Aula 27 - Sequências Lógicas. Como Identificar o Padrão" "https://www.youtube.com/watch?v=PSGobVIaQWI" 20
      , Lesson "Bizutemática" "Aula 28 - Sequências Cíclicas e Orientação Temporal. Aprenda do Zero" "https://www.youtube.com/watch?v=ZbYR3oFPVVE" 16
      , Lesson "Bizutemática" "Aula 29 - Sequências Cíclicas e Orientação Temporal. Questões de Concursos" "https://www.youtube.com/watch?v=JjTmWkZ5UBY" 10
      , Lesson "Bizutemática" "Aula 30 - Problemas Lógicos e Raciocínio Matemático" "https://www.youtube.com/watch?v=qvRNUJhT0es" 18
        ]
      )
    , ( "matematica-concursos"
      , [ Lesson "Escola de Concursados" "Aula 01 - Números Inteiros e Decimais" "https://www.youtube.com/watch?v=yHQqRb7YMsE" 87
      , Lesson "Escola de Concursados" "Aula 02 - Frações e suas propriedades" "https://www.youtube.com/watch?v=gp6PEQpfdTw" 65
      , Lesson "Escola de Concursados" "Aula 03 - Frações (Simplificação e Comparação)" "https://www.youtube.com/watch?v=1RSZ5SwV3XU" 97
      , Lesson "Escola de Concursados" "Aula 04 - Operações com Frações" "https://www.youtube.com/watch?v=483ErtDlc0o" 62
      , Lesson "Escola de Concursados" "Aula 05 - Exercícios de Frações" "https://www.youtube.com/watch?v=TikE0PX0dUQ" 32
      , Lesson "Escola de Concursados" "Aula 06 - Revisão de Frações e Decimais (exercícios)" "https://www.youtube.com/watch?v=_PBhEm1EDNc" 64
      , Lesson "Escola de Concursados" "Aula 07 - Porcentagem" "https://www.youtube.com/watch?v=3BBXXQcGDSE" 74
      , Lesson "Escola de Concursados" "Aula 08 - Exercícios de Porcentagem" "https://www.youtube.com/watch?v=4ZBVz3bweBM" 67
      , Lesson "Escola de Concursados" "Aula 09 - Exercícios de revisão (tudo até aqui)" "https://www.youtube.com/watch?v=fQEB-POR3gg" 84
      , Lesson "Escola de Concursados" "Aula 10 - Aumentos e descontos usando decimais" "https://www.youtube.com/watch?v=_tb29DoO3WQ" 57
      , Lesson "Escola de Concursados" "Aula 11 - Razão e Proporção" "https://www.youtube.com/watch?v=VMuFOQL6aRA" 69
      , Lesson "Escola de Concursados" "Aula 12 - Grandezas Diretamente e Inversamente Proporcionais" "https://www.youtube.com/watch?v=sjM1WWPPh_8" 59
      , Lesson "Escola de Concursados" "Aula 13 - Regra de Três Simples" "https://www.youtube.com/watch?v=eiyfrPJkRKE" 70
      , Lesson "Escola de Concursados" "Aula 14 - Exercícios de Regra de Três Simples" "https://www.youtube.com/watch?v=8fRhmeeiQ8E" 57
      , Lesson "Escola de Concursados" "Aula 15 - Regra de Três Composta" "https://www.youtube.com/watch?v=zSGSC47h0xU" 77
      , Lesson "Escola de Concursados" "Aula 16 - Exercícios de Regra de Três Composta" "https://www.youtube.com/watch?v=z7eaeoVljxA" 71
      , Lesson "Escola de Concursados" "Aula 17 - Potenciação" "https://www.youtube.com/watch?v=Al6K9PHScEE" 67
      , Lesson "Escola de Concursados" "Aula 18 - Propriedades de Potenciação" "https://www.youtube.com/watch?v=pwobZsnjHGs" 63
      , Lesson "Escola de Concursados" "Aula 19 - Exercícios de Potenciação" "https://www.youtube.com/watch?v=HjImoGcfWzg" 60
      , Lesson "Escola de Concursados" "Aula 20 - Expoente zero e expoente negativo (teoria + exercícios)" "https://www.youtube.com/watch?v=DHTVbj-PIEI" 34
      , Lesson "Escola de Concursados" "Aula 21 - Revisão geral da matéria toda" "https://www.youtube.com/watch?v=9sejJzD1TOE" 69
      , Lesson "Escola de Concursados" "Aula 22 - Revisão geral, Fatoração e MMC" "https://www.youtube.com/watch?v=4oaPD9FVJ84" 59
      , Lesson "Escola de Concursados" "Aula 23 - Exercícios de MMC (mínimo múltiplo comum)" "https://www.youtube.com/watch?v=56nzoJO3bjw" 59
      , Lesson "Escola de Concursados" "Aula 24 - MDC (máximo divisor comum)" "https://www.youtube.com/watch?v=VvPqo7D2cl8" 66
      , Lesson "Escola de Concursados" "Aula 25 - Questões de MMC e MDC" "https://www.youtube.com/watch?v=wjlMbs_FRDo" 77
      , Lesson "Escola de Concursados" "Aula 26 - Juros começando do zero" "https://www.youtube.com/watch?v=oRajbUrQ0Co" 63
      , Lesson "Escola de Concursados" "Aula 27 - Juros compostos" "https://www.youtube.com/watch?v=n2M9y_mJHmM" 67
      , Lesson "Escola de Concursados" "Aula 28 - Revisão de juros simples e compostos com questões" "https://www.youtube.com/watch?v=9WICrK-DeHQ" 54
      , Lesson "Escola de Concursados" "Aula 29 - Média aritmética simples" "https://www.youtube.com/watch?v=aDp3c4mmvXU" 59
      , Lesson "Escola de Concursados" "Aula 30 - Exercícios de média aritmética simples e ponderada" "https://www.youtube.com/watch?v=0h8TdxZtGuE" 59
      , Lesson "Escola de Concursados" "Aula 31 - Unidades de medida (comprimento, massa, capacidade e tempo)" "https://www.youtube.com/watch?v=zBUDgUMcsI4" 64
      , Lesson "Escola de Concursados" "Aula 32 - Questões de unidades de medida" "https://www.youtube.com/watch?v=c9okuHb3IFc" 81
      , Lesson "Escola de Concursados" "Aula 33 - Perímetro, área e volume começando do zero" "https://www.youtube.com/watch?v=fRqvx7TT6BQ" 65
      , Lesson "Escola de Concursados" "Aula 34 - Questões de conversão de medidas (com o hectare)" "https://www.youtube.com/watch?v=EQpYHQxMJ8k" 69
      , Lesson "Escola de Concursados" "Aula 35 - Questões da Cesgranrio de números e porcentagem" "https://www.youtube.com/watch?v=HJSgJphYS5k" 66
      , Lesson "Escola de Concursados" "Aula 36 - Equação do 1º grau do zero com questões" "https://www.youtube.com/watch?v=pTKyKpAlhkg" 79
      , Lesson "Escola de Concursados" "Aula 37 - Problemas com equação do 1º grau (só questões)" "https://www.youtube.com/watch?v=nDsgYxA5-AA" 61
        ]
      )
    , ( "informatica-concursos"
      , [ Lesson "Clica ali!" "Noções de informática do zero" "https://www.youtube.com/watch?v=A0J6w1dRK60" 3
        , Lesson "Clica ali!" "Hardware e software, placa-mãe" "https://www.youtube.com/watch?v=o1JMBCs21d0" 19
        , Lesson "Clica ali!" "Conceitos de hardware e software" "https://www.youtube.com/watch?v=KSVBfoCdH5Q" 3
        , Lesson "Clica ali!" "Teclado do computador explicado" "https://www.youtube.com/watch?v=5VfndAbj0i0" 16
        , Lesson "Clica ali!" "Bit e byte, armazenamento e representação de dados" "https://www.youtube.com/watch?v=n1CJjhq2mWQ" 10
        , Lesson "Clica ali!" "Hierarquia de memória e arquitetura básica" "https://www.youtube.com/watch?v=6Scj_3jVlhE" 21
        , Lesson "Clica ali!" "Como funciona a memória principal" "https://www.youtube.com/watch?v=HY_Nj0GVb2A" 15
        , Lesson "Clica ali!" "Memória secundária e dispositivos de armazenamento" "https://www.youtube.com/watch?v=sxivqSzOEas" 13
        , Lesson "Clica ali!" "Componentes da placa-mãe" "https://www.youtube.com/watch?v=kmjee9BYZNc" 15
        , Lesson "Clica ali!" "O que é BIOS" "https://www.youtube.com/watch?v=RTqB_3LTeSY" 5
        , Lesson "Clica ali!" "Windows 11, o que você precisa saber" "https://www.youtube.com/watch?v=BaeNB85PWMk" 16
        , Lesson "Clica ali!" "Windows 11 Aula 2 - Pastas e propriedades de arquivos" "https://www.youtube.com/watch?v=ofrv-tLqUUU" 16
        , Lesson "Clica ali!" "Windows 11 Aula 4 - Noções de sistema operacional" "https://www.youtube.com/watch?v=PKHPrQ8iH1k" 20
        , Lesson "Clica ali!" "Windows 11 Aula 5 - Noções de sistema operacional" "https://www.youtube.com/watch?v=d1WBd48gPpk" 14
        , Lesson "Clica ali!" "Windows 11 Aula 6 - Manipulação de arquivos e pastas" "https://www.youtube.com/watch?v=GYu1aWwL9K8" 17
        , Lesson "Clica ali!" "Windows 11 Aula 7 - Área de transferência" "https://www.youtube.com/watch?v=p7FAhlM3UgQ" 14
        , Lesson "Clica ali!" "Windows 11 Aula 8 - Uso dos menus" "https://www.youtube.com/watch?v=zgcMd79w5fw" 30
        , Lesson "Clica ali!" "Windows 11 Aula 9 - Programas e aplicativos" "https://www.youtube.com/watch?v=DpFSnHTZk_s" 19
        , Lesson "Clica ali!" "Windows 11 Aula 10 - Programas e aplicativos" "https://www.youtube.com/watch?v=YAEDe0l3YwQ" 15
        , Lesson "Clica ali!" "Windows 11 Aula 11 - Programas e aplicativos" "https://www.youtube.com/watch?v=njdJpUJ_0DA" 13
        , Lesson "Clica ali!" "Windows 11 Aula 12 - Programas e aplicativos" "https://www.youtube.com/watch?v=Pxftes8OfyI" 14
        , Lesson "Clica ali!" "Windows 11 Aula 13 - Programas e aplicativos" "https://www.youtube.com/watch?v=Jt7ekLWLStg" 11
        , Lesson "Clica ali!" "Windows 11 Aula 14 - Programas e aplicativos" "https://www.youtube.com/watch?v=oJ3fjHCYbdw" 13
        , Lesson "Clica ali!" "Windows 11 Aula 15 - Programas e aplicativos" "https://www.youtube.com/watch?v=JVdBYKWjMZo" 10
        , Lesson "Clica ali!" "Windows 11 Aula 16 - Programas e aplicativos" "https://www.youtube.com/watch?v=wPwDecOS-ls" 21
        , Lesson "Clica ali!" "Windows 11 Aula 17 - Programas e aplicativos" "https://www.youtube.com/watch?v=pJE3LkwuFIo" 29
        , Lesson "Clica ali!" "Windows 11 Aula 18 - Programas e aplicativos" "https://www.youtube.com/watch?v=5YCE6_J5c_0" 18
        , Lesson "Clica ali!" "Windows 11 Aula 19 - Programas e aplicativos" "https://www.youtube.com/watch?v=aymYlgUueU4" 16
        , Lesson "Clica ali!" "Windows 11 Aula 20 - Programas e aplicativos" "https://www.youtube.com/watch?v=yEjWJwoAXbw" 14
        , Lesson "Clica ali!" "Windows 11 Aula 21 - Programas e aplicativos" "https://www.youtube.com/watch?v=SsW4RHhRGig" 11
        , Lesson "Clica ali!" "Windows 11 Aula 22 - Programas e aplicativos" "https://www.youtube.com/watch?v=Dd463vit3S0" 18
        , Lesson "Clica ali!" "Windows 11 Aula 23 - Programas e aplicativos" "https://www.youtube.com/watch?v=psBkmwnrR1o" 11
        , Lesson "Clica ali!" "Windows 11 Aula 24 - Programas e aplicativos" "https://www.youtube.com/watch?v=jfEsEFU92fE" 18
        , Lesson "Clica ali!" "Windows 11 Aula 25 - Programas e aplicativos" "https://www.youtube.com/watch?v=v9rqYyKmgIE" 18
        , Lesson "Clica ali!" "Windows 11 Aula 26 - Programas e aplicativos" "https://www.youtube.com/watch?v=8pU25SQKqzM" 23
        , Lesson "Clica ali!" "Windows 11 Aula 27 - Programas e aplicativos" "https://www.youtube.com/watch?v=66vPnWjZYw8" 26
        , Lesson "Clica ali!" "Atalhos do Windows" "https://www.youtube.com/watch?v=FBiERIfOCaY" 12
        , Lesson "Clica ali!" "Tipos de backup" "https://www.youtube.com/watch?v=jE704qVAeWY" 10
        , Lesson "Clica ali!" "Tecnologias e ferramentas multimídia" "https://www.youtube.com/watch?v=QdmAZaqOzic" 7
        , Lesson "Clica ali!" "Redes sociais" "https://www.youtube.com/watch?v=ctmUn9-hHAU" 6
        , Lesson "Clica ali!" "Ferramentas de produtividade e trabalho a distância" "https://www.youtube.com/watch?v=aiSeX9rupgc" 7
        , Lesson "Clica ali!" "Tipos de redes de computadores" "https://www.youtube.com/watch?v=dE1auM8TWq8" 15
        , Lesson "Clica ali!" "Hub, switch, conversor de mídia, roteador e modem" "https://www.youtube.com/watch?v=tH1ru2WtQ8s" 18
        , Lesson "Clica ali!" "Internet e aplicativos" "https://www.youtube.com/watch?v=jxrVeAwnRsA" 14
        , Lesson "Clica ali!" "Conceitos de intranet" "https://www.youtube.com/watch?v=UB_YHW7FrLs" 6
        , Lesson "Clica ali!" "Fundamentos de comunicação de dados" "https://www.youtube.com/watch?v=BnM4JT2sBAE" 10
        , Lesson "Clica ali!" "Meios de transmissão não guiados" "https://www.youtube.com/watch?v=9Sk4wLPYLl8" 24
        , Lesson "Clica ali!" "Meios físicos de transmissão de dados" "https://www.youtube.com/watch?v=Vui3ByfDupA" 11
        , Lesson "Clica ali!" "Meios físicos de transmissão, fibra óptica" "https://www.youtube.com/watch?v=bJRonAkGfqQ" 15
        , Lesson "Clica ali!" "Protocolos de rede que mais caem" "https://www.youtube.com/watch?v=9cRDzj22erk" 10
        , Lesson "Clica ali!" "Segurança da informação para concursos" "https://www.youtube.com/watch?v=3Yp630RlgSQ" 24
        , Lesson "Clica ali!" "Ameaças virtuais" "https://www.youtube.com/watch?v=O0mpWm0p45g" 20
        , Lesson "Clica ali!" "Prevenção e reação a riscos cibernéticos" "https://www.youtube.com/watch?v=6wVmB_wkkws" 13
        , Lesson "Clica ali!" "Assinatura digital e certificado digital" "https://www.youtube.com/watch?v=75pSHO1MRrI" 6
        , Lesson "Clica ali!" "Hardening" "https://www.youtube.com/watch?v=OnFn0-ns3kg" 30
        , Lesson "Clica ali!" "Phishing, pharming, sniffing e DoS" "https://www.youtube.com/watch?v=aLsM2Qzj2hM" 8
        , Lesson "Clica ali!" "Antimalware" "https://www.youtube.com/watch?v=gC1UYKI4txQ" 7
        , Lesson "Clica ali!" "Firewall" "https://www.youtube.com/watch?v=pvslakPYtDo" 5
        , Lesson "Clica ali!" "Malware, spyware e adware" "https://www.youtube.com/watch?v=qN9rdEu2hco" 21
        , Lesson "Clica ali!" "Correio eletrônico" "https://www.youtube.com/watch?v=ifs_dxTxAWo" 25
        , Lesson "Clica ali!" "Busca e pesquisa na web" "https://www.youtube.com/watch?v=7pdY59Tv6B0" 19
        , Lesson "Clica ali!" "Microsoft Edge" "https://www.youtube.com/watch?v=877ir1Vg9mE" 15
        , Lesson "Clica ali!" "Navegadores Edge e Firefox, parte 1" "https://www.youtube.com/watch?v=NckG6mhobHw" 29
        , Lesson "Clica ali!" "Navegadores Edge e Firefox, parte 2" "https://www.youtube.com/watch?v=Xg5xxaXp1p0" 21
        , Lesson "Clica ali!" "Navegadores Edge e Firefox, parte 3" "https://www.youtube.com/watch?v=_mxJImF9OqQ" 13
        , Lesson "Clica ali!" "Grupos de discussão, fóruns e wikis" "https://www.youtube.com/watch?v=lxzrpMyos8Y" 4
        , Lesson "Clica ali!" "Windows 11 Aula 28 - Programas e aplicativos" "https://www.youtube.com/watch?v=mHgGZhiMt5Y" 16
        , Lesson "Clica ali!" "Windows 11 Aula 29 - Programas e aplicativos" "https://www.youtube.com/watch?v=pRXvFzpUr3w" 15
        , Lesson "Clica ali!" "Windows 11 Aula 30 - Programas e aplicativos" "https://www.youtube.com/watch?v=Sv3Z0JJRkmE" 11
        , Lesson "Clica ali!" "Word Aula 1 - Primeiros passos" "https://www.youtube.com/watch?v=pv5DWHGFBfk" 19
        , Lesson "Clica ali!" "Word Aula 2 - Bordas, sombreamento e limpeza de formatação" "https://www.youtube.com/watch?v=atKO9ubqhjw" 16
        , Lesson "Clica ali!" "Word Aula 3 - O que cai no Office 365" "https://www.youtube.com/watch?v=opZjg9hY-eQ" 14
        , Lesson "Clica ali!" "Word Aula 4 - Dominando o Word 365" "https://www.youtube.com/watch?v=VxoidZNXMWg" 16
        , Lesson "Clica ali!" "Word Aula 5" "https://www.youtube.com/watch?v=AXn1vuMF1Yw" 12
        , Lesson "Clica ali!" "Word Aula 6" "https://www.youtube.com/watch?v=6AoUTZn1wPs" 14
        , Lesson "Clica ali!" "Word Aula 7" "https://www.youtube.com/watch?v=nH_M5gBYAvY" 11
        , Lesson "Clica ali!" "Word Aula 8" "https://www.youtube.com/watch?v=JXl26JDNQsk" 12
        , Lesson "Clica ali!" "Word Aula 9" "https://www.youtube.com/watch?v=r65TorBzyUo" 13
        , Lesson "Clica ali!" "Word Aula 10" "https://www.youtube.com/watch?v=oDJ66a89GYU" 11
        , Lesson "Clica ali!" "Excel Aula 1 - O que mais cai em prova" "https://www.youtube.com/watch?v=Q7bsk0Ho8C8" 22
        , Lesson "Clica ali!" "Excel Aula 2 - Médias e mesclar células" "https://www.youtube.com/watch?v=NDqv7W27gr4" 19
        , Lesson "Clica ali!" "Excel Aula 3" "https://www.youtube.com/watch?v=IrwIIXfvdAM" 11
        , Lesson "Clica ali!" "Excel Aula 4" "https://www.youtube.com/watch?v=DWZuoKfspeM" 11
        , Lesson "Clica ali!" "Excel Aula 5" "https://www.youtube.com/watch?v=1lY4k3OehE4" 18
        , Lesson "Clica ali!" "Excel Aula 6" "https://www.youtube.com/watch?v=vwzGbXwmTVo" 16
        , Lesson "Clica ali!" "Excel Aula 7" "https://www.youtube.com/watch?v=EjbY_F-MSlU" 14
        , Lesson "Clica ali!" "Excel Aula 8" "https://www.youtube.com/watch?v=gad26wxGp6k" 9
        , Lesson "Clica ali!" "Excel Aula 9" "https://www.youtube.com/watch?v=avdtmmCo7po" 12
        , Lesson "Clica ali!" "Excel Aula 10" "https://www.youtube.com/watch?v=OOlqbdvaqUo" 9
        , Lesson "Clica ali!" "Questões Vunesp de atalhos, parte 1" "https://www.youtube.com/watch?v=ZZeEtuYI5eA" 10
        , Lesson "Clica ali!" "Excel Aula 11" "https://www.youtube.com/watch?v=On_3rXZAVHY" 10
        , Lesson "Clica ali!" "Excel Aula 12" "https://www.youtube.com/watch?v=VqXP12VPmSA" 11
        , Lesson "Clica ali!" "Questões Vunesp de atalhos, parte 2" "https://www.youtube.com/watch?v=HMUkZ7Mhz-Y" 22
        , Lesson "Clica ali!" "Excel Aula 13" "https://www.youtube.com/watch?v=pazdgkxsB08" 6
        , Lesson "Clica ali!" "Proteção elétrica para computadores" "https://www.youtube.com/watch?v=HktJFfxLMlQ" 11
        , Lesson "Clica ali!" "Extensões de arquivos" "https://www.youtube.com/watch?v=aN8xbZvEerc" 21
        , Lesson "Clica ali!" "Extensões de arquivos de texto" "https://www.youtube.com/watch?v=yVbqEsMfOgo" 23
        , Lesson "Clica ali!" "Extensões de arquivos de imagem" "https://www.youtube.com/watch?v=CNOGBwRMMhA" 18
        , Lesson "Clica ali!" "Extensões de arquivos de áudio" "https://www.youtube.com/watch?v=FLkNuDI2Ce0" 12
        , Lesson "Clica ali!" "Extensões de arquivos de vídeo" "https://www.youtube.com/watch?v=ZYdjanla6Dc" 7
        , Lesson "Clica ali!" "Extensões de arquivos executáveis e do sistema" "https://www.youtube.com/watch?v=I6DGAuk98xw" 16
        , Lesson "Clica ali!" "Revisão de extensões de arquivos" "https://www.youtube.com/watch?v=iwmAQ7Ok3Q4" 14
        , Lesson "Clica ali!" "PowerPoint, o que cai na prova" "https://www.youtube.com/watch?v=5phf_q7yuQ4" 14
        , Lesson "Clica ali!" "Periféricos de entrada e saída" "https://www.youtube.com/watch?v=kLO3wvDAUbY" 24
        , Lesson "Clica ali!" "Questões comentadas" "https://www.youtube.com/watch?v=P9ZQdPLLdOk" 63
        , Lesson "Clica ali!" "Revisão de hardware e software" "https://www.youtube.com/watch?v=y5OzE5vRlL8" 36
        , Lesson "Clica ali!" "SSH e IMAP na prática" "https://www.youtube.com/watch?v=O2F3lSFxrAU" 15
        ]
      )
    , ( "direito-constitucional"
      , [ Lesson "TecConcursos" "01.01.01 - Teoria Geral do Direito Constitucional (parte 1)" "https://www.youtube.com/watch?v=ax-rtedhRZ4" 27
        , Lesson "TecConcursos" "01.01.01 - Teoria Geral do Direito Constitucional (parte 2)" "https://www.youtube.com/watch?v=mBdMLsRCzZE" 14
        , Lesson "TecConcursos" "01.01.02 - Formas de Estado e de Governo" "https://www.youtube.com/watch?v=yy7M-G5gytE" 45
        , Lesson "TecConcursos" "01.01.03 - Constitucionalismo e Neoconstitucionalismo" "https://www.youtube.com/watch?v=tMevjJI-u8Q" 56
        , Lesson "TecConcursos" "01.01.04 - Princípios Constitucionais Sensíveis" "https://www.youtube.com/watch?v=9OfLv6Rr4Po" 24
        , Lesson "TecConcursos" "01.01.05 - Histórico das Constituições no Brasil (parte 1)" "https://www.youtube.com/watch?v=33HKChavjgw" 26
        , Lesson "TecConcursos" "01.01.05 - Histórico das Constituições no Brasil (parte 2)" "https://www.youtube.com/watch?v=xot1VM0ETfg" 23
        , Lesson "TecConcursos" "01.02 - Conceito, estrutura, supremacia das Constituições." "https://www.youtube.com/watch?v=iiBRnZGQ94E" 30
        , Lesson "TecConcursos" "01.02 - Classificação das Constituições (parte 1)" "https://www.youtube.com/watch?v=1Zm7bhBNumE" 30
        , Lesson "TecConcursos" "01.02 - Classificação das Constituições (parte 2)" "https://www.youtube.com/watch?v=IdtQICOlKfU" 18
        , Lesson "TecConcursos" "01.03 - Eficácia das Normas Constitucionais" "https://www.youtube.com/watch?v=Dh2k15hiP0I" 31
        , Lesson "TecConcursos" "01.04 - Poder Constituinte" "https://www.youtube.com/watch?v=FZYMxJ6CeMQ" 31
        , Lesson "TecConcursos" "01.05 - Aplicação das Normas Constitucionais no Tempo" "https://www.youtube.com/watch?v=py7CWXucwAk" 28
        , Lesson "TecConcursos" "01.06 - Métodos e princípios de interpretação das normas constitucionais (parte 1)" "https://www.youtube.com/watch?v=z4OVU_BBIOE" 32
        , Lesson "TecConcursos" "01.06 - Métodos e princípios de interpretação das normas constitucionais (parte 2)" "https://www.youtube.com/watch?v=KjKblHJvzaA" 25
        , Lesson "TecConcursos" "02 - Princípios Fundamentais da Constituição art. 1º a 4º da CF/1988" "https://www.youtube.com/watch?v=Od6WAj4LWbI" 26
        , Lesson "TecConcursos" "03.01 - Dos Direitos e Garantias Fundamentais. Introdução" "https://www.youtube.com/watch?v=tUBJRg7tZG8" 27
        , Lesson "TecConcursos" "03.02 - Gerações de Direitos Fundamentais" "https://www.youtube.com/watch?v=lRwzCfBROCw" 26
        , Lesson "TecConcursos" "03.03 - Direitos e Deveres Individuais e Coletivos (parte 1)" "https://www.youtube.com/watch?v=x7B3Khb23AM" 29
        , Lesson "TecConcursos" "03.03 - Direitos e Deveres Individuais e Coletivos (parte 2)" "https://www.youtube.com/watch?v=S22MCyGQJ48" 18
        , Lesson "TecConcursos" "03.03 - Direitos e Deveres Individuais e Coletivos (parte 3)" "https://www.youtube.com/watch?v=5AMRdcVKNhw" 34
        , Lesson "TecConcursos" "03.03 - Direitos e Deveres Individuais e Coletivos (parte 4)" "https://www.youtube.com/watch?v=q1F3J9Z9Qtk" 32
        , Lesson "TecConcursos" "03.03 - Direitos e Deveres Individuais e Coletivos (parte 5)" "https://www.youtube.com/watch?v=rYAvpWKq6pA" 36
        , Lesson "TecConcursos" "03.04.01 - Introdução aos Remédios Constitucionais. Habeas Corpus" "https://www.youtube.com/watch?v=rNx-mvw7RTQ" 28
        , Lesson "TecConcursos" "03.04.02 - Mandado de Segurança Coletiva e Individual" "https://www.youtube.com/watch?v=QKt0IZgBwr4" 29
        , Lesson "TecConcursos" "03.04.03 - Mandado de Injunção" "https://www.youtube.com/watch?v=N8NC--4LIbg" 19
        , Lesson "TecConcursos" "03.04.04 - Habeas Data" "https://www.youtube.com/watch?v=FxaYVREHSFc" 11
        , Lesson "TecConcursos" "03.04.05 - Ação Popular" "https://www.youtube.com/watch?v=a2oimOIFnkc" 14
        , Lesson "TecConcursos" "03.05.01 - Direitos Sociais e dos Trabalhadores arts. 6º e 7º" "https://www.youtube.com/watch?v=cDGqzK-mdKk" 22
        , Lesson "TecConcursos" "03.06.01 - Introdução. Espécies de nacionalidade" "https://www.youtube.com/watch?v=z0S0vEAFqX0" 12
        , Lesson "TecConcursos" "03.06.02 - Distinções Constitucionais" "https://www.youtube.com/watch?v=w-NjmqRsiyc" 5
        , Lesson "TecConcursos" "03.06.03 - Perda da nacionalidade" "https://www.youtube.com/watch?v=9ogjb1K52R4" 4
        , Lesson "TecConcursos" "03.06.04 - Extradição, Deportação, Expulsão e Banimento" "https://www.youtube.com/watch?v=dFVEH37V0PU" 7
        , Lesson "TecConcursos" "03.07.01 - Direitos Políticos arts. 14 a 16, CF/88" "https://www.youtube.com/watch?v=q29cy4SqJrc" 10
        , Lesson "TecConcursos" "03.07.02 - Inelegibilidades" "https://www.youtube.com/watch?v=WJkKNCss-k4" 6
        , Lesson "TecConcursos" "03.07.03 - Perda e suspensão dos direitos políticos" "https://www.youtube.com/watch?v=4gGpXExwBr0" 13
        , Lesson "TecConcursos" "03.08 - Partidos Políticos art. 17 da CF/1988" "https://www.youtube.com/watch?v=behEBkfUpKk" 20
        , Lesson "TecConcursos" "04.01 - Organização político-administrativa arts. 18 e 19 da CF/1988" "https://www.youtube.com/watch?v=j4Yxx1dOZTk" 28
        , Lesson "TecConcursos" "04.02 - União - Repartição de competências constitucionais arts. 20 a 24, CF/88" "https://www.youtube.com/watch?v=I5SrAaBsAh0" 32
        , Lesson "TecConcursos" "04.03 - Estados Federados - organização, competências, bens arts. 25 a 28, CF/88" "https://www.youtube.com/watch?v=yPu3jFmwUy8" 29
        , Lesson "TecConcursos" "04.04 - Municípios - organização e competências arts. 29 a 31, CF/88" "https://www.youtube.com/watch?v=JAjEYzFvzW8" 22
        , Lesson "TecConcursos" "04.05 - Distrito Federal e dos Territórios - arts. 32 e 33 da CF/1988" "https://www.youtube.com/watch?v=Ewevmjp7UiE" 21
        , Lesson "TecConcursos" "04.06 - Intervenção Federal e Estadual arts. 34 a 36 da CF/1988" "https://www.youtube.com/watch?v=645ySGgd-vs" 32
        , Lesson "TecConcursos" "04.07.01 - Disposições Gerais - Adm. Pública arts. 37 e 38 da CF/88 (parte 1)" "https://www.youtube.com/watch?v=Pm9VN43AqnY" 35
        , Lesson "TecConcursos" "04.07.01 - Disposições Gerais - Adm. Pública arts. 37 e 38 da CF/88 (parte 2)" "https://www.youtube.com/watch?v=QHKH_G32fn4" 34
        , Lesson "TecConcursos" "04.07.02 - Servidores Públicos - arts. 39 a 41 da CF/1988" "https://www.youtube.com/watch?v=A0iJiVcw_zY" 36
        , Lesson "TecConcursos" "04.07.03 - Militares dos Estados, Distrito Federal e Territórios - art. 42, CF/88" "https://www.youtube.com/watch?v=b2g3hb8cs_U" 15
        , Lesson "TecConcursos" "04.07.04 - Regiões - administração pública, art. 43 da CF/1988" "https://www.youtube.com/watch?v=-bcgPlnqXPM" 6
        , Lesson "TecConcursos" "05.01 - Poder Legislativo - arts. 44 a 75 da CF/1988" "https://www.youtube.com/watch?v=sF_3N0MWThM" 20
        , Lesson "TecConcursos" "05.01.01 - Congresso Nacional - arts. 44 a 47 da CF/1988" "https://www.youtube.com/watch?v=-jsP8qq59fA" 21
        , Lesson "TecConcursos" "05.01.02 - Atribuições do Congresso Nacional - art. 48 a 50 da CF/88" "https://www.youtube.com/watch?v=92TZYg6ELB0" 23
        , Lesson "TecConcursos" "05.01.03 - Câmara dos Deputados" "https://www.youtube.com/watch?v=m-WWhOiZmAg" 20
        , Lesson "TecConcursos" "05.01.04 - Senado Federal" "https://www.youtube.com/watch?v=dvbvWKUCgOg" 31
        , Lesson "TecConcursos" "05.01.05 - Deputados e Senadores" "https://www.youtube.com/watch?v=gLf3v3L64B4" 29
        , Lesson "TecConcursos" "05.01.06 - Reuniões" "https://www.youtube.com/watch?v=8ASOyLfym1Y" 9
        , Lesson "TecConcursos" "05.01.07 - Comissões - art. 58 da CF/1988" "https://www.youtube.com/watch?v=Q12C0piF34o" 30
        , Lesson "TecConcursos" "05.01.08.01 - Processo Legislativo - art. 59 da CF/1988" "https://www.youtube.com/watch?v=uDb-hIAqs9s" 27
        , Lesson "TecConcursos" "05.01.08.02 - Emenda à Constituição - art. 60 da CF/1988" "https://www.youtube.com/watch?v=_wRws-1Ntz0" 29
        , Lesson "TecConcursos" "05.01.08.03 - Leis Ordinárias e Complementares" "https://www.youtube.com/watch?v=Jokar5JtYCA" 11
        , Lesson "TecConcursos" "05.01.08.04 - Medidas Provisórias" "https://www.youtube.com/watch?v=cNU1e2zsHa0" 32
        , Lesson "TecConcursos" "05.01.08.05 - Leis Delegadas" "https://www.youtube.com/watch?v=0AtF1w5JDoQ" 16
        , Lesson "TecConcursos" "05.01.08.06 - Resoluções e Decretos Legislativos" "https://www.youtube.com/watch?v=CXH_my4PrZ8" 12
        , Lesson "TecConcursos" "05.01.08.07 - Fases do processo legislativo" "https://www.youtube.com/watch?v=IrMQNNEMTGc" 31
        , Lesson "TecConcursos" "05.01.09 - Fiscalização contábil, financeira e orçamentária" "https://www.youtube.com/watch?v=8qx3yQchgBg" 33
        , Lesson "TecConcursos" "05.01.09.01 - Tribunal de Contas da União" "https://www.youtube.com/watch?v=mt5xWogHzNA" 25
        , Lesson "TecConcursos" "05.01.09.02 - Sistema de Controle Interno" "https://www.youtube.com/watch?v=3NFhLHgYyI0" 12
        , Lesson "TecConcursos" "05.01.09.03 - Tribunais de Contas estaduais, distritais e municipais" "https://www.youtube.com/watch?v=5G31F2Fv2xk" 33
        , Lesson "TecConcursos" "05.02.01 - Presidente e Vice-Presidente da República" "https://www.youtube.com/watch?v=gw8JVfMbfc4" 26
        , Lesson "TecConcursos" "05.02.02 - Atribuições do Presidente da República" "https://www.youtube.com/watch?v=44RnMxRKtnU" 30
        , Lesson "TecConcursos" "05.02.03 - Responsabilidade do Presidente da República" "https://www.youtube.com/watch?v=meyVjbE-S3U" 26
        , Lesson "TecConcursos" "05.02.04 - Ministros de Estado" "https://www.youtube.com/watch?v=76ejS38EvtQ" 15
        , Lesson "TecConcursos" "05.02.05 - Conselho da República e Conselho da Defesa Nacional" "https://www.youtube.com/watch?v=FB0b6zEjvgQ" 18
        , Lesson "TecConcursos" "05.03.01.01 - Órgãos do Poder Judiciário" "https://www.youtube.com/watch?v=GpU1URpeN1s" 21
        , Lesson "TecConcursos" "05.03.01.02 - Estatuto da Magistratura" "https://www.youtube.com/watch?v=_6CrKfezzgk" 23
        , Lesson "TecConcursos" "05.03.01.03 - Quinto constitucional" "https://www.youtube.com/watch?v=fIFF2QVXOrY" 18
        , Lesson "TecConcursos" "05.03.01.04 - Garantias Institucionais e da Magistratura" "https://www.youtube.com/watch?v=YkInqCpQFKY" 24
        , Lesson "TecConcursos" "05.03.01.05 - Competências Privativas" "https://www.youtube.com/watch?v=6l_WsbpwHqc" 20
        , Lesson "TecConcursos" "05.03.01.06 - Reserva de Plenário" "https://www.youtube.com/watch?v=RbW7aELfGfM" 35
        , Lesson "TecConcursos" "05.03.01.07 - Juizados Especiais e Justiça de Paz" "https://www.youtube.com/watch?v=-utvoLq_c6I" 21
        , Lesson "TecConcursos" "05.03.01.08 - Autonomia Administrativa e Financeira" "https://www.youtube.com/watch?v=IRSm9qcoK1w" 24
        , Lesson "TecConcursos" "05.03.01.09 - Precatórios" "https://www.youtube.com/watch?v=bFYAaIhiQE0" 38
        , Lesson "TecConcursos" "05.03.02 - Supremo Tribunal Federal - STF" "https://www.youtube.com/watch?v=c-dX2T7ozBg" 40
        , Lesson "TecConcursos" "05.03.03 - Súmulas Vinculantes" "https://www.youtube.com/watch?v=bnCgNF_jnSc" 28
        , Lesson "TecConcursos" "05.03.04 - Conselho Nacional de Justiça - CNJ" "https://www.youtube.com/watch?v=kdvWPsOwZdc" 22
        , Lesson "TecConcursos" "05.03.05 - Superior Tribunal de Justiça - STJ" "https://www.youtube.com/watch?v=u85qnSaneyk" 29
        , Lesson "TecConcursos" "05.03.06 - Tribunais Regionais Federais e Juízes Federais" "https://www.youtube.com/watch?v=GMJl1XGCvgg" 34
        , Lesson "TecConcursos" "05.03.07 - Tribunais e Juízes do Trabalho" "https://www.youtube.com/watch?v=fi1hmaDXOYA" 18
        , Lesson "TecConcursos" "05.03.08 - Tribunais e Juízes Eleitorais" "https://www.youtube.com/watch?v=sHEVu7vo0_E" 18
        , Lesson "TecConcursos" "05.03.09 - Tribunais e Juízes Militares" "https://www.youtube.com/watch?v=bnPqKBBwxf4" 15
        , Lesson "TecConcursos" "05.03.10 - Tribunais e Juízes dos Estados" "https://www.youtube.com/watch?v=jlXUwXD8rhg" 20
        , Lesson "TecConcursos" "05.04.01.01 - Princípios Institucionais do Ministério Público" "https://www.youtube.com/watch?v=wxnuitgrTO0" 17
        , Lesson "TecConcursos" "05.04.01.02 - Funções Institucionais do Ministério Público" "https://www.youtube.com/watch?v=5i8dQTvMnrE" 19
        , Lesson "TecConcursos" "05.04.01.03 - Composição do Ministério Público" "https://www.youtube.com/watch?v=-uXYgocICos" 11
        , Lesson "TecConcursos" "05.04.01.04 - Garantias e Vedações do Ministério Público" "https://www.youtube.com/watch?v=UFvknbHtXrU" 23
        , Lesson "TecConcursos" "05.04.01.05 - Ministério Público junto aos Tribunais de Contas" "https://www.youtube.com/watch?v=DK9mRRtbp4k" 16
        , Lesson "TecConcursos" "05.04.01.06 - Conselho Nacional do Ministério Público - CNMP" "https://www.youtube.com/watch?v=I3cQhNlwi24" 14
        , Lesson "TecConcursos" "05.04.02 - Advocacia Pública" "https://www.youtube.com/watch?v=w3NuzkxR94A" 24
        , Lesson "TecConcursos" "05.04.03 - Advocacia Privada e Defensoria Pública" "https://www.youtube.com/watch?v=WMWbRR38uZU" 25
        , Lesson "TecConcursos" "06.01 - Estado de Defesa e de Sítio" "https://www.youtube.com/watch?v=u2f8HsjA3vM" 13
        , Lesson "TecConcursos" "06.02 - Forças Armadas" "https://www.youtube.com/watch?v=z5wkOlnJJIs" 24
        , Lesson "TecConcursos" "06.03 - Segurança Pública" "https://www.youtube.com/watch?v=zoKWjKePJ2M" 26
        , Lesson "TecConcursos" "07.02.01 - Finanças Públicas - Normas Gerais" "https://www.youtube.com/watch?v=8PQX2IzxqGo" 26
        , Lesson "TecConcursos" "07.02.02 - Finanças Públicas - Dos Orçamentos (parte 1)" "https://www.youtube.com/watch?v=f4xEfsJyeSA" 28
        , Lesson "TecConcursos" "07.02.02 - Finanças Públicas - Dos Orçamentos (parte 2)" "https://www.youtube.com/watch?v=W5cctMyxm14" 24
        , Lesson "TecConcursos" "08.01 - Princípios Gerais da Ordem Econômica" "https://www.youtube.com/watch?v=Qdpf63_IWq0" 20
        , Lesson "TecConcursos" "08.02 - Atuação do Estado no Domínio Econômico" "https://www.youtube.com/watch?v=7bSJcJuRfuQ" 20
        , Lesson "TecConcursos" "08.03 - Políticas Urbanas, Agrárias e Fundiárias" "https://www.youtube.com/watch?v=QNUwcugjgqE" 15
        , Lesson "TecConcursos" "08.04 - Sistema Financeiro Nacional" "https://www.youtube.com/watch?v=4RRL1o8O8V4" 15
        , Lesson "TecConcursos" "09.02.01 - Segurança Social - Disposições Gerais" "https://www.youtube.com/watch?v=Q0-sh9wy1Zs" 28
        , Lesson "TecConcursos" "09.02.02 - Segurança Social - Saúde" "https://www.youtube.com/watch?v=-_qESIONFSU" 22
        , Lesson "TecConcursos" "09.02.03 - Previdência Social" "https://www.youtube.com/watch?v=8mTl7XqCk_w" 25
        , Lesson "TecConcursos" "09.02.04 - Assistência Social" "https://www.youtube.com/watch?v=bHKXlv-eAtI" 17
        , Lesson "TecConcursos" "09.03 - Educação, da Cultura e do Desporto" "https://www.youtube.com/watch?v=v6CxAh0EZbc" 25
        , Lesson "TecConcursos" "09.04 - Ciência e Tecnologia" "https://www.youtube.com/watch?v=PuElXsn7b2o" 7
        , Lesson "TecConcursos" "09.05 - Comunicação Social" "https://www.youtube.com/watch?v=gCccg9ExbHU" 28
        , Lesson "TecConcursos" "09.06 - Meio Ambiente" "https://www.youtube.com/watch?v=joaY3t-Ipyo" 23
        , Lesson "TecConcursos" "09.07 - Família, da Criança, do Adolescente e do Idoso" "https://www.youtube.com/watch?v=uTGB-unUi9g" 24
        , Lesson "TecConcursos" "09.08 - Ordem Social - Dos Índios" "https://www.youtube.com/watch?v=UajNAnVdkPM" 20
        , Lesson "TecConcursos" "10 - Disposições Constitucionais Gerais" "https://www.youtube.com/watch?v=y3YDbDQdBjE" 24
        , Lesson "TecConcursos" "11.01 - Ato das Disposições Constitucionais Transitórias - ADCT" "https://www.youtube.com/watch?v=XlPVplIEXeY" 21
        , Lesson "TecConcursos" "12.01 - Introdução, Pressupostos e Tipos de Inconstitucionalidade" "https://www.youtube.com/watch?v=5V0FJIYKu_4" 35
        , Lesson "TecConcursos" "12.02 - Controle de Constitucionalidade no Brasil e no Mundo" "https://www.youtube.com/watch?v=T4lxblyT5UU" 22
        , Lesson "TecConcursos" "12.03.01 - Formas de Controle de Constitucionalidade" "https://www.youtube.com/watch?v=88AFkw13VM0" 16
        , Lesson "TecConcursos" "12.03.02 - Controle Difuso" "https://www.youtube.com/watch?v=3DteGvfmKFY" 24
        , Lesson "TecConcursos" "12.03.03.01 - Ação Direta de Inconstitucionalidade" "https://www.youtube.com/watch?v=BiPcx-GJrQA" 31
        , Lesson "TecConcursos" "12.03.03.02 - Ação Direta de Inconstitucionalidade por Omissão" "https://www.youtube.com/watch?v=qTqWo5J7GH4" 10
        , Lesson "TecConcursos" "12.03.03.03 - Ação Declaratória de Constitucionalidade" "https://www.youtube.com/watch?v=7dC8PkmHb5o" 20
        , Lesson "TecConcursos" "12.03.03.04 - Arguição de descumprimento de preceito fundamental" "https://www.youtube.com/watch?v=NRYIXrn_mqM" 27
        , Lesson "TecConcursos" "12.04 - Controle de Constitucionalidade pelos TJ's dos Estados" "https://www.youtube.com/watch?v=CaghdKIPkHw" 20
        ]
      )
    , ( "direito-administrativo"
      , [ Lesson "TecConcursos" "01 - Origem, conceito, objeto e codificação (parte 1)" "https://www.youtube.com/watch?v=3iG3Jd7ethM" 25
        , Lesson "TecConcursos" "01 - Origem, conceito, objeto e codificação (parte 2)" "https://www.youtube.com/watch?v=bests9s9DtA" 25
        , Lesson "TecConcursos" "01 - Origem, conceito, objeto e codificação (parte 3)" "https://www.youtube.com/watch?v=0VIFpBvAgug" 35
        , Lesson "TecConcursos" "01 - Origem, conceito, objeto e codificação (parte 4)" "https://www.youtube.com/watch?v=oYKPJraX-Ok" 33
        , Lesson "TecConcursos" "01 - Origem, conceito, objeto e codificação (parte 5)" "https://www.youtube.com/watch?v=BAhHEM1EtRw" 31
        , Lesson "TecConcursos" "01 - Origem, conceito, objeto e codificação (parte 6)" "https://www.youtube.com/watch?v=IgaE5J_Q4yU" 18
        , Lesson "TecConcursos" "02.01 - Regime Jurídico da Adm. e Regime Jurídico Administrativo" "https://www.youtube.com/watch?v=8YU98wQ4LbE" 43
        , Lesson "TecConcursos" "02.02 - Princípios expressos, explícitos ou constitucionais (parte 1)" "https://www.youtube.com/watch?v=7i9GzxugiYI" 34
        , Lesson "TecConcursos" "02.02 - Princípios expressos, explícitos ou constitucionais (parte 2)" "https://www.youtube.com/watch?v=gZtSTv5E2-g" 40
        , Lesson "TecConcursos" "02.03 - Princípios implícitos, reconhecidos e infraconst. (parte 1)" "https://www.youtube.com/watch?v=apTCXmjh1P0" 30
        , Lesson "TecConcursos" "02.03 - Princípios implícitos, reconhecidos e infraconst. (parte 2)" "https://www.youtube.com/watch?v=AhiljGS_9Ys" 23
        , Lesson "TecConcursos" "03.01 - Conceito de atos administrativos" "https://www.youtube.com/watch?v=0NWYDf9fXcA" 41
        , Lesson "TecConcursos" "03.02 - Mérito Administrativo" "https://www.youtube.com/watch?v=KsjfU8KMJUQ" 34
        , Lesson "TecConcursos" "03.03 - Elementos dos Atos Administrativos" "https://www.youtube.com/watch?v=us0LJGOSmtM" 54
        , Lesson "TecConcursos" "03.04 - Atributos dos Atos Administrativos" "https://www.youtube.com/watch?v=crsqy6sStk0" 30
        , Lesson "TecConcursos" "03.05 - Atos administrativos (parte 1)" "https://www.youtube.com/watch?v=wCi81Unha3U" 25
        , Lesson "TecConcursos" "03.05 - Atos administrativos (parte 2)" "https://www.youtube.com/watch?v=xpfIjs45LUE" 42
        , Lesson "TecConcursos" "03.05 - Atos administrativos (parte 3)" "https://www.youtube.com/watch?v=5NFYKVydRK8" 32
        , Lesson "TecConcursos" "03.05 - Atos administrativos (parte 4)" "https://www.youtube.com/watch?v=t4St7uhpI4Y" 26
        , Lesson "TecConcursos" "03.06 - Extinção, invalidação e desfazimento de atos adm. (parte 1)" "https://www.youtube.com/watch?v=7wNNLLM5A6s" 36
        , Lesson "TecConcursos" "03.06 - Extinção, invalidação e desfazimento de atos adm. (parte 2)" "https://www.youtube.com/watch?v=5Lyk6t8cjEA" 23
        , Lesson "TecConcursos" "03.07 - Convalidação e Conversão" "https://www.youtube.com/watch?v=DB2kJsCCALo" 37
        , Lesson "TecConcursos" "03.08 - Teoria dos motivos determinantes" "https://www.youtube.com/watch?v=aYU8p4Uvw6E" 14
        , Lesson "TecConcursos" "04.01 - Poderes Discricionário e Vinculado" "https://www.youtube.com/watch?v=lfbQzNupwdo" 35
        , Lesson "TecConcursos" "04.02 - Poder Regulamentar" "https://www.youtube.com/watch?v=LzhkHI02pQk" 28
        , Lesson "TecConcursos" "04.03 - Poder Hierárquico" "https://www.youtube.com/watch?v=A6PZhVVMQQo" 13
        , Lesson "TecConcursos" "04.04 - Poder Disciplinar" "https://www.youtube.com/watch?v=WD0aaYswdBk" 14
        , Lesson "TecConcursos" "04.05 - Poder de Polícia (parte 1)" "https://www.youtube.com/watch?v=u_0dPgvHxR0" 31
        , Lesson "TecConcursos" "04.05 - Poder de Polícia (parte 2)" "https://www.youtube.com/watch?v=cAbeK57SE38" 30
        , Lesson "TecConcursos" "04.05 - Poder de Polícia (parte 3)" "https://www.youtube.com/watch?v=hz37hVggnlg" 33
        , Lesson "TecConcursos" "04.06 - Uso e Abuso de Poder" "https://www.youtube.com/watch?v=g4ZOHOoc-WY" 10
        , Lesson "TecConcursos" "05.01.01 - Administração Direta (parte 1)" "https://www.youtube.com/watch?v=sao-rsQ0xNs" 24
        , Lesson "TecConcursos" "05.01.01 - Administração Direta (parte 2)" "https://www.youtube.com/watch?v=Vgfp7sAFJcg" 18
        , Lesson "TecConcursos" "05.01.02 - Administração Indireta (parte 1)" "https://www.youtube.com/watch?v=WHslUp9wJNc" 26
        , Lesson "TecConcursos" "05.01.02 - Administração Indireta (parte 2)" "https://www.youtube.com/watch?v=5PtbXEiD43w" 37
        , Lesson "TecConcursos" "05.01.02 - Administração Indireta (parte 3)" "https://www.youtube.com/watch?v=Wi-Zy9IrdSs" 33
        , Lesson "TecConcursos" "05.01.03 - Conselhos Profissionais" "https://www.youtube.com/watch?v=0_04nHlkHxI" 11
        , Lesson "TecConcursos" "05.01.04 - Desconcentração e Descentralização" "https://www.youtube.com/watch?v=OrNeM0bnmyI" 28
        , Lesson "TecConcursos" "05.01.05 - Agências Reguladoras e Executivas" "https://www.youtube.com/watch?v=Teu-0-QM4yo" 25
        , Lesson "TecConcursos" "05.01.06 - Terceiro Setor (parte 1)" "https://www.youtube.com/watch?v=mh7frOXGHuE" 37
        , Lesson "TecConcursos" "05.01.06 - Terceiro Setor (parte 2)" "https://www.youtube.com/watch?v=f5cvrQxULxU" 38
        , Lesson "TecConcursos" "05.01.06 - Terceiro Setor (parte 3)" "https://www.youtube.com/watch?v=M6UjNE6roF4" 29
        , Lesson "TecConcursos" "05.01.06 - Terceiro Setor (parte 4)" "https://www.youtube.com/watch?v=W8Fkwy1nkh4" 9
        , Lesson "TecConcursos" "06 - Responsabilidade Civil do Estado (parte 1)" "https://www.youtube.com/watch?v=cf39ZeYr7l0" 34
        , Lesson "TecConcursos" "06 - Responsabilidade Civil do Estado (parte 2)" "https://www.youtube.com/watch?v=-n4Ymzl86aY" 48
        , Lesson "TecConcursos" "06 - Responsabilidade Civil do Estado (parte 3)" "https://www.youtube.com/watch?v=1XxyuDfXNQM" 31
        , Lesson "TecConcursos" "06 - Responsabilidade Civil do Estado (parte 4)" "https://www.youtube.com/watch?v=4Wmjj2hYbOE" 34
        , Lesson "TecConcursos" "06 - Responsabilidade Civil do Estado (parte 5)" "https://www.youtube.com/watch?v=TcvZttN6DJo" 29
        , Lesson "TecConcursos" "07.01 - Noções Gerais e Conceito de Serviço Público" "https://www.youtube.com/watch?v=FK_DCWSSiSw" 29
        , Lesson "TecConcursos" "07.02 - Classificações dos Serviços Públicos" "https://www.youtube.com/watch?v=DAXAz-ptArE" 26
        , Lesson "TecConcursos" "07.03 - Princípios de Serviços Públicos (parte 1)" "https://www.youtube.com/watch?v=1HqLq4UkRZ8" 29
        , Lesson "TecConcursos" "07.03 - Princípios de Serviços Públicos (parte 2)" "https://www.youtube.com/watch?v=TtC9e1SqY3U" 27
        , Lesson "TecConcursos" "07.04 - Titularidade e Competência para a Prestação de Serviços Púb." "https://www.youtube.com/watch?v=1_PKemKzZ-w" 20
        , Lesson "TecConcursos" "07.05.01 - Direitos e Obrigações - Concessões (parte 1)" "https://www.youtube.com/watch?v=B0CXyKY9cRk" 36
        , Lesson "TecConcursos" "07.05.01 - Direitos e Obrigações - Concessões (parte 2)" "https://www.youtube.com/watch?v=77MwmxMUTds" 21
        , Lesson "TecConcursos" "07.05.02 - Permissão, Concessão e Autorização - Serviço Público" "https://www.youtube.com/watch?v=sy-pQtv_ZPw" 18
        , Lesson "TecConcursos" "07.05.03 - Formas de extinção dos Serviços Públicos" "https://www.youtube.com/watch?v=tRlzF21gy9w" 37
        , Lesson "TecConcursos" "07.05.04 - Intervenção - Serviços Públicos" "https://www.youtube.com/watch?v=RTYoafzwLIc" 9
        , Lesson "TecConcursos" "07.05.05 - Subconcessão - Serviços Públicos" "https://www.youtube.com/watch?v=oY7TzvAF3y4" 14
        , Lesson "TecConcursos" "07.07 - Parcerias Público Privadas" "https://www.youtube.com/watch?v=gyx4vJGcscE" 30
        , Lesson "TecConcursos" "07.08 - Consórcios Públicos (parte 1)" "https://www.youtube.com/watch?v=gZHStgq3TNA" 28
        , Lesson "TecConcursos" "07.08 - Consórcios Públicos (parte 2)" "https://www.youtube.com/watch?v=hbvKsITefd0" 32
        , Lesson "TecConcursos" "08.01 - Conceito, princípios, abrangência e classificações (parte 1)" "https://www.youtube.com/watch?v=-Dx_gqf0bNU" 27
        , Lesson "TecConcursos" "08.01 - Conceito, princípios, abrangência e classificações (parte 2)" "https://www.youtube.com/watch?v=_WlQSI4TiLQ" 30
        , Lesson "TecConcursos" "08.01 - Conceito, princípios, abrangência e classificações (parte 3)" "https://www.youtube.com/watch?v=-4Ys10_ioV4" 31
        , Lesson "TecConcursos" "08.02 - Controle Administrativo" "https://www.youtube.com/watch?v=zNInyPY1x44" 23
        , Lesson "TecConcursos" "08.03.01 - Parlamentar direto" "https://www.youtube.com/watch?v=6T-Y00yMkAQ" 31
        , Lesson "TecConcursos" "08.03.02 - Parlamentar indireto (parte 1)" "https://www.youtube.com/watch?v=fJBQ_leawb0" 31
        , Lesson "TecConcursos" "08.03.02 - Parlamentar indireto (parte 2)" "https://www.youtube.com/watch?v=SjGLKBL3WKA" 23
        , Lesson "TecConcursos" "08.04 - Controle Popular ou Social" "https://www.youtube.com/watch?v=4P_SPa7GHnI" 8
        , Lesson "TecConcursos" "08.05 - Controle Judicial" "https://www.youtube.com/watch?v=NEUInIpIsUY" 37
        , Lesson "TecConcursos" "08.06.01 - Disposições Gerais da Lei Anticorrupção" "https://www.youtube.com/watch?v=EVakBZ3v4z0" 29
        , Lesson "TecConcursos" "08.06.02 - Atos Lesivos à Administração P. Nacional ou Estrangeira" "https://www.youtube.com/watch?v=vwCU9JPR7VI" 16
        , Lesson "TecConcursos" "08.06.03 - Responsabilização Administrativa - Lei nº 12.846-2013" "https://www.youtube.com/watch?v=XlYFmlQWyvA" 21
        , Lesson "TecConcursos" "08.06.04 - Processo Administrativo de Responsabilização" "https://www.youtube.com/watch?v=xcLs_vjHWFM" 29
        , Lesson "TecConcursos" "08.06.05 - Acordo de Leniência - Lei nº 12.846-2013" "https://www.youtube.com/watch?v=VYGxz1WWolU" 22
        , Lesson "TecConcursos" "08.06.06 - Responsabilização Judicial - Lei nº 12.846-2013" "https://www.youtube.com/watch?v=LPx884MIt-U" 24
        , Lesson "TecConcursos" "08.06.07 - Disposições Finais - Lei nº 12.846-2013" "https://www.youtube.com/watch?v=fYwWpbDEfDw" 11
        , Lesson "TecConcursos" "09.00 - Conceito de Domínio Público e Bens Públicos" "https://www.youtube.com/watch?v=uxNY1NSlsE8" 31
        , Lesson "TecConcursos" "09.01.01 - Classificação dos Bens Públicos (parte 1)" "https://www.youtube.com/watch?v=p6RheBLG1YY" 24
        , Lesson "TecConcursos" "09.01.01 - Classificação dos Bens Públicos (parte 2)" "https://www.youtube.com/watch?v=mLNZrIcUqII" 26
        , Lesson "TecConcursos" "09.01.02 - Características dos Bens Públicos" "https://www.youtube.com/watch?v=0XMXOu4cjGQ" 31
        , Lesson "TecConcursos" "09.01.03 - Afetação e Desafetação de Bens Públicos" "https://www.youtube.com/watch?v=Nh64nJkTm0E" 17
        , Lesson "TecConcursos" "09.01.04 - Bens Públicos em Espécie (parte 1)" "https://www.youtube.com/watch?v=9n4CmA_nXD8" 31
        , Lesson "TecConcursos" "09.01.04 - Bens Públicos em Espécie (parte 2)" "https://www.youtube.com/watch?v=e70yZIc0cjg" 35
        , Lesson "TecConcursos" "09.01.05 - Uso dos Bens Públicos por Particulares" "https://www.youtube.com/watch?v=IY8gKofrA4Q" 19
        , Lesson "TecConcursos" "09.01.06 - Aquisição de Bens pelo Estado" "https://www.youtube.com/watch?v=oKFRFyAR1vs" 26
        , Lesson "TecConcursos" "10.01 - Definição de Agentes Públicos" "https://www.youtube.com/watch?v=EPYdDxhNzK0" 12
        , Lesson "TecConcursos" "10.02 - Classificação de Agentes Públicos" "https://www.youtube.com/watch?v=YBaVuK5Hth4" 35
        , Lesson "TecConcursos" "10.03 - Cargos, Empregos e Funções" "https://www.youtube.com/watch?v=sJ5uFUZdU3g" 41
        , Lesson "TecConcursos" "10.04 - Criação e Extinção de Cargos Públicos" "https://www.youtube.com/watch?v=F7xay0ucskQ" 8
        , Lesson "TecConcursos" "10.05.01 - Concurso Público" "https://www.youtube.com/watch?v=nDC586c_xv8" 38
        , Lesson "TecConcursos" "10.05.02 - Acessibilidade aos Cargos e Empregos Públicos" "https://www.youtube.com/watch?v=4SvWDNy0omU" 18
        , Lesson "TecConcursos" "10.05.03 - Acumulação de cargos, empregos públicos e funções" "https://www.youtube.com/watch?v=Iq2WV_AvOys" 23
        , Lesson "TecConcursos" "10.05.04 - Estabilidade e Estágio Probatório (parte 1)" "https://www.youtube.com/watch?v=Lyorh9tBVPw" 29
        , Lesson "TecConcursos" "10.05.04 - Estabilidade e Estágio Probatório (parte 2)" "https://www.youtube.com/watch?v=Qs3U1dEPA98" 24
        , Lesson "TecConcursos" "10.05.05 - Associação sindical e direito de greve" "https://www.youtube.com/watch?v=SJfZlegCNVY" 16
        , Lesson "TecConcursos" "10.05.06 - Direitos Sociais dos Servidores Públicos" "https://www.youtube.com/watch?v=16MrS64lizk" 22
        , Lesson "TecConcursos" "10.05.07 - Remuneração" "https://www.youtube.com/watch?v=gytHSqfsHF0" 49
        , Lesson "TecConcursos" "10.05.08 - Mandato Eletivo" "https://www.youtube.com/watch?v=Hey3HK_f5fQ" 16
        , Lesson "TecConcursos" "10.05.09 - Regime Previdenciário (parte 1)" "https://www.youtube.com/watch?v=0tPt8r84X3c" 31
        , Lesson "TecConcursos" "10.05.09 - Regime Previdenciário (parte 2)" "https://www.youtube.com/watch?v=zhTSHdSj5Z0" 13
        , Lesson "TecConcursos" "10.06.01 - Disposições preliminares e abrangência" "https://www.youtube.com/watch?v=l4BFTRIAXWg" 21
        , Lesson "TecConcursos" "10.06.02 - Formas de provimento (parte 1)" "https://www.youtube.com/watch?v=XYYLA9E1iUI" 43
        , Lesson "TecConcursos" "10.06.02 - Formas de provimento (parte 2)" "https://www.youtube.com/watch?v=RApVMXorkFQ" 37
        , Lesson "TecConcursos" "10.06.02 - Formas de provimento (parte 3)" "https://www.youtube.com/watch?v=49-OMtOBpyU" 41
        , Lesson "TecConcursos" "10.06.02 - Formas de provimento (parte 4)" "https://www.youtube.com/watch?v=59RbHtD5ER4" 21
        , Lesson "TecConcursos" "10.06.04 - Remoção, Redistribuição e Substituição (arts. 36 a 39, Lei nº 8.112/1990)" "https://www.youtube.com/watch?v=0a6xCz6LrJQ" 23
        , Lesson "TecConcursos" "10.06.03 - Vacância (arts. 33 a 35 da Lei nº 8.112/1990)" "https://www.youtube.com/watch?v=7ohkaINJgu8" 19
        , Lesson "TecConcursos" "10.06.05 - Vencimento e Remuneração" "https://www.youtube.com/watch?v=xbdkaUhdfCc" 17
        , Lesson "TecConcursos" "10.06.06 - Vantagens - indenizações (parte 1)" "https://www.youtube.com/watch?v=Onyd-Q601qo" 30
        , Lesson "TecConcursos" "10.06.06 - Vantagens - indenizações (parte 2)" "https://www.youtube.com/watch?v=U4F6ttUo6Ao" 15
        , Lesson "TecConcursos" "10.06.07 - Gratificações e adicionais" "https://www.youtube.com/watch?v=1CDN-9plw0k" 23
        , Lesson "TecConcursos" "10.06.08 - Férias" "https://www.youtube.com/watch?v=ItAJ2sMOoZM" 25
        , Lesson "TecConcursos" "10.06.09 - Licenças, Afastamentos e Concessões (parte 1)" "https://www.youtube.com/watch?v=FdNm8BdR8mY" 33
        , Lesson "TecConcursos" "10.06.09 - Licenças, Afastamentos e Concessões (parte 2)" "https://www.youtube.com/watch?v=t39zM5fP8qA" 32
        , Lesson "TecConcursos" "10.06.09 - Licenças, Afastamentos e Concessões (parte 3)" "https://www.youtube.com/watch?v=QOLDyCgTJ_c" 23
        , Lesson "TecConcursos" "10.06.10 - Tempo de Serviço" "https://www.youtube.com/watch?v=Cxt0hR0y4rY" 20
        , Lesson "TecConcursos" "10.06.11 - Direito de Petição" "https://www.youtube.com/watch?v=iv6lfQtwEM8" 30
        , Lesson "TecConcursos" "10.06.12 - Regime Disciplinar (parte 1)" "https://www.youtube.com/watch?v=adDuezDTd9U" 33
        , Lesson "TecConcursos" "10.06.12 - Regime Disciplinar (parte 2)" "https://www.youtube.com/watch?v=z7veGMPm3CE" 30
        , Lesson "TecConcursos" "10.06.12 - Regime Disciplinar (parte 3)" "https://www.youtube.com/watch?v=79nnqEkx39c" 33
        , Lesson "TecConcursos" "10.06.12 - Regime Disciplinar (parte 4)" "https://www.youtube.com/watch?v=TdYByS8UoNI" 31
        , Lesson "TecConcursos" "10.06.13 - Processo Administrativo Disciplinar (parte 1)" "https://www.youtube.com/watch?v=I3SrAG_1_jY" 38
        , Lesson "TecConcursos" "10.06.13 - Processo Administrativo Disciplinar (parte 2)" "https://www.youtube.com/watch?v=gVey9knn0W4" 28
        , Lesson "TecConcursos" "10.06.13 - Processo Administrativo Disciplinar (parte 3)" "https://www.youtube.com/watch?v=UzTi5XPSmVs" 25
        , Lesson "TecConcursos" "10.06.14 - Seguridade Social do Servidor (parte 1)" "https://www.youtube.com/watch?v=4CTpBRKOIYA" 35
        , Lesson "TecConcursos" "10.06.14 - Seguridade Social do Servidor (parte 2)" "https://www.youtube.com/watch?v=bmDDf9IBBok" 26
        , Lesson "TecConcursos" "11.01 - Das Disposições Gerais (arts. 1º a 8º-A da Lei nº 8.429/1992)" "https://www.youtube.com/watch?v=VxpSvNY4rhY" 28
        , Lesson "TecConcursos" "11.02 - Dos Atos de Improbidade (arts. 9º a 11 da Lei nº 8.429/1992)" "https://www.youtube.com/watch?v=_BJQILAW7KQ" 31
        , Lesson "TecConcursos" "11.03 - Penas - Improbidade Administrativa" "https://www.youtube.com/watch?v=27VTMEPMGOI" 25
        , Lesson "TecConcursos" "11.04 - Declaração de Bens - Improbidade Administrativa" "https://www.youtube.com/watch?v=uiCRT63nnNI" 6
        , Lesson "TecConcursos" "11.05 - Procedimento Administrativo e Processo Judicial" "https://www.youtube.com/watch?v=u7zwERzMnno" 34
        , Lesson "TecConcursos" "11.06 - Disposições Penais - Improbidade Administrativa" "https://www.youtube.com/watch?v=YLGCK9CCZxc" 18
        , Lesson "TecConcursos" "11.01.07 - Da Prescrição (arts. 23 a 23-C da Lei nº 8.429/1992)" "https://www.youtube.com/watch?v=km_hme8aIjQ" 15
        , Lesson "TecConcursos" "12.01.01 - Disposições Gerais, Direitos e Deveres do Administrado (parte 1)" "https://www.youtube.com/watch?v=GRmibgT1p24" 28
        , Lesson "TecConcursos" "12.01.01 - Disposições Gerais, Direitos e Deveres do Administrado (parte 2)" "https://www.youtube.com/watch?v=zxB34dH-gRs" 37
        , Lesson "TecConcursos" "12.01.01 - Disposições Gerais, Direitos e Deveres do Administrado (parte 3)" "https://www.youtube.com/watch?v=Iscv_KGMIhg" 38
        , Lesson "TecConcursos" "12.01.02 - Trâmite do Processo (parte 1)" "https://www.youtube.com/watch?v=aXiZA4hbwFQ" 35
        , Lesson "TecConcursos" "12.01.02 - Trâmite do Processo (parte 2)" "https://www.youtube.com/watch?v=46wv-0HtIx8" 35
        , Lesson "TecConcursos" "12.01.02 - Trâmite do Processo (parte 3)" "https://www.youtube.com/watch?v=LPdRvQ8FFv4" 37
        , Lesson "TecConcursos" "12.01.03 - Competência" "https://www.youtube.com/watch?v=QreUOW52UdY" 36
        , Lesson "TecConcursos" "12.01.04 - Impedimentos e da Suspeição" "https://www.youtube.com/watch?v=kGEQeH6_pOQ" 21
        , Lesson "TecConcursos" "12.01.05 - Forma, Tempo e Lugar dos Atos do Processo" "https://www.youtube.com/watch?v=4VPRxbCy4Nw" 17
        , Lesson "TecConcursos" "12.01.06 - Comunicação dos Atos" "https://www.youtube.com/watch?v=3tlULlBcHiU" 16
        , Lesson "TecConcursos" "12.01.07 - Desistência e Outros Casos de Extinção do Processo" "https://www.youtube.com/watch?v=qDWzfAvlbXo" 8
        , Lesson "TecConcursos" "12.01.08 - Anulação, Revogação e Convalidação" "https://www.youtube.com/watch?v=HmQA9CdIP4w" 28
        , Lesson "TecConcursos" "12.01.09 - Recurso Administrativo e da Revisão (parte 1)" "https://www.youtube.com/watch?v=jOfDEEhgBME" 28
        , Lesson "TecConcursos" "12.01.09 - Recurso Administrativo e da Revisão (parte 2)" "https://www.youtube.com/watch?v=H8X9IqVbrVg" 14
        , Lesson "TecConcursos" "12.01.10 - Prazos e das Sanções" "https://www.youtube.com/watch?v=AzXlGZ4LfEs" 12
        , Lesson "TecConcursos" "12.01.11 - Disposições Finais da Lei nº 9.784/1999" "https://www.youtube.com/watch?v=qBg8rPNcpl4" 12
        , Lesson "TecConcursos" "14.01.01 - Do Âmbito de Aplicação (arts. 1º a 4º da Lei nº 14.133/2021) (parte 1)" "https://www.youtube.com/watch?v=Ivy05IBLg9o" 39
        , Lesson "TecConcursos" "14.01.01 - Do Âmbito de Aplicação (arts. 1º a 4º da Lei nº 14.133/2021) (parte 2)" "https://www.youtube.com/watch?v=UU9kp48UVA8" 13
        , Lesson "TecConcursos" "14.01.03 - Das Definições (art. 6º da Lei nº 14.133/2021) (parte 1)" "https://www.youtube.com/watch?v=5s2lCMY51ac" 30
        , Lesson "TecConcursos" "14.01.03 - Das Definições (art. 6º da Lei nº 14.133/2021) (parte 2)" "https://www.youtube.com/watch?v=3DfQnTRg3qY" 36
        , Lesson "TecConcursos" "14.01.04 - Dos Agentes Públicos (arts. 7º a 10 da Lei nº 14.133/2021)" "https://www.youtube.com/watch?v=vtPzUOIGi8Y" 36
        , Lesson "TecConcursos" "14.02 - Princípios de Licitações - Lei 14.133-2021 (parte 1)" "https://www.youtube.com/watch?v=CJCksN6jzFI" 25
        , Lesson "TecConcursos" "14.02 - Princípios de Licitações - Lei 14.133-2021 (parte 2)" "https://www.youtube.com/watch?v=8soELiUvtV8" 23
        , Lesson "TecConcursos" "14.02 - Princípios de Licitações - Lei 14.133-2021 (parte 3)" "https://www.youtube.com/watch?v=s73MVttEj5w" 3
        , Lesson "TecConcursos" "14.03.01 - Objetivos, Fases e Formalidades - Lei 14.133-2021 (parte 1)" "https://www.youtube.com/watch?v=oLF659FjJoM" 17
        , Lesson "TecConcursos" "14.03.01 - Objetivos, Fases e Formalidades - Lei 14.133-2021 (parte 2)" "https://www.youtube.com/watch?v=D8YjSsph_nY" 22
        , Lesson "TecConcursos" "14.03.01 - Objetivos, Fases e Formalidades - Lei 14.133-2021 (parte 3)" "https://www.youtube.com/watch?v=okSKMPo32aI" 16
        , Lesson "TecConcursos" "14.03.01 - Objetivos, Fases e Formalidades - Lei 14.133-2021 (parte 4)" "https://www.youtube.com/watch?v=FRTSTmtZaVs" 25
        , Lesson "TecConcursos" "14.03.02 - Instrução do Processo Licitatório - Lei 14.133-2021 (parte 1)" "https://www.youtube.com/watch?v=Ff_pEqMeC9k" 20
        , Lesson "TecConcursos" "14.03.02 - Instrução do Processo Licitatório - Lei 14.133-2021 (parte 2)" "https://www.youtube.com/watch?v=QgKM8NglEZs" 20
        , Lesson "TecConcursos" "14.03.02 - Instrução do Processo Licitatório - Lei 14.133-2021 (parte 3)" "https://www.youtube.com/watch?v=RwJwnjwYIaw" 21
        , Lesson "TecConcursos" "14.03.02 - Instrução do Processo Licitatório - Lei 14.133-2021 (parte 4)" "https://www.youtube.com/watch?v=TpyL0X8UBxQ" 22
        , Lesson "TecConcursos" "14.03.03 - Modalidades de Licitação - Lei 14.133 (parte 1)" "https://www.youtube.com/watch?v=y_GI0oN3O64" 14
        , Lesson "TecConcursos" "14.03.03 - Modalidades de Licitação - Lei 14.133 (parte 2)" "https://www.youtube.com/watch?v=bwnrVCVbAhc" 19
        , Lesson "TecConcursos" "14.03.03 - Modalidades de Licitação - Lei 14.133 (parte 3)" "https://www.youtube.com/watch?v=X5XBvdXuxFo" 29
        , Lesson "TecConcursos" "14.03.03 - Modalidades de Licitação - Lei 14.133 (parte 4)" "https://www.youtube.com/watch?v=32QaUq2SIKk" 36
        , Lesson "TecConcursos" "14.03.04 - Critérios de Julgamento" "https://www.youtube.com/watch?v=4RWxUSd7sB0" 34
        , Lesson "TecConcursos" "14.03.05 - Disposições Setoriais, Compras, Serviços" "https://www.youtube.com/watch?v=PqLiwd36FYA" 24
        , Lesson "TecConcursos" "14.03.06 - Divulgação do Edital de Licitação - Lei 14.133" "https://www.youtube.com/watch?v=cimmteORi-s" 25
        , Lesson "TecConcursos" "14.03.07 - Fases da Licitação - Lei 14.133 (parte 1)" "https://www.youtube.com/watch?v=4VE-xoMnijg" 19
        , Lesson "TecConcursos" "14.03.07 - Fases da Licitação - Lei 14.133 (parte 2)" "https://www.youtube.com/watch?v=Cz9LgRsPDIU" 20
        , Lesson "TecConcursos" "14.03.07 - Fases da Licitação - Lei 14.133 (parte 3)" "https://www.youtube.com/watch?v=ppP4JzJawQc" 22
        , Lesson "TecConcursos" "14.03.07 - Fases da Licitação - Lei 14.133 (parte 4)" "https://www.youtube.com/watch?v=E5REOMg23XA" 18
        , Lesson "TecConcursos" "14.03.07 - Fases da Licitação - Lei 14.133 (parte 5)" "https://www.youtube.com/watch?v=i9IrwaE6odc" 14
        , Lesson "TecConcursos" "14.03.07 - Fases da Licitação - Lei 14.133 (parte 6)" "https://www.youtube.com/watch?v=iH8uEqchokM" 8
        , Lesson "TecConcursos" "14.03.07 - Fases da Licitação - Lei 14.133 (parte 7)" "https://www.youtube.com/watch?v=m-7bNO3HlG8" 12
        , Lesson "TecConcursos" "14.03.07 - Fases da Licitação - Lei 14.133 (parte 8)" "https://www.youtube.com/watch?v=9VyfGLbOCqY" 37
        , Lesson "TecConcursos" "14.03.07 - Fases da Licitação - Lei 14.133 (parte 9)" "https://www.youtube.com/watch?v=N0J57-fhuG4" 14
        , Lesson "TecConcursos" "14.03.08 - Contratação Direta, Inexigibilidade e Dispensa (parte 1)" "https://www.youtube.com/watch?v=y9SWp3h82w8" 32
        , Lesson "TecConcursos" "14.03.08 - Contratação Direta, Inexigibilidade e Dispensa (parte 2)" "https://www.youtube.com/watch?v=N6XxARZmKEE" 23
        , Lesson "TecConcursos" "14.03.08 - Contratação Direta, Inexigibilidade e Dispensa (parte 3)" "https://www.youtube.com/watch?v=2OMFm8pexm0" 27
        , Lesson "TecConcursos" "14.03.08 - Contratação Direta, Inexigibilidade e Dispensa (parte 4)" "https://www.youtube.com/watch?v=3z6kzeGaFDA" 27
        , Lesson "TecConcursos" "14.03.09 - Alienações" "https://www.youtube.com/watch?v=gBLx8iT_Jr4" 31
        , Lesson "TecConcursos" "14.03.10 - Instrumentos Auxiliares - Lei 14.133/2021 (parte 1)" "https://www.youtube.com/watch?v=Gea9Tupk5hU" 29
        , Lesson "TecConcursos" "14.03.10 - Instrumentos Auxiliares - Lei 14.133/2021 (parte 2)" "https://www.youtube.com/watch?v=JAnLrkH0fqo" 19
        , Lesson "TecConcursos" "14.03.10 - Instrumentos Auxiliares - Lei 14.133/2021 (parte 3)" "https://www.youtube.com/watch?v=dsuDLKwY504" 28
        , Lesson "TecConcursos" "14.03.10 - Instrumentos Auxiliares - Lei 14.133/2021 (parte 4)" "https://www.youtube.com/watch?v=aYrJ4srA5CA" 46
        , Lesson "TecConcursos" "14.04.01 - Formalização dos Contratos (parte 1)" "https://www.youtube.com/watch?v=h74L7BRavsw" 19
        , Lesson "TecConcursos" "14.04.01 - Formalização dos Contratos (parte 2)" "https://www.youtube.com/watch?v=rmLslawpQEs" 22
        , Lesson "TecConcursos" "14.04.01 - Formalização dos Contratos (parte 3)" "https://www.youtube.com/watch?v=_XQC1kt8OoY" 23
        , Lesson "TecConcursos" "14.04.01 - Formalização dos Contratos (parte 4)" "https://www.youtube.com/watch?v=yFPR8ZOkVA0" 14
        , Lesson "TecConcursos" "14.04.01 - Formalização dos Contratos (parte 5)" "https://www.youtube.com/watch?v=BNYXcvno_uQ" 21
        , Lesson "TecConcursos" "14.04.02 - Garantias" "https://www.youtube.com/watch?v=yyEjg0QrcYo" 22
        , Lesson "TecConcursos" "14.04.03 - Alocação de Riscos" "https://www.youtube.com/watch?v=OOslDhOh0fM" 15
        , Lesson "TecConcursos" "14.04.04 - Prerrogativas da Administração" "https://www.youtube.com/watch?v=XUdWr9kkeGk" 13
        , Lesson "TecConcursos" "14.04.05 - Duração dos Contratos" "https://www.youtube.com/watch?v=hqaNJ7notB0" 33
        , Lesson "TecConcursos" "14.04.06 - Execução dos Contratos (parte 1)" "https://www.youtube.com/watch?v=VY-Uvs5tqfc" 17
        , Lesson "TecConcursos" "14.04.06 - Execução dos Contratos (parte 2)" "https://www.youtube.com/watch?v=Mc1NeOC4e8k" 12
        , Lesson "TecConcursos" "14.05.03 - Controle das Contratações" "https://www.youtube.com/watch?v=7HNHJ_G2U2I" 7
        , Lesson "TecConcursos" "18.01 - Servidões Administrativas" "https://www.youtube.com/watch?v=aSQyXLjY1s0" 21
        , Lesson "TecConcursos" "18.02 - Requisição da Propriedade Privada" "https://www.youtube.com/watch?v=LBFl1RV27iY" 11
        , Lesson "TecConcursos" "18.03 - Ocupação provisória" "https://www.youtube.com/watch?v=cKzuFxyGAQY" 6
        , Lesson "TecConcursos" "18.04 - Limitações Administrativas" "https://www.youtube.com/watch?v=Pk2czwNgh1c" 19
        , Lesson "TecConcursos" "18.05 - Tombamento" "https://www.youtube.com/watch?v=_0uQhoycRbg" 30
        , Lesson "TecConcursos" "18.06 - Desapropriação (parte 1)" "https://www.youtube.com/watch?v=u0bSGl2_Mbw" 34
        , Lesson "TecConcursos" "18.06 - Desapropriação (parte 2)" "https://www.youtube.com/watch?v=AK4ilirjTD8" 25
        , Lesson "TecConcursos" "18.06 - Desapropriação (parte 3)" "https://www.youtube.com/watch?v=igS24uNl70E" 39
        , Lesson "TecConcursos" "18.06 - Desapropriação (parte 4)" "https://www.youtube.com/watch?v=4GlpeFt1Vz4" 29
        , Lesson "TecConcursos" "18.06 - Desapropriação (parte 5)" "https://www.youtube.com/watch?v=WgzYdTkviFc" 23
        , Lesson "TecConcursos" "18.06 - Desapropriação (parte 6)" "https://www.youtube.com/watch?v=DnBsnSBoY2g" 29
        , Lesson "TecConcursos" "18.06 - Desapropriação (parte 7)" "https://www.youtube.com/watch?v=KRM4cbIaXQE" 29
        , Lesson "TecConcursos" "18.06 - Desapropriação (parte 8)" "https://www.youtube.com/watch?v=jm5fU5SO78c" 43
        , Lesson "TecConcursos" "20.01.01 - Disposições Gerais - Lei nº 12.527-2011" "https://www.youtube.com/watch?v=ToDH6aI6sfI" 31
        , Lesson "TecConcursos" "20.01.02 - Acesso a Informações e da sua Divulgação" "https://www.youtube.com/watch?v=gSe-EpoVLbU" 22
        , Lesson "TecConcursos" "20.01.03 - Procedimento de Acesso à Informação (parte 1)" "https://www.youtube.com/watch?v=yC-qIzQS-IY" 23
        , Lesson "TecConcursos" "20.01.03 - Procedimento de Acesso à Informação (parte 2)" "https://www.youtube.com/watch?v=tUXjx2-lfmc" 20
        , Lesson "TecConcursos" "20.01.04 - Restrições de Acesso à Informação (parte 1)" "https://www.youtube.com/watch?v=zhGk4OxYVqE" 5
        , Lesson "TecConcursos" "20.01.04 - Restrições de Acesso à Informação (parte 2)" "https://www.youtube.com/watch?v=qvL4t0rnRNo" 18
        , Lesson "TecConcursos" "20.01.04 - Restrições de Acesso à Informação (parte 3)" "https://www.youtube.com/watch?v=ohunMMOJWoc" 6
        , Lesson "TecConcursos" "20.01.04 - Restrições de Acesso à Informação (parte 4)" "https://www.youtube.com/watch?v=58Qx0Md7eqY" 9
        , Lesson "TecConcursos" "20.01.04 - Restrições de Acesso à Informação (parte 5)" "https://www.youtube.com/watch?v=0J77h3NF4hY" 14
        , Lesson "TecConcursos" "20.01.05 - Responsabilidades - Lei nº 12.527-2011" "https://www.youtube.com/watch?v=U_fewD0Sp3Q" 11
        , Lesson "TecConcursos" "20.01.06 - Disposições Finais e Transitórias - Lei nº 12.527-2011" "https://www.youtube.com/watch?v=hwz_X-Kh-8Y" 14
        ]
      )
    , ( "administracao-publica"
      , [ Lesson "TecConcursos" "01.01 - Organização" "https://www.youtube.com/watch?v=3V6ht6cejoU" 16
        , Lesson "TecConcursos" "01.02 - Administração" "https://www.youtube.com/watch?v=NMQnrN1Kca0" 18
        , Lesson "TecConcursos" "01.03 - Administrador (parte 1)" "https://www.youtube.com/watch?v=v-ZOocuG5VA" 3
        , Lesson "TecConcursos" "01.03 - Administrador (parte 2)" "https://www.youtube.com/watch?v=w8L7jP1-EUk" 20
        , Lesson "TecConcursos" "01.03 - Administrador (parte 3)" "https://www.youtube.com/watch?v=A0vT6P8JgME" 24
        , Lesson "TecConcursos" "01.04 - Processo Organizacional e Funções Administrativas" "https://www.youtube.com/watch?v=XPGXAOXj-2M" 35
        , Lesson "TecConcursos" "01.05 - Eficiência, eficácia e efetividade" "https://www.youtube.com/watch?v=m7yO02caWvU" 25
        , Lesson "TecConcursos" "02.01 - Introdução à administração" "https://www.youtube.com/watch?v=Ab-aXxgHKCc" 13
        , Lesson "TecConcursos" "02.02.01 - Abordagem Clássica - Aspectos Gerais e Origens" "https://www.youtube.com/watch?v=-nFZBS55fdE" 17
        , Lesson "TecConcursos" "02.02.02 - Escola de Administração Científica" "https://www.youtube.com/watch?v=xkSuPXywHWc" 36
        , Lesson "TecConcursos" "02.02.03 - Escola de Teoria Clássica (parte 1)" "https://www.youtube.com/watch?v=0QBwxBQgP18" 33
        , Lesson "TecConcursos" "02.02.03 - Escola de Teoria Clássica (parte 2)" "https://www.youtube.com/watch?v=oRDjemke3IA" 14
        , Lesson "TecConcursos" "02.03 - Teoria das Relações Humanas" "https://www.youtube.com/watch?v=NhZpiHE887w" 30
        , Lesson "TecConcursos" "02.04.01 - Teoria neoclássica" "https://www.youtube.com/watch?v=fBfOrgYeskc" 28
        , Lesson "TecConcursos" "02.04.02 - Administração por Objetivos (APO) (parte 1)" "https://www.youtube.com/watch?v=L9-JosSUkIM" 26
        , Lesson "TecConcursos" "02.04.02 - Administração por Objetivos (APO) (parte 2)" "https://www.youtube.com/watch?v=LTpm3SALECA" 24
        , Lesson "TecConcursos" "02.05 - Teoria da Burocracia (parte 1)" "https://www.youtube.com/watch?v=Q_6s7jN-VSo" 28
        , Lesson "TecConcursos" "02.05 - Teoria da Burocracia (parte 2)" "https://www.youtube.com/watch?v=Gsz1GrjA1_U" 26
        , Lesson "TecConcursos" "02.06 - Teoria Estruturalista - Abordagem Estruturalista da Administração" "https://www.youtube.com/watch?v=oRHshbFuaf4" 28
        , Lesson "TecConcursos" "02.07 - Teoria Comportamental (parte 1)" "https://www.youtube.com/watch?v=RTi4IKovHo0" 26
        , Lesson "TecConcursos" "02.07 - Teoria Comportamental (parte 2)" "https://www.youtube.com/watch?v=57yV7wM4C-Y" 29
        , Lesson "TecConcursos" "02.08.01 - Teoria do Desenvolvimento Organizacional" "https://www.youtube.com/watch?v=hlZV6bJMW2g" 38
        , Lesson "TecConcursos" "02.08.02 - Mudança Organizacional" "https://www.youtube.com/watch?v=oFotW5tvdc0" 36
        , Lesson "TecConcursos" "02.09 - Abordagem Sistemática (parte 1)" "https://www.youtube.com/watch?v=KdvAim5dx4k" 22
        , Lesson "TecConcursos" "02.09 - Teoria dos Sistemas - Abordagem Sistêmica da Administração (parte 2)" "https://www.youtube.com/watch?v=R8LXVMSD4fY" 32
        , Lesson "TecConcursos" "02.10 - Teoria Contingencial - Abordagem Contingencial da Administração" "https://www.youtube.com/watch?v=51WLf99BpcA" 29
        , Lesson "TecConcursos" "02.11 - Papel do homem nas diversas teorias" "https://www.youtube.com/watch?v=Nm9ZV5TcQDg" 23
        , Lesson "TecConcursos" "03.01 - Convergências entre a gestão pública e a privada" "https://www.youtube.com/watch?v=ZXSk2c2C0JY" 35
        , Lesson "TecConcursos" "03.02 - Divergências entre a gestão pública e a privada" "https://www.youtube.com/watch?v=0QoS1L6oIPg" 38
        , Lesson "TecConcursos" "04.01 - Governabilidade" "https://www.youtube.com/watch?v=ETDAg63-Yhc" 23
        , Lesson "TecConcursos" "04.02 - Governança corporativa" "https://www.youtube.com/watch?v=SkohhmtquF4" 31
        , Lesson "TecConcursos" "04.03 - Governança Pública" "https://www.youtube.com/watch?v=PSVJcKnTeXI" 39
        , Lesson "TecConcursos" "04.04 - Intermediação de Interesses" "https://www.youtube.com/watch?v=NU6hmCxxQzE" 24
        , Lesson "TecConcursos" "04.05 - Política de Governança da Administração Pública Federal (parte 1)" "https://www.youtube.com/watch?v=Svn9Jktjohs" 31
        , Lesson "TecConcursos" "04.05 - Política de Governança da Administração Pública Federal (parte 2)" "https://www.youtube.com/watch?v=LlF0o53Gwyw" 14
        , Lesson "TecConcursos" "04.06 - Governo Aberto" "https://www.youtube.com/watch?v=UgeKGU7cxC8" 27
        , Lesson "TecConcursos" "05 - Accountability e Transparência" "https://www.youtube.com/watch?v=R68uWjR-10Q" 27
        , Lesson "TecConcursos" "06 - Governo eletrônico" "https://www.youtube.com/watch?v=Ig3MKek22Ag" 41
        , Lesson "TecConcursos" "07.01 - Administração Patrimonialista" "https://www.youtube.com/watch?v=xwlHTmVhkoE" 27
        , Lesson "TecConcursos" "07.02 - Administração Burocrática" "https://www.youtube.com/watch?v=5UzUXz6CZ8g" 36
        , Lesson "TecConcursos" "07.03 - Administração gerencial - Nova Gestão Pública ou modelo pós-burocrático" "https://www.youtube.com/watch?v=z4WdvYQ-Mw8" 39
        , Lesson "TecConcursos" "07.04 - Administração Societal" "https://www.youtube.com/watch?v=BEP-HGkfvx4" 28
        , Lesson "TecConcursos" "08.01 - Patrimonialismo no Brasil" "https://www.youtube.com/watch?v=ZNacuLdcEMQ" 24
        , Lesson "TecConcursos" "08.02 - Reforma Burocrática no Brasil (parte 1)" "https://www.youtube.com/watch?v=9LYjfy0aTBo" 33
        , Lesson "TecConcursos" "08.02 - Reforma Burocrática no Brasil (parte 2)" "https://www.youtube.com/watch?v=Esp4XOsaYgM" 19
        , Lesson "TecConcursos" "08.03 - Reforma Gerencial no Brasil" "https://www.youtube.com/watch?v=VHts1X-e1dM" 47
        , Lesson "TecConcursos" "09.01 - Introdução ao Processo de Planejamento" "https://www.youtube.com/watch?v=h3jZA97Fa0c" 39
        , Lesson "TecConcursos" "09.02 - Planejamento Estratégico" "https://www.youtube.com/watch?v=B2s3Z1ztC3o" 31
        , Lesson "TecConcursos" "09.03 - Intenção estratégica ou desenvolvimento institucional" "https://www.youtube.com/watch?v=QAQJgJOvbqo" 33
        , Lesson "TecConcursos" "09.04 - Diagnóstico de ambiente organizacional - Matriz SWOT" "https://www.youtube.com/watch?v=zOnl0-od_7g" 31
        , Lesson "TecConcursos" "09.05 - Matriz GUT" "https://www.youtube.com/watch?v=39wz5PknlPo" 14
        , Lesson "TecConcursos" "09.06 - Estratégia e vantagem competitiva (parte 1)" "https://www.youtube.com/watch?v=f9aKof75nn4" 31
        , Lesson "TecConcursos" "09.06 - Estratégia e vantagem competitiva (parte 2)" "https://www.youtube.com/watch?v=F12r4Wy45OA" 23
        , Lesson "TecConcursos" "09.07 - Planejamento baseado em cenários" "https://www.youtube.com/watch?v=kyK-CEMvUc0" 24
        , Lesson "TecConcursos" "09.08 - Indicadores de Desempenho" "https://www.youtube.com/watch?v=yNaqTfjnwwc" 21
        , Lesson "TecConcursos" "09.09 - Balanced Scorecard - BSC" "https://www.youtube.com/watch?v=IHkEbLSNfus" 25
        , Lesson "TecConcursos" "09.10 - Redes e Alianças" "https://www.youtube.com/watch?v=QHANTggPB8U" 28
        , Lesson "TecConcursos" "09.11 - Planejamento Tático" "https://www.youtube.com/watch?v=YbjmpdLVMNo" 23
        , Lesson "TecConcursos" "09.12 - Planejamento Operacional" "https://www.youtube.com/watch?v=iNfElty6pNs" 22
        , Lesson "TecConcursos" "09.13 - Planejamento e Estratégia no Setor Público" "https://www.youtube.com/watch?v=mVMhB7vd1y4" 28
        , Lesson "TecConcursos" "09.14 - Objetivos-Chaves para Resultados (OKR)" "https://www.youtube.com/watch?v=f-lJ-wzRQVE" 39
        , Lesson "TecConcursos" "10.01 - Desenho organizacional (conceitos, tipos, centralização, descentralização)" "https://www.youtube.com/watch?v=UR9VrcCWHmY" 32
        , Lesson "TecConcursos" "10.02 - Departamentalização" "https://www.youtube.com/watch?v=04owgFYIzqU" 16
        , Lesson "TecConcursos" "10.03.01 - Noções introdutórias de OSM" "https://www.youtube.com/watch?v=gnc0fm50eUA" 19
        , Lesson "TecConcursos" "10.03.02 - Representações gráficas - OSM" "https://www.youtube.com/watch?v=hk6cHMQlWT4" 29
        , Lesson "TecConcursos" "10.03.03 - Arranjo físico ou layout" "https://www.youtube.com/watch?v=2GnMradfDfs" 46
        , Lesson "TecConcursos" "10.03.04 - Técnicas de Levantamento de Dados e Informações" "https://www.youtube.com/watch?v=mQjUOE-pjJg" 41
        , Lesson "TecConcursos" "10.03.05 - Formulários e Manuais Administrativos" "https://www.youtube.com/watch?v=hzNA0EgMETg" 45
        , Lesson "TecConcursos" "11.01 - Introdução ao processo de direção - conceito e características" "https://www.youtube.com/watch?v=yCWPBWEk5YA" 29
        , Lesson "TecConcursos" "11.02 - Liderança (parte 1)" "https://www.youtube.com/watch?v=ThpcDtJUvnA" 33
        , Lesson "TecConcursos" "11.02 - Liderança (parte 2)" "https://www.youtube.com/watch?v=Rx9qxjYIvpo" 39
        , Lesson "TecConcursos" "11.02 - Liderança (parte 3)" "https://www.youtube.com/watch?v=kD3l6U092NM" 31
        , Lesson "TecConcursos" "11.03 - Gestão de Conflitos (parte 1)" "https://www.youtube.com/watch?v=If-j0Fhlm3I" 32
        , Lesson "TecConcursos" "11.03 - Gestão de Conflitos (parte 2)" "https://www.youtube.com/watch?v=cQ7WS4hxlrY" 19
        , Lesson "TecConcursos" "11.04 - Inteligência Emocional" "https://www.youtube.com/watch?v=hvWCEq17WUk" 43
        , Lesson "TecConcursos" "12 - Processo de Controle e Avaliação (parte 1)" "https://www.youtube.com/watch?v=nFDz87_ymZ0" 24
        , Lesson "TecConcursos" "12 - Processo de Controle e Avaliação (parte 2)" "https://www.youtube.com/watch?v=XM69MDuYk1A" 20
        , Lesson "TecConcursos" "13.01 - Desenho Organizacional (Conceitos, Tipos, Centralização e Des)" "https://www.youtube.com/watch?v=XudHSRxXXVE" 25
        , Lesson "TecConcursos" "13.02 - Clima Organizacional" "https://www.youtube.com/watch?v=1KXl9eTjK8U" 36
        , Lesson "TecConcursos" "13.03 - Cultura Organizacional" "https://www.youtube.com/watch?v=H9_AEB9SgMU" 37
        , Lesson "TecConcursos" "13.04 - Comportamento Organizacional - Motivação (parte 1)" "https://www.youtube.com/watch?v=oiZoCJtxrjg" 33
        , Lesson "TecConcursos" "13.04 - Comportamento Organizacional - Motivação (parte 2)" "https://www.youtube.com/watch?v=E6VI5vPwewY" 33
        , Lesson "TecConcursos" "13.04 - Comportamento Organizacional - Motivação (parte 3)" "https://www.youtube.com/watch?v=wA31Z6TEeHU" 28
        , Lesson "TecConcursos" "13.04 - Comportamento Organizacional - Motivação (parte 4)" "https://www.youtube.com/watch?v=iXd-r0gYk5Q" 28
        , Lesson "TecConcursos" "13.05 - Delegação e empowerment" "https://www.youtube.com/watch?v=2WbxoBsqLjM" 45
        , Lesson "TecConcursos" "13.06 - Grupos e equipes de trabalho (parte 1)" "https://www.youtube.com/watch?v=hkUzMiVDWhw" 30
        , Lesson "TecConcursos" "13.06 - Grupos e equipes de trabalho (parte 2)" "https://www.youtube.com/watch?v=VpcNPyn2EI0" 18
        , Lesson "TecConcursos" "14.01 - Comunicação no processo de gestão (parte 1)" "https://www.youtube.com/watch?v=6Zq4tHRRk4w" 33
        , Lesson "TecConcursos" "14.01 - Comunicação no processo de gestão (parte 2)" "https://www.youtube.com/watch?v=onMVMNEmRCk" 38
        , Lesson "TecConcursos" "14.02 - Comunicação na Gestão Pública e Gestão de Redes Organizacionais" "https://www.youtube.com/watch?v=cMGd0srf2dA" 32
        , Lesson "TecConcursos" "15 - Processo Decisório (parte 1)" "https://www.youtube.com/watch?v=f_KVbdt3Ov4" 31
        , Lesson "TecConcursos" "15 - Processo Decisório (parte 2)" "https://www.youtube.com/watch?v=S6xl0FFbexQ" 41
        , Lesson "TecConcursos" "16 - Gestão por Processos (parte 1)" "https://www.youtube.com/watch?v=n3dezeCW6XM" 35
        , Lesson "TecConcursos" "16 - Gestão por Processos (parte 2)" "https://www.youtube.com/watch?v=LTd5OKp5R44" 34
        , Lesson "TecConcursos" "17.01 - Conceito, Princípios, Fundamentos e Evolução da Qualidade (parte 1)" "https://www.youtube.com/watch?v=V-gd-dVatow" 34
        , Lesson "TecConcursos" "17.01 - Conceito, Princípios, Fundamentos e Evolução da Qualidade (parte 2)" "https://www.youtube.com/watch?v=-u9KH0x2XZ8" 19
        , Lesson "TecConcursos" "17.02 - Gurus da Qualidade" "https://www.youtube.com/watch?v=ROyWiK4KfGk" 31
        , Lesson "TecConcursos" "17.03 - Normas ISO" "https://www.youtube.com/watch?v=8-wcVz3ifjs" 33
        , Lesson "TecConcursos" "17.04.01 - Diagrama de Causa e Efeito - Ishikawa" "https://www.youtube.com/watch?v=yQ0-9rE8YtY" 28
        , Lesson "TecConcursos" "17.04.02 - Plano 5W2h" "https://www.youtube.com/watch?v=rEdFrliv4ys" 29
        , Lesson "TecConcursos" "17.04.03 - Método 5S" "https://www.youtube.com/watch?v=tJyx_TGaGnU" 24
        , Lesson "TecConcursos" "17.04.04 - Diagrama de Pareto" "https://www.youtube.com/watch?v=d6EvIoXCaxY" 23
        , Lesson "TecConcursos" "17.04.05 - 14 princípios de Deming" "https://www.youtube.com/watch?v=Vuj1h-GvMfg" 34
        , Lesson "TecConcursos" "17.04.06 - Benchmarking" "https://www.youtube.com/watch?v=-hdTmsB9uw8" 33
        , Lesson "TecConcursos" "17.04.07 - Brainstorming e Brainwriting" "https://www.youtube.com/watch?v=5379CcPw0NM" 31
        , Lesson "TecConcursos" "17.04.08 - Reengenharia" "https://www.youtube.com/watch?v=J7StOH44JpM" 31
        , Lesson "TecConcursos" "17.04.09 - Outros Métodos e Ferramentas de Gestão de Qualidade" "https://www.youtube.com/watch?v=MyhGDa8mIZw" 31
        , Lesson "TecConcursos" "17.05 - Modelo de Excelência Gerencial - FNQ" "https://www.youtube.com/watch?v=u0Wbty24leU" 22
        , Lesson "TecConcursos" "17.06 - Excelência e Qualidade nos Serviços Públicos (parte 1)" "https://www.youtube.com/watch?v=zywIDJ4-V0k" 38
        , Lesson "TecConcursos" "17.06 - Excelência e Qualidade nos Serviços Públicos (parte 2)" "https://www.youtube.com/watch?v=aq7G5IPuyXo" 39
        , Lesson "TecConcursos" "17.07 - Gestão para Resultados" "https://www.youtube.com/watch?v=HZFoP9LoRb0" 26
        , Lesson "TecConcursos" "17.08 - Qualidade no atendimento ao público" "https://www.youtube.com/watch?v=LMCRKa_MssU" 25
        , Lesson "TecConcursos" "17.09 - Gerenciamento pelas Diretrizes" "https://www.youtube.com/watch?v=n0dnXOgtBE4" 27
        , Lesson "TecConcursos" "18 - Gestão do Conhecimento" "https://www.youtube.com/watch?v=74UaU8KGZVM" 43
        , Lesson "TecConcursos" "19 - Educação Corporativa" "https://www.youtube.com/watch?v=Nu4SJLbAOB4" 30
        , Lesson "TecConcursos" "20 - Coaching, Tutoria e Aconselhamento" "https://www.youtube.com/watch?v=Cki67oWS4VI" 31
        , Lesson "TecConcursos" "21 - Empreendedorismo Governamental" "https://www.youtube.com/watch?v=WumujKKy0-w" 32
        , Lesson "TecConcursos" "23 - Marketing (parte 1)" "https://www.youtube.com/watch?v=mjPxp7b1XgU" 49
        , Lesson "TecConcursos" "23 - Marketing (parte 2)" "https://www.youtube.com/watch?v=ZuFo8zrZMgk" 48
        , Lesson "TecConcursos" "23 - Marketing (parte 3)" "https://www.youtube.com/watch?v=uCFTB7e3rS4" 43
        , Lesson "TecConcursos" "24.01 - Relações de Equilíbrio entre Indivíduo e Organização" "https://www.youtube.com/watch?v=mwYQih3XtQ4" 23
        , Lesson "TecConcursos" "24.02 - Gerenciamento da Diversidade nas Organizações" "https://www.youtube.com/watch?v=hKxucECwfNs" 23
        , Lesson "TecConcursos" "24.03 - Área de Gestão de Pessoas" "https://www.youtube.com/watch?v=dUygWKG8fa8" 35
        , Lesson "TecConcursos" "24.04 - Modelos Básicos de Gestão de Pessoas" "https://www.youtube.com/watch?v=oi9pyO8etJQ" 29
        , Lesson "TecConcursos" "24.05 - Evolução e Tendências da Área de Gestão de Pessoas no Cenário Mundial" "https://www.youtube.com/watch?v=d6PL9DnISTw" 44
        , Lesson "TecConcursos" "24.06 - Evolução da Área de Gestão de Pessoas no Contexto Nacional" "https://www.youtube.com/watch?v=lCSOmM6PYq0" 39
        , Lesson "TecConcursos" "24.07 - Objetivos, Funções e Desafios da Área de Gestão de Pessoas" "https://www.youtube.com/watch?v=lFeuJQI9kds" 33
        , Lesson "TecConcursos" "24.08 - Gestão Estratégica de Pessoas e Planejamento Estratégico de Pessoas" "https://www.youtube.com/watch?v=NyURdx5yppU" 30
        , Lesson "TecConcursos" "24.09 - Princípio da Responsabilidade de Linha e Função de Staff" "https://www.youtube.com/watch?v=N237pglDV0A" 35
        , Lesson "TecConcursos" "24.10 - Hierarquia de Decisões na área de Gestão de Pessoas" "https://www.youtube.com/watch?v=TVVn0Tf3Zt8" 25
        , Lesson "TecConcursos" "24.11 - Terceirização" "https://www.youtube.com/watch?v=L_kkW44-eKY" 32
        , Lesson "TecConcursos" "24.12 - Subsistemas de Gestão de Pessoas" "https://www.youtube.com/watch?v=qylxO3-RIdc" 27
        , Lesson "TecConcursos" "24.13 - Recrutamento (parte 1)" "https://www.youtube.com/watch?v=qlb0360tnqo" 30
        , Lesson "TecConcursos" "24.13 - Recrutamento (parte 2)" "https://www.youtube.com/watch?v=FMFkWwrSd7I" 33
        , Lesson "TecConcursos" "24.13 - Recrutamento (parte 3)" "https://www.youtube.com/watch?v=fP2EZl32VlM" 35
        , Lesson "TecConcursos" "24.14 - Seleção" "https://www.youtube.com/watch?v=qQV6qNiSxFg" 37
        , Lesson "TecConcursos" "24.15 - Análise e Desenho de Cargos" "https://www.youtube.com/watch?v=0yEglbZrn2c" 33
        , Lesson "TecConcursos" "24.16 - Desempenho - Gestão de pessoas (parte 1)" "https://www.youtube.com/watch?v=iSn3Ro8h9Os" 32
        , Lesson "TecConcursos" "24.16 - Desempenho - Gestão de pessoas (parte 2)" "https://www.youtube.com/watch?v=0Vvbl0RUQy8" 32
        , Lesson "TecConcursos" "24.17 - Remuneração (parte 1)" "https://www.youtube.com/watch?v=sg9n9gXX7WQ" 27
        , Lesson "TecConcursos" "24.17 - Remuneração (parte 2)" "https://www.youtube.com/watch?v=CGo1y_E5zSA" 20
        , Lesson "TecConcursos" "24.18 - Benefícios e Incentivos" "https://www.youtube.com/watch?v=pVkDSHU8we4" 38
        , Lesson "TecConcursos" "24.03 - Área de Gestão de Pessoas" "https://www.youtube.com/watch?v=vnRo8FeMLAw" 37
        , Lesson "TecConcursos" "24.19 - Treinamento, Desenvolvimento e Educação (parte 1)" "https://www.youtube.com/watch?v=jEZ7mcdBow4" 28
        , Lesson "TecConcursos" "24.19 - Treinamento, Desenvolvimento e Educação (parte 2)" "https://www.youtube.com/watch?v=b7K3BeSSyVE" 39
        , Lesson "TecConcursos" "24.20 - Qualidade de Vida no Trabalho" "https://www.youtube.com/watch?v=_B_KQAe5MV8" 30
        , Lesson "TecConcursos" "24.21.02 - Política Nacional de Desenvolvimento de Pessoas (parte 1)" "https://www.youtube.com/watch?v=lofNY_r5XTM" 26
        , Lesson "TecConcursos" "24.21.02 - Política Nacional de Desenvolvimento de Pessoas (parte 2)" "https://www.youtube.com/watch?v=0GNqqI1ujRU" 30
        , Lesson "TecConcursos" "24.21.03 - Decreto nº 7.133/2010" "https://www.youtube.com/watch?v=88Clci2P_5Q" 29
        , Lesson "TecConcursos" "24.21.04 - SIAPE" "https://www.youtube.com/watch?v=hhyJlFbQyYA" 16
        , Lesson "TecConcursos" "24.22 - Organização do Trabalho e do Tempo" "https://www.youtube.com/watch?v=ZEj5_UxcJfI" 51
        , Lesson "TecConcursos" "24.23 - Sistemas de Informações Gerenciais" "https://www.youtube.com/watch?v=dbD8pqdBeI4" 26
        , Lesson "TecConcursos" "25 - Gestão por Competências (parte 1)" "https://www.youtube.com/watch?v=G9ycr7ydOUQ" 20
        , Lesson "TecConcursos" "25 - Gestão por Competências (parte 2)" "https://www.youtube.com/watch?v=UcNSOkXtYLU" 25
        , Lesson "TecConcursos" "27 - Coordenação" "https://www.youtube.com/watch?v=itRu4OeuzZ4" 30
        , Lesson "TecConcursos" "26.01 - Conceitos e Teorias de Inovação e Empreendorismo (parte 1)" "https://www.youtube.com/watch?v=FLSN6O0PFMA" 24
        , Lesson "TecConcursos" "26.01 - Conceitos e Teorias de Inovação e Empreendorismo (parte 2)" "https://www.youtube.com/watch?v=CELjx0jBECg" 24
        , Lesson "TecConcursos" "26.02 - Intraempreendedorismo" "https://www.youtube.com/watch?v=9X0-IsOol80" 34
        , Lesson "TecConcursos" "26.03 - Design Thinking" "https://www.youtube.com/watch?v=BwdKowPS2vs" 32
        , Lesson "TecConcursos" "26.04 - Design de Serviços" "https://www.youtube.com/watch?v=tWmNN_94hzQ" 31
        , Lesson "TecConcursos" "26.05 - Pensamento Computacional" "https://www.youtube.com/watch?v=P3D9AH4sX0Q" 27
        , Lesson "TecConcursos" "29 - Responsabilidade Social Corporativa" "https://www.youtube.com/watch?v=8RaRjSy6kU4" 28
        , Lesson "TecConcursos" "30 - Processos Participativos da Gestão Pública" "https://www.youtube.com/watch?v=PjpzX6v62WM" 48
        , Lesson "TecConcursos" "32 - Aprimoramento da Administração Federal - Decreto nº 9.739/2019 (parte 1)" "https://www.youtube.com/watch?v=1Mo8Kh1xcok" 14
        , Lesson "TecConcursos" "32 - Aprimoramento da Administração Federal - Decreto nº 9.739/2019 (parte 2)" "https://www.youtube.com/watch?v=_6qMLWmDxDk" 33
        ]
      )
    , ( "redacao-concursos"
      , [ Lesson "JC Concursos" "Aula 01 - Estruturas textuais. Tipologia textual I" "https://www.youtube.com/watch?v=HrkSdQBOsoA" 24
      , Lesson "JC Concursos" "Aula 02 - Estruturas textuais. Tipologia textual II" "https://www.youtube.com/watch?v=Lergp6CRWKs" 32
      , Lesson "JC Concursos" "Aula 03 - Estruturas textuais. Dissertação e sua estrutura" "https://www.youtube.com/watch?v=o6CT2zPL0Xc" 29
      , Lesson "JC Concursos" "Aula 04 - Estruturas textuais. Dissertação e suas características" "https://www.youtube.com/watch?v=qYzT-JTIMZM" 27
      , Lesson "JC Concursos" "Aula 05 - Estruturas padrão. Dissertação ortodoxa" "https://www.youtube.com/watch?v=DIsnWBfY_Q8" 32
      , Lesson "JC Concursos" "Aula 06 - Palavra chave" "https://www.youtube.com/watch?v=44Vm1b8nMjQ" 26
      , Lesson "JC Concursos" "Aula 07 - Ideia chave" "https://www.youtube.com/watch?v=a6vdJflKbLA" 31
      , Lesson "JC Concursos" "Aula 08 - Estrutura do parágrafo padrão" "https://www.youtube.com/watch?v=bU9ySvXCoFw" 28
      , Lesson "JC Concursos" "Aula 09 - Elaboração do texto. Projeto arroz com feijão" "https://www.youtube.com/watch?v=MQAjZu3J1k8" 30
      , Lesson "JC Concursos" "Aula 10 - Elaboração do texto. Cuidando do vocabulário" "https://www.youtube.com/watch?v=Yrqd_G4RR48" 27
      , Lesson "JC Concursos" "Aula 11 - Projeto de texto I" "https://www.youtube.com/watch?v=9M1jGXzudyM" 29
      , Lesson "JC Concursos" "Aula 12 - Projeto de texto II" "https://www.youtube.com/watch?v=q78qDqGVcmI" 30
      , Lesson "JC Concursos" "Aula 13 - Coesão e Coerência" "https://www.youtube.com/watch?v=ghSI8c5gZnk" 28
      , Lesson "JC Concursos" "Aula 14 - Pronomes relativos" "https://www.youtube.com/watch?v=6Ekd898BUQc" 32
      , Lesson "JC Concursos" "Aula 15 - Conjunções" "https://www.youtube.com/watch?v=Ai-C3sirAS4" 30
      , Lesson "JC Concursos" "Aula 16 - Paralelismo e Progressão discursiva" "https://www.youtube.com/watch?v=ZSX3fujAXq0" 31
      , Lesson "JC Concursos" "Aula 17 - Introdução e Conclusão Dissertativa" "https://www.youtube.com/watch?v=ML4_GCPXH7Y" 30
      , Lesson "JC Concursos" "Aula 18 - Desenvolvimento" "https://www.youtube.com/watch?v=jKvH0ZFn1JY" 28
        ]
      )
    , ( "direito-civil"
      , [ Lesson "Prof. Salomão Resedá" "Aula 1.1 - LINDB" "https://www.youtube.com/watch?v=4DS9wcgIiyc" 31
        , Lesson "Prof. Salomão Resedá" "Aula 1.2 - LINDB" "https://www.youtube.com/watch?v=6P2yE9H10yE" 32
        , Lesson "Prof. Salomão Resedá" "Aula 2.1 - Pessoa Natural" "https://www.youtube.com/watch?v=tVwKE-dOO-E" 35
        , Lesson "Prof. Salomão Resedá" "Aula 2.2 - Pessoa Natural" "https://www.youtube.com/watch?v=KtbndpCMOQg" 39
        , Lesson "Prof. Salomão Resedá" "Aula 2.3 - Pessoa Natural" "https://www.youtube.com/watch?v=JIln4oXjEPg" 19
        , Lesson "Prof. Salomão Resedá" "Aula 3.1 - Pessoa Jurídica" "https://www.youtube.com/watch?v=ggCyXSVG36w" 32
        , Lesson "Prof. Salomão Resedá" "Aula 3.2 - Pessoa Jurídica" "https://www.youtube.com/watch?v=flKiTv1KBgY" 43
        , Lesson "Prof. Salomão Resedá" "Aula 4.1 - Bens" "https://www.youtube.com/watch?v=c7y703f8yAo" 33
        , Lesson "Prof. Salomão Resedá" "Aula 4.2 - Bens" "https://www.youtube.com/watch?v=IS0G2WEglYE" 35
        , Lesson "Prof. Salomão Resedá" "Aula 5.1 - Fatos Jurídicos" "https://www.youtube.com/watch?v=6v9UOnhTfOA" 35
        , Lesson "Prof. Salomão Resedá" "Aula 5.2 - Fatos Jurídicos" "https://www.youtube.com/watch?v=_NzVE0dqJnE" 42
        , Lesson "Prof. Salomão Resedá" "Aula 6.1 - Invalidade do Negócio Jurídico" "https://www.youtube.com/watch?v=2YYbd5shBlI" 34
        , Lesson "Prof. Salomão Resedá" "Aula 6.2 - Invalidade do Negócio Jurídico" "https://www.youtube.com/watch?v=n2RLOTd-4vM" 38
        , Lesson "Prof. Salomão Resedá" "Aula 7.1 - Prescrição e Decadência" "https://www.youtube.com/watch?v=5JV8mfr5KU0" 32
        , Lesson "Prof. Salomão Resedá" "Aula 7.2 - Prescrição e Decadência" "https://www.youtube.com/watch?v=diLq7kPJMa0" 32
        , Lesson "Prof. Rafael Bizelli" "Aula 8.1 - Obrigações" "https://www.youtube.com/watch?v=34oYWsxh5Bk" 35
        , Lesson "Prof. Rafael Bizelli" "Aula 8.2 - Obrigações" "https://www.youtube.com/watch?v=boRdLjSXGGo" 34
        , Lesson "Prof. Rafael Bizelli" "Aula 9.1 - Obrigações" "https://www.youtube.com/watch?v=Zon0LIYSOU8" 37
        , Lesson "Prof. Rafael Bizelli" "Aula 9.2 - Obrigações" "https://www.youtube.com/watch?v=hHm6_GMsnHQ" 34
        , Lesson "Prof. Rafael Bizelli" "Aula 10.1 - Obrigações" "https://www.youtube.com/watch?v=5M97xbmIKYA" 37
        , Lesson "Prof. Rafael Bizelli" "Aula 10.2 - Obrigações" "https://www.youtube.com/watch?v=rT5G3OO-KQE" 33
        , Lesson "Prof. Rafael Bizelli" "Aula 11 - Obrigações" "https://www.youtube.com/watch?v=F6Q_QtJ5_Ro" 49
        , Lesson "Prof. Rafael Bizelli" "Aula 12.1 - Contratos" "https://www.youtube.com/watch?v=PXgAMSTsVfM" 32
        , Lesson "Prof. Rafael Bizelli" "Aula 12.2 - Contratos" "https://www.youtube.com/watch?v=SK_3pdocaRk" 26
        , Lesson "Prof. Rafael Bizelli" "Aula 13.1 - Contratos" "https://www.youtube.com/watch?v=by7JbYPQGtY" 31
        , Lesson "Prof. Rafael Bizelli" "Aula 14.1 - Contratos" "https://www.youtube.com/watch?v=CCtyV7s_Ns0" 32
        , Lesson "Prof. Rafael Bizelli" "Aula 14.2 - Contratos" "https://www.youtube.com/watch?v=WzjxK4kM3yQ" 34
        , Lesson "Prof. Rafael Bizelli" "Aula 15.1 - Contratos" "https://www.youtube.com/watch?v=qikD0VAK_tY" 32
        , Lesson "Prof. Rafael Bizelli" "Aula 15.2 - Contratos" "https://www.youtube.com/watch?v=tNjrRygoBtg" 33
        , Lesson "Prof. Rafael Bizelli" "Aula 15.3 - Contratos" "https://www.youtube.com/watch?v=k20R8RTnECA" 37
        , Lesson "Prof. Rafael Bizelli" "Aula 16.1 - Responsabilidade Civil" "https://www.youtube.com/watch?v=QsI8pLHij_U" 31
        , Lesson "Prof. Rafael Bizelli" "Aula 16.2 - Responsabilidade Civil" "https://www.youtube.com/watch?v=LHLlKS2KdYw" 33
        , Lesson "Prof. Rafael Bizelli" "Aula 17.1 - Responsabilidade Civil" "https://www.youtube.com/watch?v=76WX9O73D4s" 34
        , Lesson "Prof. Rafael Bizelli" "Aula 17.2 - Responsabilidade Civil" "https://www.youtube.com/watch?v=M5XpDLsrtiA" 23
        , Lesson "Prof. Salomão Resedá" "Aula 18.1 - Direitos Reais" "https://www.youtube.com/watch?v=P3-u7xfddp0" 31
        , Lesson "Prof. Salomão Resedá" "Aula 18.2 - Direitos Reais" "https://www.youtube.com/watch?v=HGAcPT68lsc" 30
        , Lesson "Prof. Salomão Resedá" "Aula 19.1 - Teoria Geral da Posse" "https://www.youtube.com/watch?v=Skzf9iMbqzw" 32
        , Lesson "Prof. Salomão Resedá" "Aula 19.2 - Teoria Geral da Posse" "https://www.youtube.com/watch?v=0osDbr9oe6I" 31
        , Lesson "Prof. Carolina Fernandes" "Aula 20.1 - Direito da Família" "https://www.youtube.com/watch?v=5dp1KhfflRw" 31
        , Lesson "Prof. Carolina Fernandes" "Aula 20.2 - Direito da Família" "https://www.youtube.com/watch?v=_FYrBtYJu4k" 31
        , Lesson "Prof. Carolina Fernandes" "Aula 21.2 - Direito da Família" "https://www.youtube.com/watch?v=prjtdUUuTp0" 26
        , Lesson "Prof. Carolina Fernandes" "Aula 21.1 - Direito da Família" "https://www.youtube.com/watch?v=QFbYqHrl7H8" 32
        , Lesson "Prof. Carolina Fernandes" "Aula 22.1 - Direito da Família" "https://www.youtube.com/watch?v=Nf87E36k1Fc" 29
        , Lesson "Prof. Carolina Fernandes" "Aula 22.2 - Direito da Família" "https://www.youtube.com/watch?v=PhSbnvbOBJg" 16
        , Lesson "Prof. Carolina Fernandes" "Aula 23.1 - Direito das Sucessões" "https://www.youtube.com/watch?v=Lylr0nnKdVM" 30
        , Lesson "Prof. Carolina Fernandes" "Aula 23.2 - Direito das Sucessões" "https://www.youtube.com/watch?v=tla3iK7T5m0" 31
        , Lesson "Prof. Carolina Fernandes" "Aula 24.1 - Direito das Sucessões" "https://www.youtube.com/watch?v=mv7x_77emcE" 29
        , Lesson "Prof. Carolina Fernandes" "Aula 24.2 - Direito das Sucessões" "https://www.youtube.com/watch?v=GBSOzk9qHbI" 25
        , Lesson "Prof. Carolina Fernandes" "Aula 25.1 - Direito das Sucessões" "https://www.youtube.com/watch?v=dQaZQa57zrA" 31
        , Lesson "Prof. Carolina Fernandes" "Aula 25.2 - Direito das Sucessões" "https://www.youtube.com/watch?v=cW_E6HiGA_o" 26
        ]
      )
    , ( "processo-civil"
      , [ Lesson "Prof. Erick Vidigal" "Aula 01 - Jurisdição (Parte I)" "https://www.youtube.com/watch?v=WW2_g6hU0-k" 43
        , Lesson "Prof. Erick Vidigal" "Aula 02 - Jurisdição (Parte II)" "https://www.youtube.com/watch?v=8AAPxzNgj-w" 35
        , Lesson "Prof. Erick Vidigal" "Aula 03 - Panorama Estrutural do Novo CPC e Aplicação das Normas Processuais" "https://www.youtube.com/watch?v=8QXgmN8ioqQ" 28
        , Lesson "Prof. Erick Vidigal" "Aula 04 - Bases Principiológicas do Novo CPC (Parte I)" "https://www.youtube.com/watch?v=srYsQt5zfkU" 27
        , Lesson "Prof. Erick Vidigal" "Aula 05 - Bases Principiológicas do Novo CPC (Parte II)" "https://www.youtube.com/watch?v=U6WkpYQwAhQ" 38
        , Lesson "Prof. Erick Vidigal" "Aula 06 - Ação (Parte I)" "https://www.youtube.com/watch?v=DQOb9HNtmWo" 26
        , Lesson "Prof. Erick Vidigal" "Aula 07 - Ação (Parte II)" "https://www.youtube.com/watch?v=0cmH36vkZC0" 32
        , Lesson "Prof. Erick Vidigal" "Aula 08 - Competência (Parte I)" "https://www.youtube.com/watch?v=lHuAH3M9DZM" 33
        , Lesson "Prof. Erick Vidigal" "Aula 09 - Competência (Parte II)" "https://www.youtube.com/watch?v=svSPt-KA2Zo" 21
        , Lesson "Prof. Erick Vidigal" "Aula 10 - Partes e Procuradores (Parte I)" "https://www.youtube.com/watch?v=u1sz5zpQIqk" 25
        , Lesson "Prof. Erick Vidigal" "Aula 11 - Partes e Procuradores (Parte II)" "https://www.youtube.com/watch?v=cAYHItfLCds" 37
        , Lesson "Prof. Erick Vidigal" "Aula 12 - Deveres e Responsabilidades" "https://www.youtube.com/watch?v=qH0pTS4W10Q" 28
        , Lesson "Prof. Erick Vidigal" "Aula 13 - Litisconsórcio" "https://www.youtube.com/watch?v=lIMOy_6IPA8" 30
        , Lesson "Prof. Erick Vidigal" "Aula 14 - Intervenção de Terceiros (Parte I)" "https://www.youtube.com/watch?v=Ad8LB8ydQAg" 36
        , Lesson "Prof. Erick Vidigal" "Aula 15 - Intervenção de Terceiros (Parte II)" "https://www.youtube.com/watch?v=fe08goshUQU" 38
        , Lesson "Prof. Erick Vidigal" "Aula 16 - Juiz (Parte I)" "https://www.youtube.com/watch?v=9u5M3g5ff-k" 32
        , Lesson "Prof. Erick Vidigal" "Aula 17 - Juiz (Parte II)" "https://www.youtube.com/watch?v=s79QfAjk6s4" 31
        , Lesson "Prof. Erick Vidigal" "Aula 18 - Ministério Público, Defensoria Pública e Advocacia Pública" "https://www.youtube.com/watch?v=6tbtbrIfES8" 26
        , Lesson "Prof. Erick Vidigal" "Aula 19 - Atos Processuais - Tempo e Lugar" "https://www.youtube.com/watch?v=qkIdDc_Ees0" 28
        , Lesson "Prof. Erick Vidigal" "Aula 20 - Comunicação dos Atos Processuais (Parte I)" "https://www.youtube.com/watch?v=Uwn_hVJVNhM" 31
        , Lesson "Prof. Erick Vidigal" "Aula 21 - Comunicação dos Atos Processuais (Parte II)" "https://www.youtube.com/watch?v=9Fay56c_1ag" 25
        , Lesson "Prof. Erick Vidigal" "Aula 22 - Tutelas Provisórias (Parte I)" "https://www.youtube.com/watch?v=FlFcOj1aqjc" 39
        , Lesson "Prof. Erick Vidigal" "Aula 23 - Tutelas Provisórias (Parte II)" "https://www.youtube.com/watch?v=Gfy5bPbfUAc" 34
        , Lesson "Prof. Erick Vidigal" "Aula 24 - Tutelas Provisórias (Parte III)" "https://www.youtube.com/watch?v=OzhgUnwW_7M" 39
        , Lesson "Prof. Erick Vidigal" "Aula 25 - Mediação e Conciliação (Parte I)" "https://www.youtube.com/watch?v=CJhfGC2UWkI" 30
        , Lesson "Prof. Erick Vidigal" "Aula 26 - Mediação e Conciliação (Parte II)" "https://www.youtube.com/watch?v=d-q_QUGDQcE" 46
        , Lesson "Prof. Erick Vidigal" "Aula 27 - Petição Inicial (Parte I)" "https://www.youtube.com/watch?v=HtAZ1W-nUqk" 34
        , Lesson "Prof. Erick Vidigal" "Aula 28 - Petição Inicial (Parte II)" "https://www.youtube.com/watch?v=53hc3VYKWg4" 26
        , Lesson "Prof. Erick Vidigal" "Aula 29 - Petição Inicial (Parte III)" "https://www.youtube.com/watch?v=qCNjXWEJ_7s" 26
        , Lesson "Prof. Erick Vidigal" "Aula 30 - Resposta do Réu (Parte I)" "https://www.youtube.com/watch?v=hePXg7y0wCM" 29
        , Lesson "Prof. Erick Vidigal" "Aula 31 - Resposta do Réu (Parte II)" "https://www.youtube.com/watch?v=Im3FXALPvdA" 34
        , Lesson "Prof. Erick Vidigal" "Aula 32 - Resposta do Réu (Parte III)" "https://www.youtube.com/watch?v=L-CrYt6zSMg" 33
        , Lesson "Prof. Erick Vidigal" "Aula 33 - Providências Preliminares" "https://www.youtube.com/watch?v=dG8PXFubmnw" 25
        , Lesson "Prof. Erick Vidigal" "Aula 34 - Julgamento Conforme o Estado do Processo" "https://www.youtube.com/watch?v=YUPYMXDQTrY" 31
        , Lesson "Prof. Erick Vidigal" "Aula 35 - Saneamento do Processo" "https://www.youtube.com/watch?v=MJawav199rQ" 33
        , Lesson "Prof. Erick Vidigal" "Aula 36 - Audiência de Instrução" "https://www.youtube.com/watch?v=3tz-WycOXxI" 34
        , Lesson "Prof. Erick Vidigal" "Aula 37 - Provas (Parte I)" "https://www.youtube.com/watch?v=fQ8JGm4M8tE" 30
        , Lesson "Prof. Erick Vidigal" "Aula 38 - Provas (Parte II)" "https://www.youtube.com/watch?v=V1fVUvhvWK4" 41
        , Lesson "Prof. Erick Vidigal" "Aula 39 - Provas (Parte III)" "https://www.youtube.com/watch?v=mzDk6fHaAT8" 33
        , Lesson "Prof. Erick Vidigal" "Aula 40 - Provas (Parte IV)" "https://www.youtube.com/watch?v=nDuCquTg6NM" 32
        , Lesson "Prof. Erick Vidigal" "Aula 41 - Provas (Parte V)" "https://www.youtube.com/watch?v=7kem-7DDbzQ" 51
        , Lesson "Prof. Erick Vidigal" "Aula 42 - Provas (Parte VI)" "https://www.youtube.com/watch?v=xe7QtB7xwTw" 35
        , Lesson "Prof. Erick Vidigal" "Aula 43 - Sentença" "https://www.youtube.com/watch?v=C-2rlOG3Rbk" 32
        , Lesson "Prof. Erick Vidigal" "Aula 44 - Remessa Necessária e Obrigação de Fazer, não Fazer e Entregar Coisa" "https://www.youtube.com/watch?v=w9vsQllkR-c" 26
        , Lesson "Prof. Erick Vidigal" "Aula 45 - Coisa Julgada" "https://www.youtube.com/watch?v=2hwSnR2Nn6I" 27
        , Lesson "Prof. Erick Vidigal" "Aula 46 - Liquidação de Sentença" "https://www.youtube.com/watch?v=IfBb7b_b0S0" 26
        , Lesson "Prof. Erick Vidigal" "Aula 47 - Cumprimento de Sentença Disposições gerais" "https://www.youtube.com/watch?v=6GyW3Ge6HTw" 24
        , Lesson "Prof. Erick Vidigal" "Aula 48 - Cumprimento Provisório de Sentença Obrigação de Pagar Quantia Certa" "https://www.youtube.com/watch?v=lNveakWW54I" 22
        , Lesson "Prof. Erick Vidigal" "Aula 49 - Cumprimento Definitivo de Sentença Obrigação de Pagar Quantia Certa (Parte I)" "https://www.youtube.com/watch?v=CRfOhJgXgDE" 32
        , Lesson "Prof. Erick Vidigal" "Aula 50 - Cumprimento Definitivo de Sentença Obrigação de Pagar Quantia Certa (Parte II)" "https://www.youtube.com/watch?v=vmdH1j8d7MA" 27
        , Lesson "Prof. Erick Vidigal" "Aula 51 - Cumprimento de Sentença Obrigação de Prestar Alimentos" "https://www.youtube.com/watch?v=YQkCwf3SwM4" 37
        , Lesson "Prof. Erick Vidigal" "Aula 52 - Cumprimento de Sentença Obrigação de Pagar Quantia Certa Contra Fazenda Pública" "https://www.youtube.com/watch?v=6UINeg37v50" 20
        , Lesson "Prof. Erick Vidigal" "Aula 53 - Cumprimento de Sentença Obrigação de Fazer ou Não Fazer e Entregar Coisa" "https://www.youtube.com/watch?v=LN-wlvtXoh0" 26
        , Lesson "Prof. Erick Vidigal" "Aula 54 - Ação de Consignação de Pagamento" "https://www.youtube.com/watch?v=2sQb5_rqUIs" 25
        , Lesson "Prof. Erick Vidigal" "Aula 55 - Ação de Exigir Contas" "https://www.youtube.com/watch?v=vEOu0oG2pdE" 12
        , Lesson "Prof. Erick Vidigal" "Aula 56 - Ações Possessórias" "https://www.youtube.com/watch?v=PYbeRnu1_2c" 25
        , Lesson "Prof. Erick Vidigal" "Aula 57 - Ação de Divisão e Demarcação de Terras Particulares (Parte I)" "https://www.youtube.com/watch?v=RyD2OESiJa0" 12
        , Lesson "Prof. Erick Vidigal" "Aula 58 - Ação de Divisão e Demarcação de Terras Particulares (Parte II)" "https://www.youtube.com/watch?v=qsKWcAHPm_4" 16
        , Lesson "Prof. Erick Vidigal" "Aula 59 - Ação de Divisão e Demarcação de Terras Particulares (Parte III)" "https://www.youtube.com/watch?v=7sdvj3XKQsg" 13
        , Lesson "Prof. Erick Vidigal" "Aula 60 - Ação de Dissolução Parcial de Sociedade" "https://www.youtube.com/watch?v=4Bzfy5zVajo" 14
        , Lesson "Prof. Erick Vidigal" "Aula 62 - Embargos de Terceiros" "https://www.youtube.com/watch?v=aWXL-UN9Muw" 19
        , Lesson "Prof. Erick Vidigal" "Aula 63 - Oposição" "https://www.youtube.com/watch?v=6IBigKLIXyY" 10
        , Lesson "Prof. Erick Vidigal" "Aula 65 - Ações de Família" "https://www.youtube.com/watch?v=VbxdJu6IAuk" 16
        , Lesson "Prof. Erick Vidigal" "Aula 66 - Ação Monitória" "https://www.youtube.com/watch?v=nnObpl6ESGg" 21
        , Lesson "Prof. Erick Vidigal" "Aula 67 - Homologação do Penhor Legal" "https://www.youtube.com/watch?v=u03mITrf_Fo" 14
        , Lesson "Prof. Erick Vidigal" "Aula 69 - Restauração de Autos" "https://www.youtube.com/watch?v=jD3aI6dsCNs" 11
        , Lesson "Prof. Erick Vidigal" "Aula 70 - Execução Parte Geral" "https://www.youtube.com/watch?v=l9c6UDW5mwQ" 46
        , Lesson "Prof. Erick Vidigal" "Aula 71 - Penhora de Bens" "https://www.youtube.com/watch?v=q7pgMjE5MKI" 30
        , Lesson "Prof. Erick Vidigal" "Aula 72 - Embargos à Execução" "https://www.youtube.com/watch?v=5P1td6iGXYA" 23
        , Lesson "Prof. Erick Vidigal" "Aula 73 - Execução por Quantia Certa" "https://www.youtube.com/watch?v=jo_DFEgL-Q4" 24
        , Lesson "Prof. Erick Vidigal" "Aula 74 - Execução para Entrega de Coisa e Execução de Obrigação de Fazer e/ou de Não Fazer" "https://www.youtube.com/watch?v=S5X_cpr4I6s" 27
        , Lesson "Prof. Erick Vidigal" "Aula 75 - Execução Suspensão e Extinção" "https://www.youtube.com/watch?v=42_e6KRCjZ4" 13
        , Lesson "Prof. Erick Vidigal" "Aula 76 - O Processo nos Tribunais" "https://www.youtube.com/watch?v=t8okRDWHr7I" 42
        , Lesson "Prof. Erick Vidigal" "Aula 77 - Incidente de Assunção de Competência - IAC" "https://www.youtube.com/watch?v=UFsZb0aFSdY" 25
        , Lesson "Prof. Erick Vidigal" "Aula 78 - Incidentes de Argüição de Inconstitucionalidade" "https://www.youtube.com/watch?v=rM2607zsCVk" 27
        , Lesson "Prof. Erick Vidigal" "Aula 79 - Conflito de Competência" "https://www.youtube.com/watch?v=vepzdVzBgHE" 25
        , Lesson "Prof. Erick Vidigal" "Aula 80 - Homologação de Decisão Estrangeira e Conexão do Exequatur à Carta Rogatória" "https://www.youtube.com/watch?v=duHkzFvLXIk" 25
        , Lesson "Prof. Erick Vidigal" "Aula 81 - Ação Rescisória (Parte I)" "https://www.youtube.com/watch?v=PrNnOe5wTCM" 13
        , Lesson "Prof. Erick Vidigal" "Aula 82 - Ação Rescisória (Parte II)" "https://www.youtube.com/watch?v=6lX4rn0bUHI" 33
        , Lesson "Prof. Erick Vidigal" "Aula 83 - Incidente de Resolução de Demandas Repetitivas (IRDR)" "https://www.youtube.com/watch?v=glO-wgSSA54" 28
        , Lesson "Prof. Erick Vidigal" "Aula 84 - Reclamação" "https://www.youtube.com/watch?v=9PJlaGMbgTE" 14
        , Lesson "Prof. Erick Vidigal" "Aula 85 - Teoria Geral dos Recursos (Parte I)" "https://www.youtube.com/watch?v=XuXvSenU1gM" 33
        , Lesson "Prof. Erick Vidigal" "Aula 86 - Teoria Geral dos Recursos (Parte II)" "https://www.youtube.com/watch?v=CwO4jOL8Fj4" 24
        , Lesson "Prof. Erick Vidigal" "Aula 87 - Teoria Geral dos Recursos (Parte III)" "https://www.youtube.com/watch?v=RAjtELp-47E" 19
        , Lesson "Prof. Erick Vidigal" "Aula 88 - Teoria Geral dos Recursos (Parte IV)" "https://www.youtube.com/watch?v=nLL3iZQLPk0" 29
        , Lesson "Prof. Erick Vidigal" "Aula 89 - Apelação" "https://www.youtube.com/watch?v=xTV-wfarsXE" 41
        , Lesson "Prof. Erick Vidigal" "Aula 90 - Agravo de Instrumento" "https://www.youtube.com/watch?v=H64jOfu_D08" 22
        , Lesson "Prof. Erick Vidigal" "Aula 91 - Agravo Interno" "https://www.youtube.com/watch?v=PwepIfGFoJE" 17
        , Lesson "Prof. Erick Vidigal" "Aula 92 - Embargos de Declaração" "https://www.youtube.com/watch?v=CyIfwvyOlyk" 31
        , Lesson "Prof. Erick Vidigal" "Aula 93 - Recurso Ordinário" "https://www.youtube.com/watch?v=Cmcr2NGUyR4" 14
        , Lesson "Prof. Erick Vidigal" "Aula 94 - Recurso Extraordinário e Recurso Especial Considerações Iniciais" "https://www.youtube.com/watch?v=MK8hdkYeyWk" 33
        , Lesson "Prof. Erick Vidigal" "Aula 95 - Recurso Extraordinário e Recurso Especial Disposições Gerais" "https://www.youtube.com/watch?v=K-kKUKM3AfQ" 27
        , Lesson "Prof. Erick Vidigal" "Aula 96 - Recurso Extraordinário e Especial Repetitivos" "https://www.youtube.com/watch?v=EE80mnmDyjU" 23
        , Lesson "Prof. Erick Vidigal" "Aula 97 - Agravo em Recurso Extraordinário e Especial" "https://www.youtube.com/watch?v=VpkLISs46Dc" 12
        , Lesson "Prof. Erick Vidigal" "Aula 98 - Embargos de Divergência" "https://www.youtube.com/watch?v=wqX8CFzp91w" 16
        ]
      )
    , ( "direito-do-trabalho"
      , [ Lesson "Prof. Acaz Priviat" "Princípios do Direito do Trabalho" "https://www.youtube.com/watch?v=8ihViJGarkQ" 74
        , Lesson "Prof. Acaz Priviat" "Fontes do Direito do Trabalho" "https://www.youtube.com/watch?v=I9TSVxrhcyo" 43
        , Lesson "Prof. Acaz Priviat" "Direitos Constitucionais dos Trabalhadores (Parte 01)" "https://www.youtube.com/watch?v=egI_gO-WLak" 64
        , Lesson "Prof. Acaz Priviat" "Direitos Constitucionais dos Trabalhadores (Parte 02)" "https://www.youtube.com/watch?v=7KFTyP3OzX8" 70
        , Lesson "Prof. Acaz Priviat" "Direitos Constitucionais dos Trabalhadores (Parte 03)" "https://www.youtube.com/watch?v=vldmiSsjUaM" 66
        , Lesson "Prof. Acaz Priviat" "Relação de Trabalho e Relação de Emprego (Parte 01)" "https://www.youtube.com/watch?v=k7jHDeCLxLc" 49
        , Lesson "Prof. Acaz Priviat" "Relações de Trabalho - Modalidades" "https://www.youtube.com/watch?v=pnbFQ8eiNoI" 6
        , Lesson "Prof. Acaz Priviat" "Relação de Trabalho e Relação de Emprego (Parte 02)" "https://www.youtube.com/watch?v=uQBEXfcpd6Q" 49
        , Lesson "Prof. Acaz Priviat" "Trabalho Autônomo" "https://www.youtube.com/watch?v=fzwlwuKBxFo" 16
        , Lesson "Prof. Acaz Priviat" "Trabalho Avulso" "https://www.youtube.com/watch?v=E0A46n8O5Iw" 14
        , Lesson "Prof. Acaz Priviat" "Trabalho Eventual" "https://www.youtube.com/watch?v=DbRs6I2TnHo" 4
        , Lesson "Prof. Acaz Priviat" "Trabalho Temporário" "https://www.youtube.com/watch?v=xspH8cUwOT8" 16
        , Lesson "Prof. Acaz Priviat" "Relações de Emprego - Modalidades" "https://www.youtube.com/watch?v=er-_rYB0NRE" 6
        , Lesson "Prof. Acaz Priviat" "Aprendizagem - Após o fim da vigência da MP 1116" "https://www.youtube.com/watch?v=gRy0lNgdngY" 21
        , Lesson "Prof. Acaz Priviat" "Empregado Doméstico" "https://www.youtube.com/watch?v=Cbkg9tDt8AQ" 16
        , Lesson "Prof. Acaz Priviat" "Dirigentes e Assessores de Partido Político" "https://www.youtube.com/watch?v=60bHOOf1DeM" 4
        , Lesson "Prof. Acaz Priviat" "Estágio" "https://www.youtube.com/watch?v=-yzwj21qTF8" 18
        , Lesson "Prof. Acaz Priviat" "Trabalho Voluntário" "https://www.youtube.com/watch?v=Rve1v-C4tZk" 11
        , Lesson "Prof. Acaz Priviat" "Empregado Público" "https://www.youtube.com/watch?v=4zqMeq3_RlI" 7
        , Lesson "Prof. Acaz Priviat" "Teletrabalho" "https://www.youtube.com/watch?v=Elg2XIq1rD0" 53
        , Lesson "Prof. Acaz Priviat" "Figura Jurídica do Empregador - Noções Gerais" "https://www.youtube.com/watch?v=XLv97kCmoOg" 17
        , Lesson "Prof. Acaz Priviat" "Grupo Econômico" "https://www.youtube.com/watch?v=rTGyoBxSBzA" 44
        , Lesson "Prof. Acaz Priviat" "Sucessão Trabalhista (Parte 01)" "https://www.youtube.com/watch?v=g167uHlKpR4" 25
        , Lesson "Prof. Acaz Priviat" "Sucessão Trabalhista (Parte 02)" "https://www.youtube.com/watch?v=e0zZbbe4urE" 26
        , Lesson "Prof. Acaz Priviat" "Sócio Retirante" "https://www.youtube.com/watch?v=rXB6FFVoLBo" 24
        , Lesson "Prof. Acaz Priviat" "Contrato de Trabalho - Noções Gerais e Características" "https://www.youtube.com/watch?v=XjJWi8cxeYo" 37
        , Lesson "Prof. Acaz Priviat" "Modalidades do Contrato de Trabalho" "https://www.youtube.com/watch?v=GLTaNoFFAYw" 45
        , Lesson "Prof. Acaz Priviat" "Poderes do Empregador" "https://www.youtube.com/watch?v=pX5aOhMSoUY" 31
        , Lesson "Prof. Acaz Priviat" "Alterações Contratuais" "https://www.youtube.com/watch?v=RfvSS_kNgWQ" 65
        , Lesson "Prof. Acaz Priviat" "Suspensão e Interrupção Contratual (Parte 01)" "https://www.youtube.com/watch?v=SSVMFoW611g" 20
        , Lesson "Prof. Acaz Priviat" "Suspensão e Interrupção Contratual (Parte 02)" "https://www.youtube.com/watch?v=ynIWKVdXmkY" 51
        , Lesson "Prof. Acaz Priviat" "Suspensão e Interrupção Contratual (Parte 03)" "https://www.youtube.com/watch?v=0r0NRF8jsgs" 56
        , Lesson "Prof. Acaz Priviat" "Teletrabalho" "https://www.youtube.com/watch?v=RKGlkjPksXI" 36
        , Lesson "Prof. Acaz Priviat" "Trabalho Intermitente" "https://www.youtube.com/watch?v=t6WKglSFJJw" 32
        , Lesson "Prof. Acaz Priviat" "Contrato de Trabalho e CTPS" "https://www.youtube.com/watch?v=UHZzk02PYAQ" 25
        , Lesson "Prof. Acaz Priviat" "Extinção do Contrato - Noções Gerais" "https://www.youtube.com/watch?v=heErTBVlNTE" 15
        , Lesson "Prof. Acaz Priviat" "Dispensa Sem Justa Causa" "https://www.youtube.com/watch?v=2idS2q2cBHo" 23
        , Lesson "Prof. Acaz Priviat" "Pedido de Demissão" "https://www.youtube.com/watch?v=RodKYksA48A" 8
        , Lesson "Prof. Acaz Priviat" "Dispensa Com Justa Causa" "https://www.youtube.com/watch?v=txS7wMKKulc" 22
        , Lesson "Prof. Acaz Priviat" "Dispensa Com Justa Causa - Hipóteses (Parte 1)" "https://www.youtube.com/watch?v=OfcW6S5qQkc" 15
        , Lesson "Prof. Acaz Priviat" "Rescisão Indireta" "https://www.youtube.com/watch?v=rOMkcbTW6PQ" 31
        , Lesson "Prof. Acaz Priviat" "Dispensa Com Justa Causa - Hipóteses (Parte 2)" "https://www.youtube.com/watch?v=sJKshbniOis" 39
        , Lesson "Prof. Acaz Priviat" "Culpa Recíproca" "https://www.youtube.com/watch?v=JQOW-htcSYE" 11
        , Lesson "Prof. Acaz Priviat" "Extinção Por Acordo" "https://www.youtube.com/watch?v=5-7ECwCTq-E" 18
        , Lesson "Prof. Acaz Priviat" "Término do Contrato por Prazo Determinado" "https://www.youtube.com/watch?v=MySdWc_N9AA" 35
        , Lesson "Prof. Acaz Priviat" "Outras Modalidades de Extinção Contratual" "https://www.youtube.com/watch?v=lnYzHRx-b6Y" 26
        , Lesson "Prof. Acaz Priviat" "Procedimentos Rescisórios" "https://www.youtube.com/watch?v=JcGsUdwuGs0" 33
        , Lesson "Prof. Acaz Priviat" "Aviso Prévio" "https://www.youtube.com/watch?v=QgskJozedQo" 77
        , Lesson "Prof. Acaz Priviat" "Estabilidades e Garantias Provisórias de Emprego (Parte 01)" "https://www.youtube.com/watch?v=X_h1juS9Z2c" 37
        , Lesson "Prof. Acaz Priviat" "Estabilidades e Garantias Provisórias de Emprego (Parte 02)" "https://www.youtube.com/watch?v=7CWnR2mhukM" 40
        , Lesson "Prof. Acaz Priviat" "Estabilidades e Garantias Provisórias de Emprego (Parte 03)" "https://www.youtube.com/watch?v=VsP_so8gVZ8" 15
        , Lesson "Prof. Acaz Priviat" "Jornada de Trabalho - Aspectos Gerais" "https://www.youtube.com/watch?v=hRtH_vyl-NI" 74
        , Lesson "Prof. Acaz Priviat" "Jornada Extraordinária" "https://www.youtube.com/watch?v=WYnlyFYfL4I" 73
        , Lesson "Prof. Acaz Priviat" "Hora Noturna" "https://www.youtube.com/watch?v=59NCG3aShBE" 32
        , Lesson "Prof. Acaz Priviat" "Intervalos e Descansos" "https://www.youtube.com/watch?v=JDkm6-1hHc8" 48
        , Lesson "Prof. Acaz Priviat" "Controle de Jornada" "https://www.youtube.com/watch?v=xY9AhOxqRUQ" 52
        , Lesson "Prof. Acaz Priviat" "Aspectos Introdutórios (Parte 01)" "https://www.youtube.com/watch?v=mAaSwfk8bZw" 33
        , Lesson "Prof. Acaz Priviat" "Aspectos Introdutórios (Parte 02)" "https://www.youtube.com/watch?v=jIizvMppPhk" 20
        , Lesson "Prof. Acaz Priviat" "Denominações" "https://www.youtube.com/watch?v=quFkCBoYe-E" 20
        , Lesson "Prof. Acaz Priviat" "Parcelas Salariais (Parte 01)" "https://www.youtube.com/watch?v=tDrKUI0pBOs" 29
        , Lesson "Prof. Acaz Priviat" "Parcelas Salariais (Parte 02)" "https://www.youtube.com/watch?v=X4WKs1Y4mj8" 33
        , Lesson "Prof. Acaz Priviat" "Parcelas Salariais (Parte 03)" "https://www.youtube.com/watch?v=Q_XH4XSg11U" 23
        , Lesson "Prof. Acaz Priviat" "Parcelas Salariais (Parte 04)" "https://www.youtube.com/watch?v=_ERMgrCX7vo" 29
        , Lesson "Prof. Acaz Priviat" "Parcelas Não Salariais (Parte 01)" "https://www.youtube.com/watch?v=X3RIeXX7ed0" 24
        , Lesson "Prof. Acaz Priviat" "Parcelas Não Salariais (Parte 02)" "https://www.youtube.com/watch?v=M_rd3bTzhmY" 17
        , Lesson "Prof. Acaz Priviat" "Parcelas Não Salariais (Parte 03)" "https://www.youtube.com/watch?v=vqtitbO9lcM" 34
        , Lesson "Prof. Acaz Priviat" "Pagamento do Salário" "https://www.youtube.com/watch?v=zwU_sz9h-60" 19
        , Lesson "Prof. Acaz Priviat" "Proteção do Salário" "https://www.youtube.com/watch?v=kGQa_CS2QGk" 41
        , Lesson "Prof. Acaz Priviat" "Redução do Salário por Acordo Individual" "https://www.youtube.com/watch?v=j2wZfwoSBDA" 18
        , Lesson "Prof. Acaz Priviat" "Equiparação Salarial (Parte 01)" "https://www.youtube.com/watch?v=SUj0DUK6tQc" 34
        , Lesson "Prof. Acaz Priviat" "Equiparação Salarial (Parte 02)" "https://www.youtube.com/watch?v=ZHMF3uW5OXs" 25
        , Lesson "Prof. Acaz Priviat" "Disposições Gerais sobre Férias" "https://www.youtube.com/watch?v=5HQFKZOhVs4" 11
        , Lesson "Prof. Acaz Priviat" "Período Aquisitivo e Período Concessivo" "https://www.youtube.com/watch?v=lhhJ7asnpbg" 44
        , Lesson "Prof. Acaz Priviat" "Férias Coletivas" "https://www.youtube.com/watch?v=k-NvbmP7uIQ" 13
        , Lesson "Prof. Acaz Priviat" "Duração das Férias" "https://www.youtube.com/watch?v=AgfwAziTsPg" 36
        , Lesson "Prof. Acaz Priviat" "Remuneração das Férias" "https://www.youtube.com/watch?v=oEg8IFthauA" 30
        , Lesson "Prof. Acaz Priviat" "Extinção Contratual e Férias" "https://www.youtube.com/watch?v=wV0uB3hAE1k" 17
        , Lesson "Prof. Acaz Priviat" "Prescrição Trabalhista (Parte 01)" "https://www.youtube.com/watch?v=yoAjb54ncys" 33
        , Lesson "Prof. Acaz Priviat" "Prescrição Trabalhista (Parte 02)" "https://www.youtube.com/watch?v=rnRTj5x7zek" 26
        , Lesson "Prof. Acaz Priviat" "Prescrição Trabalhista (Parte 03)" "https://www.youtube.com/watch?v=vdhqFbD9xgo" 17
        , Lesson "Prof. Acaz Priviat" "Atividades Perigosas e Insalubres na CLT (Parte 01)" "https://www.youtube.com/watch?v=DK4jpcjcbvE" 40
        , Lesson "Prof. Acaz Priviat" "Atividades Perigosas e Insalubres na CLT (Parte 02)" "https://www.youtube.com/watch?v=74jY2OOP5CM" 42
        , Lesson "Prof. Acaz Priviat" "Comissão Interna de Prevenção de Acidentes CIPA" "https://www.youtube.com/watch?v=eLEsjZe-HX0" 19
        , Lesson "Prof. Acaz Priviat" "Trabalho do Menor (Parte 01)" "https://www.youtube.com/watch?v=CbB_5Z0o2a0" 21
        , Lesson "Prof. Acaz Priviat" "Trabalho do Menor (Parte 02)" "https://www.youtube.com/watch?v=-K2MzPBOaow" 29
        , Lesson "Prof. Acaz Priviat" "Trabalho da Mulher (Parte 01)" "https://www.youtube.com/watch?v=7rRtJDxU5oY" 22
        , Lesson "Prof. Acaz Priviat" "Trabalho da Mulher (Parte 02)" "https://www.youtube.com/watch?v=YgEfq9mkX7c" 12
        , Lesson "Prof. Acaz Priviat" "Trabalho da Mulher (Parte 03)" "https://www.youtube.com/watch?v=g0ZMt2jWw0I" 18
        , Lesson "Prof. Acaz Priviat" "Trabalho da Mulher (Parte 04)" "https://www.youtube.com/watch?v=o_w9dZKv_PI" 49
        , Lesson "Prof. Acaz Priviat" "Direito Coletivo do Trabalho - Princípios" "https://www.youtube.com/watch?v=BwQN3iElR0o" 58
        , Lesson "Prof. Acaz Priviat" "Negociação Coletiva" "https://www.youtube.com/watch?v=t9uIfbjK_ks" 27
        , Lesson "Prof. Acaz Priviat" "Negociado x Legislado (Parte 01)" "https://www.youtube.com/watch?v=eGPFm5iqTWk" 30
        , Lesson "Prof. Acaz Priviat" "Negociado x Legislado (Parte 02)" "https://www.youtube.com/watch?v=mJB4SXDSfLk" 14
        , Lesson "Prof. Acaz Priviat" "Negociado x Legislado (Parte 03)" "https://www.youtube.com/watch?v=sgubCNDWIJs" 25
        , Lesson "Prof. Acaz Priviat" "Comissões de Conciliação Prévia CCP" "https://www.youtube.com/watch?v=gF7XVZKDWCo" 25
        , Lesson "Prof. Acaz Priviat" "Comissões de Entendimento Direto" "https://www.youtube.com/watch?v=zD8XkLNz9ys" 35
        , Lesson "Prof. Acaz Priviat" "Direito de Greve (Parte 01)" "https://www.youtube.com/watch?v=Bfz7zSZ5Edc" 37
        , Lesson "Prof. Acaz Priviat" "Direito de Greve (Parte 02)" "https://www.youtube.com/watch?v=K1E9BlB0mUU" 20
        , Lesson "Prof. Acaz Priviat" "Direito de Greve (Parte 03)" "https://www.youtube.com/watch?v=L_HOg32QTHw" 14
        , Lesson "Prof. Acaz Priviat" "Sindicatos (Parte 01)" "https://www.youtube.com/watch?v=MQRpSoiZ39Y" 66
        , Lesson "Prof. Acaz Priviat" "Sindicatos (Parte 02)" "https://www.youtube.com/watch?v=RDNdaedz23M" 58
        ]
      )
    , ( "processo-do-trabalho"
      , [ Lesson "Profa. Debora da Rocha" "Princípios I" "https://www.youtube.com/watch?v=gQbc18D9Oj8" 64
        , Lesson "Profa. Debora da Rocha" "Princípios II" "https://www.youtube.com/watch?v=CBtBN80MRqQ" 37
        , Lesson "Profa. Debora da Rocha" "Princípios III" "https://www.youtube.com/watch?v=NMHrDmjmbOw" 42
        , Lesson "Profa. Debora da Rocha" "Organização da Justiça do Trabalho" "https://www.youtube.com/watch?v=QP9gH1vSCoc" 53
        , Lesson "Profa. Debora da Rocha" "Formas de Resoluções de Conflitos Trabalhistas" "https://www.youtube.com/watch?v=AcarTkvsC0A" 49
        , Lesson "Profa. Debora da Rocha" "Competência da Justiça do Trabalho I" "https://www.youtube.com/watch?v=leXah5AFUKI" 60
        , Lesson "Profa. Debora da Rocha" "Competência da Justiça do Trabalho II" "https://www.youtube.com/watch?v=i658KYkXBSg" 26
        , Lesson "Profa. Debora da Rocha" "Procedimentos do Processo do Trabalho" "https://www.youtube.com/watch?v=wT6L4ThUSZI" 54
        , Lesson "Profa. Debora da Rocha" "Atos e Prazos Processuais" "https://www.youtube.com/watch?v=jl2S_2C3awM" 39
        , Lesson "Profa. Debora da Rocha" "Partes e Procuradores" "https://www.youtube.com/watch?v=F1IAklakQTw" 54
        , Lesson "Profa. Debora da Rocha" "Petição Inicial" "https://www.youtube.com/watch?v=-sfR-Wb5Er8" 23
        , Lesson "Profa. Debora da Rocha" "Defesas do Reclamado" "https://www.youtube.com/watch?v=jC6uumjm8pM" 56
        , Lesson "Profa. Debora da Rocha" "Reforma Trabalhista - Lei 13.467/2017" "https://www.youtube.com/watch?v=IPxn0rWe6qg" 64
        , Lesson "Profa. Debora da Rocha" "Nulidades do Processo do Trabalho" "https://www.youtube.com/watch?v=pAyxpnDJIzM" 56
        , Lesson "Profa. Debora da Rocha" "Provas no Processo do Trabalho I" "https://www.youtube.com/watch?v=KWioVufO0AI" 36
        , Lesson "Profa. Debora da Rocha" "Provas no Processo do Trabalho II" "https://www.youtube.com/watch?v=VVffpTzIixI" 66
        , Lesson "Profa. Debora da Rocha" "Recursos - Recurso Ordinário" "https://www.youtube.com/watch?v=NZzoAB1K7OQ" 25
        , Lesson "Profa. Debora da Rocha" "Recursos - Agravo de Instrumento" "https://www.youtube.com/watch?v=nrcxSD8aH6c" 19
        , Lesson "Profa. Debora da Rocha" "Recursos - Embargos de Declaração" "https://www.youtube.com/watch?v=rUnc5n7lugc" 27
        , Lesson "Profa. Debora da Rocha" "Recursos - Agravo de Petição" "https://www.youtube.com/watch?v=bxEFyHx6MQg" 14
        , Lesson "Profa. Debora da Rocha" "Recursos - Recurso de Revista" "https://www.youtube.com/watch?v=a3-Kw22aXaE" 34
        , Lesson "Profa. Debora da Rocha" "Recursos - Recurso Extraordinário" "https://www.youtube.com/watch?v=r9sEVUA6ng0" 36
        , Lesson "Profa. Debora da Rocha" "Recursos - Repercussão Geral no Recurso Extraordinário e Agravo Regimental" "https://www.youtube.com/watch?v=d7nuljZdSFU" 27
        , Lesson "Profa. Debora da Rocha" "Execução Trabalhista I" "https://www.youtube.com/watch?v=7G9UmqraBBg" 31
        , Lesson "Profa. Debora da Rocha" "Execução Trabalhista II" "https://www.youtube.com/watch?v=S-RrBVvlpjI" 44
        , Lesson "Profa. Debora da Rocha" "Execução Trabalhista III" "https://www.youtube.com/watch?v=CMjBFndBof4" 37
        , Lesson "Profa. Debora da Rocha" "A Desconsideração da Personalidade Jurídica" "https://www.youtube.com/watch?v=QokgxQkOykI" 34
        , Lesson "Profa. Debora da Rocha" "O Incidente de Desconsideração da Personalidade Jurídica" "https://www.youtube.com/watch?v=g7uRWIJmVb8" 42
        , Lesson "Profa. Debora da Rocha" "O Incidente de Desconsideração da Personalidade Jurídica 2" "https://www.youtube.com/watch?v=S45SwQREzQs" 23
        , Lesson "Profa. Debora da Rocha" "O Incidente de Desconsideração da Personalidade Jurídica 3" "https://www.youtube.com/watch?v=yCpuP1bxz2s" 20
        ]
      )
    , ( "direito-penal"
      , [ Lesson "Levy Moscovits" "Aula 001 - Conceitos, Objeto, Teorias e Evolução - Parte 1" "https://www.youtube.com/watch?v=jj3k6QZtrd4" 29
        , Lesson "Levy Moscovits" "Aula 002 - Conceitos, Objeto, Teorias e Evolução - Parte 2" "https://www.youtube.com/watch?v=aa0EMV_JFU0" 28
        , Lesson "Levy Moscovits" "Aula 003 - Princípio da Legalidade Penal e da Anterioridade Penal" "https://www.youtube.com/watch?v=3k6XkNERPtE" 29
        , Lesson "Levy Moscovits" "Aula 004 - Demais Princípios Decorrentes - Parte 1" "https://www.youtube.com/watch?v=VD1gB8USJcY" 27
        , Lesson "Levy Moscovits" "Aula 005 - Demais Princípios Decorrentes - Parte 2" "https://www.youtube.com/watch?v=Yed5fRwsgH0" 19
        , Lesson "Levy Moscovits" "Aula 006 - Conflitos de Leis Penais no Tempo - Parte 1" "https://www.youtube.com/watch?v=bfdic5JtqvU" 27
        , Lesson "Levy Moscovits" "Aula 007 - Conflitos de Leis Penais no Tempo - Parte 2" "https://www.youtube.com/watch?v=RlEZNYdy4Z4" 39
        , Lesson "Levy Moscovits" "Aula 008 - Contagem de Prazo" "https://www.youtube.com/watch?v=Q5n12dI2uuo" 5
        , Lesson "Levy Moscovits" "Aula 009 - Lugar do Crime" "https://www.youtube.com/watch?v=7pYoE8hpahQ" 5
        , Lesson "Levy Moscovits" "Aula 010 - Princípio da Territorialidade" "https://www.youtube.com/watch?v=leMNezDgB0U" 11
        , Lesson "Levy Moscovits" "Aula 011 - Princípio da Extraterritorialidade - Parte 1" "https://www.youtube.com/watch?v=VIEUl7njW5c" 13
        , Lesson "Levy Moscovits" "Aula 012 - Princípio da Extraterritorialidade - Parte 2" "https://www.youtube.com/watch?v=joB5DK5hTm8" 5
        , Lesson "Levy Moscovits" "Aula 013 - Pena Cumprida no Estrangeiro" "https://www.youtube.com/watch?v=kdLu7TUKrwQ" 4
        , Lesson "Levy Moscovits" "Aula 014 - Eficácia da Sentença Estrangeira" "https://www.youtube.com/watch?v=KSb94Gax6aI" 4
        , Lesson "Levy Moscovits" "Aula 015 - Conceito de Crime" "https://www.youtube.com/watch?v=M047rVm3WXQ" 9
        , Lesson "Levy Moscovits" "Aula 016 - Elementos do Fato Típico - Parte 1" "https://www.youtube.com/watch?v=6tgrWzpR_IU" 5
        , Lesson "Levy Moscovits" "Aula 017 - Elementos do Fato Típico - Parte 2" "https://www.youtube.com/watch?v=xfdQlskSNis" 18
        , Lesson "Levy Moscovits" "Aula 018 - Ação e Omissão" "https://www.youtube.com/watch?v=f_rSquwojc4" 14
        , Lesson "Levy Moscovits" "Aula 019 - Dolo, Culpa e Preterdolo" "https://www.youtube.com/watch?v=syYLK6QlkgU" 30
        , Lesson "Levy Moscovits" "Aula 020 - Erro de Tipo" "https://www.youtube.com/watch?v=_CiWs92G9xo" 30
        , Lesson "Levy Moscovits" "Aula 021 - Tipicidade e Resultado" "https://www.youtube.com/watch?v=nABHa-JTf78" 20
        , Lesson "Levy Moscovits" "Aula 022 - Teorias do Nexo de Causalidade" "https://www.youtube.com/watch?v=8mIFeNXB8gg" 24
        , Lesson "Levy Moscovits" "Aula 023 - Concausas do Nexo de Causalidade" "https://www.youtube.com/watch?v=6ytKMqATwO4" 24
        , Lesson "Levy Moscovits" "Aula 024 - Fases do Delito" "https://www.youtube.com/watch?v=j6zoidMNGqs" 14
        , Lesson "Levy Moscovits" "Aula 025 - Crime Impossível" "https://www.youtube.com/watch?v=oLUf1_7duZA" 10
        , Lesson "Levy Moscovits" "Aula 026 - Desistência voluntária" "https://www.youtube.com/watch?v=HGfAqHAgcuU" 9
        , Lesson "Levy Moscovits" "Aula 027 - Arrependimento eficaz" "https://www.youtube.com/watch?v=LOZfB9oifP8" 9
        , Lesson "Levy Moscovits" "Aula 028 - Tentativa" "https://www.youtube.com/watch?v=ivL1pRuNmmA" 24
        , Lesson "Levy Moscovits" "Aula 029 - Consumação" "https://www.youtube.com/watch?v=O30HY75rwpg" 11
        , Lesson "Levy Moscovits" "Aula 030 - Arrependimento posterior" "https://www.youtube.com/watch?v=uZvwhmELGVE" 12
        , Lesson "Levy Moscovits" "Aula 031 - Ilicitude e Exclusão de ilicitude" "https://www.youtube.com/watch?v=caD8Nal6NP8" 11
        , Lesson "Levy Moscovits" "Aula 032 - Estado de Necessidade - Ilicitude" "https://www.youtube.com/watch?v=ml7faPiOR9M" 24
        , Lesson "Levy Moscovits" "Aula 033 - Legítima Defesa" "https://www.youtube.com/watch?v=FecurrDA7Do" 19
        , Lesson "Levy Moscovits" "Aula 034 - Estrito Cumprimento do Dever Legal" "https://www.youtube.com/watch?v=6P07cWkbirM" 7
        , Lesson "Levy Moscovits" "Aula 035 - Exercício Regular de direito" "https://www.youtube.com/watch?v=-I9Rd885zqI" 12
        , Lesson "Levy Moscovits" "Aula 036 - Conceitos gerais de Culpabilidade" "https://www.youtube.com/watch?v=6LKNy7KyJI0" 15
        , Lesson "Levy Moscovits" "Aula 037 - Imputabilidade penal" "https://www.youtube.com/watch?v=yfnNMnxxpqc" 18
        , Lesson "Levy Moscovits" "Aula 038 - Potencial Consciência da ilicitude - Erro de proibição" "https://www.youtube.com/watch?v=OOgYq4g0S0E" 15
        , Lesson "Levy Moscovits" "Aula 039 - Exigibilidade de Conduta Diversa" "https://www.youtube.com/watch?v=qi5YPjEBOtw" 10
        , Lesson "Levy Moscovits" "Aula 040 - Sujeito Ativo e Passivo do Crime" "https://www.youtube.com/watch?v=lGh1tkaNRWo" 16
        , Lesson "Levy Moscovits" "Aula 041 - Concurso de Pessoas - Parte 1" "https://www.youtube.com/watch?v=lN2K0urpYbk" 31
        , Lesson "Levy Moscovits" "Aula 042 - Concurso de Pessoas - Parte 2" "https://www.youtube.com/watch?v=TFlhDF3Pckk" 26
        , Lesson "Levy Moscovits" "Aula 043 - Classificações dos Crimes - Parte 1" "https://www.youtube.com/watch?v=pEhtjY79GAU" 29
        , Lesson "Levy Moscovits" "Aula 044 - Classificações dos Crimes - Parte 2" "https://www.youtube.com/watch?v=PD8uLXm1p7c" 23
        , Lesson "Levy Moscovits" "Aula 045 - Penas Privativas de liberdade - Parte 1" "https://www.youtube.com/watch?v=2qO6pBPbGp4" 32
        , Lesson "Levy Moscovits" "Aula 046 - Penas Privativas de liberdade - Parte 2" "https://www.youtube.com/watch?v=HJxl2xBLPIc" 36
        , Lesson "Levy Moscovits" "Aula 047 - Penas Restritivas de Direitos - Parte 1" "https://www.youtube.com/watch?v=D-qZxKgOamc" 33
        , Lesson "Levy Moscovits" "Aula 048 - Penas Restritivas de Direitos - Parte 2" "https://www.youtube.com/watch?v=I8fc6fl1Vbw" 7
        , Lesson "Levy Moscovits" "Aula 049 - Pena de Multa" "https://www.youtube.com/watch?v=f0emEx8s4RM" 23
        , Lesson "Levy Moscovits" "Aula 050 - Aplicação da Pena - Parte 1" "https://www.youtube.com/watch?v=KErZHqlyr9w" 29
        , Lesson "Levy Moscovits" "Aula 051 - Aplicação da Pena - Parte 2" "https://www.youtube.com/watch?v=4wMi4RcKl4w" 29
        , Lesson "Levy Moscovits" "Aula 052 - Aplicação da Pena - Parte 3" "https://www.youtube.com/watch?v=q6YW8bo5D7c" 30
        , Lesson "Levy Moscovits" "Aula 053 - Concurso de Crimes" "https://www.youtube.com/watch?v=sVAkBHbxIvs" 46
        , Lesson "Levy Moscovits" "Aula 054 - Efeitos da condenação" "https://www.youtube.com/watch?v=BuENPabV1tc" 34
        , Lesson "Levy Moscovits" "Aula 055 - Reabilitação e Medidas de Segurança - Parte 1" "https://www.youtube.com/watch?v=erGFpaTTkqI" 34
        , Lesson "Levy Moscovits" "Aula 056 - Reabilitação e Medidas de Segurança - Parte 2" "https://www.youtube.com/watch?v=1tbBjkNGsBo" 13
        , Lesson "Levy Moscovits" "Aula 057 - Suspensão Condicional da Pena e Livramento Condicional" "https://www.youtube.com/watch?v=ZWTali92yQI" 33
        , Lesson "Levy Moscovits" "Aula 058 - Ação Penal - Parte 1" "https://www.youtube.com/watch?v=wAQ6W-OZRRc" 36
        , Lesson "Levy Moscovits" "Aula 059 - Ação Penal - Parte 2" "https://www.youtube.com/watch?v=eCZtGg5yVxw" 20
        , Lesson "Levy Moscovits" "Aula 060 - Causas de Extinção da Punibilidade - Parte 1" "https://www.youtube.com/watch?v=n7BUu48lvBA" 34
        , Lesson "Levy Moscovits" "Aula 061 - Causas de Extinção da Punibilidade - Parte 2" "https://www.youtube.com/watch?v=CDWGxjvuQvo" 11
        , Lesson "Levy Moscovits" "Aula 062 - Prescrição - Parte 1" "https://www.youtube.com/watch?v=AIBGupQYMXg" 30
        , Lesson "Levy Moscovits" "Aula 063 - Prescrição - Parte 2" "https://www.youtube.com/watch?v=_S8ltBeLAo4" 32
        , Lesson "Levy Moscovits" "Aula 064 - Prescrição - Parte 3" "https://www.youtube.com/watch?v=-dx40fELqXo" 28
        , Lesson "Levy Moscovits" "Aula 065 - Homicídio - Parte 1" "https://www.youtube.com/watch?v=O8v66dUFAlo" 30
        , Lesson "Levy Moscovits" "Aula 066 - Homicídio - Parte 2" "https://www.youtube.com/watch?v=6wkvc6WX_uo" 28
        , Lesson "Levy Moscovits" "Aula 067 - Induzimento, Instigação ou Auxílio a Suicídio ou a Automutilação" "https://www.youtube.com/watch?v=3AZXirODFx4" 27
        , Lesson "Levy Moscovits" "Aula 068 - Infanticídio" "https://www.youtube.com/watch?v=isas4D28a2E" 22
        , Lesson "Levy Moscovits" "Aula 069 - Aborto provocado pela gestante ou com seu consentimento" "https://www.youtube.com/watch?v=qx7dmugVZxI" 11
        , Lesson "Levy Moscovits" "Aula 070 - Aborto provocado por terceiro" "https://www.youtube.com/watch?v=IFO03wtr8ng" 22
        , Lesson "Levy Moscovits" "Aula 071 - Lesões Corporais - Parte 1" "https://www.youtube.com/watch?v=MlkVIH5TOUk" 32
        , Lesson "Levy Moscovits" "Aula 072 - Lesões Corporais - Parte 2" "https://www.youtube.com/watch?v=3wFl4YpZA7s" 25
        , Lesson "Levy Moscovits" "Aula 073 - Crimes contra a honra - Parte 1" "https://www.youtube.com/watch?v=fqGItxdSS0Y" 33
        , Lesson "Levy Moscovits" "Aula 074 - Crimes Contra a Honra - Parte 2" "https://www.youtube.com/watch?v=qh2H8gFZGy0" 35
        , Lesson "Levy Moscovits" "Aula 075 - Periclitação da Vida e da Saúde - Parte 1" "https://www.youtube.com/watch?v=bpKdUyqbnfE" 21
        , Lesson "Levy Moscovits" "Aula 076 - Periclitação da Vida e da Saúde - Parte 2" "https://www.youtube.com/watch?v=SOF6ZC5EpuM" 32
        , Lesson "Levy Moscovits" "Aula 077 - Periclitação da Vida e da Saúde - Parte 3" "https://www.youtube.com/watch?v=TMcb6QVBMXs" 23
        , Lesson "Levy Moscovits" "Aula 078 - Rixa" "https://www.youtube.com/watch?v=oFftzMC50T4" 16
        , Lesson "Levy Moscovits" "Aula 079 - Crimes Contra a Liberdade Individual - Parte 1" "https://www.youtube.com/watch?v=21bYtkw_Y00" 29
        , Lesson "Levy Moscovits" "Aula 080 - Crimes Contra a Liberdade Individual - Parte 2" "https://www.youtube.com/watch?v=L-z269Z6wU4" 27
        , Lesson "Levy Moscovits" "Aula 081 - Crimes Contra a Liberdade Individual - Parte 3" "https://www.youtube.com/watch?v=x5JhhwGvRsk" 31
        , Lesson "Levy Moscovits" "Aula 082 - Crimes Contra a Liberdade Individual - Parte 4" "https://www.youtube.com/watch?v=FWLex8iEcYQ" 25
        , Lesson "Levy Moscovits" "Aula 083 - Crimes Contra a Inviolabilidade de Domicílio" "https://www.youtube.com/watch?v=9xs4qDVwKtM" 21
        , Lesson "Levy Moscovits" "Aula 084 - Crimes Contra a Inviolabilidade de Correspondências" "https://www.youtube.com/watch?v=Tw7NTPFxQso" 17
        , Lesson "Levy Moscovits" "Aula 085 - Crimes Contra a Inviolabilidade dos Segredos - Parte 1" "https://www.youtube.com/watch?v=lSGjt4DjUnQ" 30
        , Lesson "Levy Moscovits" "Aula 086 - Crimes Contra a Inviolabilidade dos Segredos - Parte 2" "https://www.youtube.com/watch?v=ilbGtOifyhU" 16
        , Lesson "Levy Moscovits" "Aula 087 - Crimes Contra o Patrimônio - Furto - Parte 1" "https://www.youtube.com/watch?v=uDNVIC55F2M" 30
        , Lesson "Levy Moscovits" "Aula 088 - Crimes Contra o Patrimônio - Furto - Parte 2" "https://www.youtube.com/watch?v=dCg8te-wY0g" 31
        , Lesson "Levy Moscovits" "Aula 089 - Crimes Contra o Patrimônio - Furto - Parte 3" "https://www.youtube.com/watch?v=TlSIxCDxS00" 22
        , Lesson "Levy Moscovits" "Aula 090 - Crimes Contra o Patrimônio - Furto - Parte 4" "https://www.youtube.com/watch?v=6HzQOmlBVIc" 16
        , Lesson "Levy Moscovits" "Aula 091 - Crimes Contra o Patrimônio - Roubo - Parte 1" "https://www.youtube.com/watch?v=5B9AL0xdCas" 31
        , Lesson "Levy Moscovits" "Aula 092 - Crimes Contra o Patrimônio - Roubo - Parte 2" "https://www.youtube.com/watch?v=n2sRAmsHXCg" 37
        , Lesson "Levy Moscovits" "Aula 093 - Crimes Contra o Patrimônio - Extorsão - Parte 3" "https://www.youtube.com/watch?v=NUIJp9jQJ44" 35
        , Lesson "Levy Moscovits" "Aula 094 - Crimes Contra o Patrimônio - Extorsão - Parte 4" "https://www.youtube.com/watch?v=Zl58YrOhf20" 39
        , Lesson "Levy Moscovits" "Aula 095 - Crimes Contra o Patrimônio - Usurpação" "https://www.youtube.com/watch?v=dO_V8gTumSI" 20
        , Lesson "Levy Moscovits" "Aula 096 - Do Dano (arts 163 a 167 do CP) - Parte 1" "https://www.youtube.com/watch?v=eSZcmIS4SAE" 32
        , Lesson "Levy Moscovits" "Aula 097 - Do Dano (arts 163 a 167 do CP) - Parte 2" "https://www.youtube.com/watch?v=UD2tVRNI2H4" 21
        , Lesson "Levy Moscovits" "Aula 098 - Crimes Contra o Patrimônio - Da Apropriação Indébita - Parte 1" "https://www.youtube.com/watch?v=4oL09rU01vs" 28
        , Lesson "Levy Moscovits" "Aula 099 - Crimes Contra o Patrimônio - Da Apropriação Indébita - Parte 2" "https://www.youtube.com/watch?v=-vC8I29uPoU" 21
        , Lesson "Levy Moscovits" "Aula 100 - Crimes Contra o Patrimônio - Estelionato e Outras Fraudes - Parte 1" "https://www.youtube.com/watch?v=F7KNIu3lQDE" 33
        , Lesson "Levy Moscovits" "Aula 101 - Crimes Contra o Patrimônio - Estelionato e Outras Fraudes - Parte 2" "https://www.youtube.com/watch?v=Vr_OPxu9X8s" 33
        , Lesson "Levy Moscovits" "Aula 102 - Crimes Contra o Patrimônio - Estelionato e Outras Fraudes - Parte 3" "https://www.youtube.com/watch?v=R2GUWyKKcTE" 37
        , Lesson "Levy Moscovits" "Aula 103 - Crimes Contra o Patrimônio - Estelionato e Outras Fraudes - Parte 4" "https://www.youtube.com/watch?v=Skaf1btKfto" 28
        , Lesson "Levy Moscovits" "Aula 104 - Crimes Contra o Patrimônio - Da Receptação - Parte 1" "https://www.youtube.com/watch?v=DAqJ1ULJExU" 33
        , Lesson "Levy Moscovits" "Aula 105 - Crimes Contra o Patrimônio - Da Receptação - Parte 2" "https://www.youtube.com/watch?v=vfzoQzSgufU" 32
        , Lesson "Levy Moscovits" "Aula 106 - Crimes Contra o Patrimônio - Das Disposições Gerais" "https://www.youtube.com/watch?v=rDg0qneax6M" 22
        , Lesson "Levy Moscovits" "Aula 107 - Crimes Contra o Patrimônio - Questões Mescladas" "https://www.youtube.com/watch?v=DBHywtFa7jw" 61
        , Lesson "Levy Moscovits" "Aula 108 - Crimes Contra a Propriedade Imaterial" "https://www.youtube.com/watch?v=xGh1J_zedzA" 28
        , Lesson "Levy Moscovits" "Aula 109 - Dos Crimes Contra a Organização do Trabalho (arts. 197 a 207 do CP) - Parte 1" "https://www.youtube.com/watch?v=KEqjHPy2rl8" 33
        , Lesson "Levy Moscovits" "Aula 110 - Dos Crimes Contra a Organização do Trabalho (arts. 197 a 207 do CP) - Parte 2" "https://www.youtube.com/watch?v=XHgOBXWj32E" 33
        , Lesson "Levy Moscovits" "Aula 111 - Dos Crimes Contra o Sentimento Religioso e Contra o Respeito aos Mortos" "https://www.youtube.com/watch?v=FKK8sWI_COc" 30
        , Lesson "Levy Moscovits" "Aula 112 - Dos Crimes Contra a Liberdade Sexual (arts. 213 a 216 do CP)" "https://www.youtube.com/watch?v=V4GE9irSA8Q" 46
        , Lesson "Levy Moscovits" "Aula 113 - Dos Crimes Sexuais Contra Vulnerável (arts. 217-A a 226 do CP)" "https://www.youtube.com/watch?v=TAwS5pLywAE" 47
        , Lesson "Levy Moscovits" "Aula 114 - Lenocínio e Tráfico de Pessoas para Prostituição ou Exploração Sexual" "https://www.youtube.com/watch?v=O8ffyP1MK5Q" 47
        , Lesson "Levy Moscovits" "Aula 115 - Do Ultraje Público ao Pudor (arts. 233 a 234 do CP)" "https://www.youtube.com/watch?v=rZeLlQ4xPQ8" 16
        , Lesson "Levy Moscovits" "Aula 116 - Dos Crimes contra o Casamento (arts. 235 a 239 do CP)" "https://www.youtube.com/watch?v=JkIZYnvsOmE" 35
        , Lesson "Levy Moscovits" "Aula 117 - Dos Crimes contra o Estado de Filiação (arts. 241 a 243)" "https://www.youtube.com/watch?v=hrFx59u3K-M" 23
        , Lesson "Levy Moscovits" "Aula 118 - Dos Crimes contra a Assistência Familiar (art.244 a 247)" "https://www.youtube.com/watch?v=1II7_3MgdVs" 30
        , Lesson "Levy Moscovits" "Aula 119 - Dos Crimes contra o Pátrio Poder, Tutela e Curatela" "https://www.youtube.com/watch?v=TRyprtRS69g" 22
        , Lesson "Levy Moscovits" "Aula 120 - Dos Crimes de Perigo Comum (arts. 250 a 259 CP) - Parte 1" "https://www.youtube.com/watch?v=pwbG8D24t1g" 29
        , Lesson "Levy Moscovits" "Aula 121 - Dos Crimes de Perigo Comum (arts. 250 a 259 CP) - Parte 2" "https://www.youtube.com/watch?v=tvYKx9tw_24" 33
        , Lesson "Levy Moscovits" "Aula 122 - Crimes contra a Segurança dos Meios de Transporte e Outros Serviços" "https://www.youtube.com/watch?v=VxwWqJUCeY4" 38
        , Lesson "Levy Moscovits" "Aula 123 - Dos Crimes contra a Saúde Pública (arts. 267 a 285 do CP) - Parte 1" "https://www.youtube.com/watch?v=ltjfVfoykT4" 27
        , Lesson "Levy Moscovits" "Aula 124 - Dos Crimes contra a Paz Pública (arts. 286 a 288-A do CP)" "https://www.youtube.com/watch?v=AQ8HSwkTVT8" 28
        , Lesson "Levy Moscovits" "Aula 125 - Dos Crimes contra a Saúde Pública (arts. 267 a 285 do CP) - Parte 2" "https://www.youtube.com/watch?v=t_uUIuMT5ek" 51
        , Lesson "Levy Moscovits" "Aula 126 - Da Moeda Falsa (arts. 289 a 292 do CP)" "https://www.youtube.com/watch?v=7qbhbjezuHA" 34
        , Lesson "Levy Moscovits" "Aula 127 - Da Falsidade de Títulos e Outros Papéis Públicos (arts. 293 a 295 do CP)" "https://www.youtube.com/watch?v=bqf5pPeO8-Y" 20
        , Lesson "Levy Moscovits" "Aula 128 - Da Falsidade Documental (arts. 296 a 305 do CP) - Parte 1" "https://www.youtube.com/watch?v=o3YEG_WMjko" 38
        , Lesson "Levy Moscovits" "Aula 129 - Da Falsidade Documental (arts. 296 a 305 do CP) - Parte 2" "https://www.youtube.com/watch?v=VWJ6J_6Gpic" 24
        ]
      )
    , ( "processo-penal"
      , [ Lesson "Fábio Roque Araújo" "Aula 1.1 - Princípios do Direito Processual Penal" "https://www.youtube.com/watch?v=nsmdDctWmzo" 25
        , Lesson "Fábio Roque Araújo" "Aula 1.2 - Princípios do Direito Processual Penal" "https://www.youtube.com/watch?v=nbk1iYVQqwE" 26
        , Lesson "Fábio Roque Araújo" "Aula 1.3 - Princípios do Direito Processual Penal" "https://www.youtube.com/watch?v=HINyLg8n0ng" 25
        , Lesson "Fábio Roque Araújo" "Aula 1.4 - Princípios do Direito Processual Penal" "https://www.youtube.com/watch?v=MjnAq2LW2-U" 28
        , Lesson "Fábio Roque Araújo" "Aula 2.1 - Aplicação da Lei Processual Penal" "https://www.youtube.com/watch?v=iPah38uMlGU" 25
        , Lesson "Fábio Roque Araújo" "Aula 2.2 - Aplicação da Lei Processual Penal" "https://www.youtube.com/watch?v=WWA5wL9SCyw" 26
        , Lesson "Fábio Roque Araújo" "Aula 2.3 - Aplicação da Lei Processual Penal" "https://www.youtube.com/watch?v=LGeZiBZJYd4" 25
        , Lesson "Fábio Roque Araújo" "Aula 2.4 - Aplicação da Lei Processual Penal" "https://www.youtube.com/watch?v=z_deek_LsVo" 25
        , Lesson "Fábio Roque Araújo" "Aula 3.1 - Investigação Criminal" "https://www.youtube.com/watch?v=uXUeLp3Asq8" 26
        , Lesson "Fábio Roque Araújo" "Aula 3.2 - Investigação Criminal" "https://www.youtube.com/watch?v=x65SdgdYWT0" 26
        , Lesson "Fábio Roque Araújo" "Aula 3.3 - Investigação Criminal" "https://www.youtube.com/watch?v=94VvVRyQYxo" 25
        , Lesson "Fábio Roque Araújo" "Aula 3.4 - Investigação Criminal" "https://www.youtube.com/watch?v=laF0RyxrIZg" 27
        , Lesson "Fábio Roque Araújo" "Aula 3.5 - Investigação Criminal" "https://www.youtube.com/watch?v=L52RitvHWOs" 26
        , Lesson "Fábio Roque Araújo" "Aula 3.6 - Investigação Criminal" "https://www.youtube.com/watch?v=5cfUUHdlN0Y" 26
        , Lesson "Fábio Roque Araújo" "Aula 3.7 - Investigação Criminal" "https://www.youtube.com/watch?v=lp4hVPbux7o" 26
        , Lesson "Fábio Roque Araújo" "Aula 3.8 - Investigação Criminal" "https://www.youtube.com/watch?v=lxV6UCNHpuo" 26
        , Lesson "Fábio Roque Araújo" "Aula 3.9 - Investigação Criminal" "https://www.youtube.com/watch?v=sP23FMH3xAU" 26
        , Lesson "Fábio Roque Araújo" "Aula 3.10 - Investigação Criminal" "https://www.youtube.com/watch?v=vWKqxjXJCnQ" 26
        , Lesson "Fábio Roque Araújo" "Aula 3.11 - Investigação Criminal" "https://www.youtube.com/watch?v=HoWd9C1JqGc" 23
        , Lesson "Fábio Roque Araújo" "Aula 4.1 - Ação Penal" "https://www.youtube.com/watch?v=3smV3roscUc" 25
        , Lesson "Fábio Roque Araújo" "Aula 4.2 - Ação Penal" "https://www.youtube.com/watch?v=OJCvTYmdNX0" 27
        , Lesson "Fábio Roque Araújo" "Aula 4.3 - Ação Penal" "https://www.youtube.com/watch?v=KEDH74cp6kc" 25
        , Lesson "Fábio Roque Araújo" "Aula 4.4 - Ação Penal" "https://www.youtube.com/watch?v=FO9Kw-Fhw9M" 25
        , Lesson "Fábio Roque Araújo" "Aula 4.5 - Ação Penal" "https://www.youtube.com/watch?v=ehtxQlB3diE" 26
        , Lesson "Fábio Roque Araújo" "Aula 4.6 - Ação Penal" "https://www.youtube.com/watch?v=llSgNj6yMMI" 26
        , Lesson "Fábio Roque Araújo" "Aula 4.7 - Ação Penal" "https://www.youtube.com/watch?v=95lcGUz3uBA" 26
        , Lesson "Fábio Roque Araújo" "Aula 4.8 - Ação Penal" "https://www.youtube.com/watch?v=qdFemq6HkHQ" 26
        , Lesson "Fábio Roque Araújo" "Aula 4.9 - Ação Penal" "https://www.youtube.com/watch?v=-P8nJEogfvE" 26
        , Lesson "Fábio Roque Araújo" "Aula 4.10 - Ação Penal" "https://www.youtube.com/watch?v=jd2dbq8iTeg" 25
        , Lesson "Fábio Roque Araújo" "Aula 4.11 - Ação Penal" "https://www.youtube.com/watch?v=fqwOlhT-PC0" 25
        , Lesson "Fábio Roque Araújo" "Aula 4.12 - Ação Penal" "https://www.youtube.com/watch?v=1R3dljNY0EQ" 29
        , Lesson "Fábio Roque Araújo" "Aula 5 - Ação Civil Ex Delicto" "https://www.youtube.com/watch?v=k4h5nadk_k8" 27
        , Lesson "Fábio Roque Araújo" "Aula 6.1 - Jurisdição e Competência" "https://www.youtube.com/watch?v=LUx_3py7pVE" 28
        , Lesson "Fábio Roque Araújo" "Aula 6.2 - Jurisdição e Competência" "https://www.youtube.com/watch?v=pXtJLkPJAMI" 28
        , Lesson "Fábio Roque Araújo" "Aula 6.3 - Jurisdição e Competência" "https://www.youtube.com/watch?v=_LD8SCH1pM4" 26
        , Lesson "Fábio Roque Araújo" "Aula 6.4 - Jurisdição e Competência" "https://www.youtube.com/watch?v=7swunQaO6i4" 28
        , Lesson "Fábio Roque Araújo" "Aula 6.5 - Jurisdição e Competência" "https://www.youtube.com/watch?v=zLP5DfKS5ag" 26
        , Lesson "Fábio Roque Araújo" "Aula 6.6 - Jurisdição e Competência" "https://www.youtube.com/watch?v=S8MNtdrO7us" 27
        , Lesson "Fábio Roque Araújo" "Aula 6.7 - Jurisdição e Competência" "https://www.youtube.com/watch?v=QxOURxqSFa0" 29
        , Lesson "Fábio Roque Araújo" "Aula 6.8 - Jurisdição e Competência" "https://www.youtube.com/watch?v=EBdZxTmnUaI" 27
        , Lesson "Fábio Roque Araújo" "Aula 6.9 - Jurisdição e Competência" "https://www.youtube.com/watch?v=Ze5LD6qmFI8" 28
        , Lesson "Fábio Roque Araújo" "Aula 6.10 - Jurisdição e Competência" "https://www.youtube.com/watch?v=7YlYAHFNZBc" 26
        , Lesson "Fábio Roque Araújo" "Aula 6.11 - Jurisdição e Competência" "https://www.youtube.com/watch?v=XsSyimSqTx0" 26
        , Lesson "Fábio Roque Araújo" "Aula 6.12 - Jurisdição e Competência" "https://www.youtube.com/watch?v=CfaJb1Twgeo" 30
        , Lesson "Fábio Roque Araújo" "Aula 6.13 - Jurisdição e Competência" "https://www.youtube.com/watch?v=4BxbKZhkSHk" 27
        , Lesson "Fábio Roque Araújo" "Aula 6.14 - Jurisdição e Competência" "https://www.youtube.com/watch?v=y_yppk5vwQw" 27
        , Lesson "Fábio Roque Araújo" "Aula 6.15 - Jurisdição e Competência" "https://www.youtube.com/watch?v=fS3Dws58a5A" 27
        , Lesson "Fábio Roque Araújo" "Aula 6.16 - Jurisdição e Competência" "https://www.youtube.com/watch?v=p_viHyjUY7o" 25
        , Lesson "Fábio Roque Araújo" "Aula 7.1 - Provas" "https://www.youtube.com/watch?v=d1Dp8wo3S14" 27
        , Lesson "Fábio Roque Araújo" "Aula 7.2 - Provas" "https://www.youtube.com/watch?v=rKRh9n1OQLQ" 29
        , Lesson "Fábio Roque Araújo" "Aula 7.3 - Provas" "https://www.youtube.com/watch?v=OrpNcD4ETtw" 26
        , Lesson "Fábio Roque Araújo" "Aula 7.4 - Provas" "https://www.youtube.com/watch?v=szD7R_nwojQ" 28
        , Lesson "Fábio Roque Araújo" "Aula 7.5 - Provas" "https://www.youtube.com/watch?v=y1Lk5Y46w78" 27
        , Lesson "Fábio Roque Araújo" "Aula 7.6 - Provas" "https://www.youtube.com/watch?v=Tv0WbOjIVRc" 26
        , Lesson "Fábio Roque Araújo" "Aula 7.7 - Provas" "https://www.youtube.com/watch?v=Fcrz7yVB134" 27
        , Lesson "Fábio Roque Araújo" "Aula 7.8 - Provas" "https://www.youtube.com/watch?v=7DXZn9VmjJ8" 28
        , Lesson "Fábio Roque Araújo" "Aula 7.9 - Provas" "https://www.youtube.com/watch?v=opuijYz_-qA" 26
        , Lesson "Fábio Roque Araújo" "Aula 7.10 - Provas" "https://www.youtube.com/watch?v=6PN5meIAYCo" 29
        , Lesson "Fábio Roque Araújo" "Aula 8.1 - Procedimento" "https://www.youtube.com/watch?v=FELgfK9oWTM" 27
        , Lesson "Fábio Roque Araújo" "Aula 8.2 - Procedimento" "https://www.youtube.com/watch?v=LP3U5Iok9Ag" 26
        , Lesson "Fábio Roque Araújo" "Aula 8.3 - Procedimento" "https://www.youtube.com/watch?v=uB-LGpb7fNk" 26
        , Lesson "Fábio Roque Araújo" "Aula 8.4 - Procedimento" "https://www.youtube.com/watch?v=dfCVLO6sc54" 26
        , Lesson "Fábio Roque Araújo" "Aula 8.5 - Procedimento" "https://www.youtube.com/watch?v=RKplGVXqRLI" 25
        , Lesson "Fábio Roque Araújo" "Aula 8.6 - Procedimento" "https://www.youtube.com/watch?v=NMcFeF1TRAE" 27
        , Lesson "Fábio Roque Araújo" "Aula 8.7 - Procedimento" "https://www.youtube.com/watch?v=VRu0nE_tVho" 27
        , Lesson "Fábio Roque Araújo" "Aula 8.8 - Procedimento" "https://www.youtube.com/watch?v=K7SQdR5LIY8" 23
        , Lesson "Fábio Roque Araújo" "Aula 9.1 - Juizado Especial Criminal" "https://www.youtube.com/watch?v=FmebRCYOSto" 28
        , Lesson "Fábio Roque Araújo" "Aula 9.2 - Juizado Especial Criminal" "https://www.youtube.com/watch?v=SXuwYsApLR0" 30
        , Lesson "Fábio Roque Araújo" "Aula 9.3 - Juizado Especial Criminal" "https://www.youtube.com/watch?v=xl2fOIdYDfQ" 30
        , Lesson "Fábio Roque Araújo" "Aula 9.4 - Juizado Especial Criminal" "https://www.youtube.com/watch?v=gbMUHEfaBIk" 31
        , Lesson "Fábio Roque Araújo" "Aula 9.5 - Juizado Especial Criminal" "https://www.youtube.com/watch?v=QH4UvkmHK-Q" 30
        , Lesson "Fábio Roque Araújo" "Aula 9.6 - Juizado Especial Criminal" "https://www.youtube.com/watch?v=AY2IpW7YGWM" 30
        , Lesson "Fábio Roque Araújo" "Aula 9.7 - Juizado Especial Criminal" "https://www.youtube.com/watch?v=f619mPcyjcQ" 30
        , Lesson "Fábio Roque Araújo" "Aula 9.8 - Juizado Especial Criminal" "https://www.youtube.com/watch?v=IXGCjYOwXSM" 27
        , Lesson "Fábio Roque Araújo" "Aula 10.1 - Prisões" "https://www.youtube.com/watch?v=-Kyt4BJ4zgI" 26
        , Lesson "Fábio Roque Araújo" "Aula 10.2 - Prisões" "https://www.youtube.com/watch?v=XgA3QpkHJEw" 26
        , Lesson "Fábio Roque Araújo" "Aula 10.3 - Prisões" "https://www.youtube.com/watch?v=oIbzsZPDw3s" 32
        , Lesson "Fábio Roque Araújo" "Aula 10.4 - Prisões" "https://www.youtube.com/watch?v=qGhIwKpWW40" 30
        , Lesson "Fábio Roque Araújo" "Aula 10.5 - Prisões" "https://www.youtube.com/watch?v=TSPvnJJmeGk" 16
        , Lesson "Fábio Roque Araújo" "Aula 10.6 - Prisões" "https://www.youtube.com/watch?v=_BsBxSeL7WM" 31
        , Lesson "Fábio Roque Araújo" "Aula 10.7 - Prisões" "https://www.youtube.com/watch?v=1RezWajDv0U" 28
        , Lesson "Fábio Roque Araújo" "Aula 10.8 - Prisões" "https://www.youtube.com/watch?v=o_om9wxZ_14" 29
        , Lesson "Fábio Roque Araújo" "Aula 10.9 - Prisões" "https://www.youtube.com/watch?v=wNVNA1tfDzw" 40
        , Lesson "Fábio Roque Araújo" "Aula 11.1 - Sentença Penal" "https://www.youtube.com/watch?v=rJlpxFdZU5M" 26
        , Lesson "Fábio Roque Araújo" "Aula 11.2 - Sentença Penal" "https://www.youtube.com/watch?v=I5sPXqCDarY" 29
        , Lesson "Fábio Roque Araújo" "Aula 11.3 - Sentença Penal" "https://www.youtube.com/watch?v=NAQegsKqtLo" 31
        , Lesson "Fábio Roque Araújo" "Aula 11.4 - Sentença Penal" "https://www.youtube.com/watch?v=S4m2tZkAnfI" 35
        , Lesson "Fábio Roque Araújo" "Aula 12.1 - Recursos" "https://www.youtube.com/watch?v=v6Bsx-MWUOo" 29
        , Lesson "Fábio Roque Araújo" "Aula 12.2 - Recursos" "https://www.youtube.com/watch?v=c-kH6i9F4S0" 30
        , Lesson "Fábio Roque Araújo" "Aula 12.3 - Recursos" "https://www.youtube.com/watch?v=ZDnhL5RD8W8" 31
        , Lesson "Fábio Roque Araújo" "Aula 12.4 - Recursos" "https://www.youtube.com/watch?v=lLqao42XGgk" 25
        , Lesson "Fábio Roque Araújo" "Aula 12.5 - Recursos" "https://www.youtube.com/watch?v=r2b6W-TuhdI" 18
        , Lesson "Fábio Roque Araújo" "Aula 13.1 - Revisão Criminal" "https://www.youtube.com/watch?v=6k_LOdrt0q8" 30
        , Lesson "Fábio Roque Araújo" "Aula 13.2 - Revisão Criminal" "https://www.youtube.com/watch?v=LstBa881tgE" 26
        , Lesson "Fábio Roque Araújo" "Aula 13.3 - Revisão Criminal" "https://www.youtube.com/watch?v=_OM_eNHwLJ8" 19
        , Lesson "Fábio Roque Araújo" "Aula 13.4 - Habeas Corpus e Mandado de Segurança" "https://www.youtube.com/watch?v=7-gvmvSACAk" 46
        , Lesson "Fábio Roque Araújo" "Aula 14.1 - Tribunal do Júri" "https://www.youtube.com/watch?v=YjQ8kh8M_sA" 26
        , Lesson "Fábio Roque Araújo" "Aula 14.2 - Tribunal do Júri" "https://www.youtube.com/watch?v=QceCXrGp00I" 16
        , Lesson "Fábio Roque Araújo" "Aula 14.3 - Tribunal do Júri" "https://www.youtube.com/watch?v=lQXwo9A7Q-Q" 26
        , Lesson "Fábio Roque Araújo" "Aula 14.4 - Tribunal do Júri" "https://www.youtube.com/watch?v=suqTVdXM6Vw" 27
        , Lesson "Fábio Roque Araújo" "Aula 14.5 - Tribunal do Júri" "https://www.youtube.com/watch?v=jKkOeRkaGTQ" 27
        , Lesson "Fábio Roque Araújo" "Aula 14.6 - Tribunal do Júri" "https://www.youtube.com/watch?v=s9HU0lew2uY" 15
        , Lesson "Fábio Roque Araújo" "Aula 15.1 - Acordo de Não Persecução Penal" "https://www.youtube.com/watch?v=kzIjXN4eCHs" 27
        , Lesson "Fábio Roque Araújo" "Aula 15.2 - Acordo de Não Persecução Penal" "https://www.youtube.com/watch?v=OjbCDZH3M9c" 28
        , Lesson "Fábio Roque Araújo" "Aula 15.3 - Acordo de Não Persecução Penal" "https://www.youtube.com/watch?v=KP_4Y1Bnago" 28
        , Lesson "Fábio Roque Araújo" "Aula 15.4 - Acordo de Não Persecução Penal" "https://www.youtube.com/watch?v=Ts48pm7_PJE" 29
        , Lesson "Fábio Roque Araújo" "Aula 15.5 - Acordo de Não Persecução Penal" "https://www.youtube.com/watch?v=IQcCKsY6LGQ" 29
        , Lesson "Fábio Roque Araújo" "Aula 15.6 - Acordo de Não Persecução Penal" "https://www.youtube.com/watch?v=VKdctkaPGvI" 26
        , Lesson "Fábio Roque Araújo" "Aula 15.7 - Acordo de Não Persecução Penal" "https://www.youtube.com/watch?v=AtObLObH2BM" 29
        , Lesson "Fábio Roque Araújo" "Aula 15.8 - Acordo de Não Persecução Penal" "https://www.youtube.com/watch?v=57v3_ktup-c" 18
        , Lesson "Fábio Roque Araújo" "Aula 16.1 - Colaboração Premiada" "https://www.youtube.com/watch?v=ZChJDajZ14Y" 11
        , Lesson "Fábio Roque Araújo" "Aula 16.2 - Colaboração Premiada" "https://www.youtube.com/watch?v=AMqL0-Z5AuI" 27
        , Lesson "Fábio Roque Araújo" "Aula 16.3 - Colaboração Premiada" "https://www.youtube.com/watch?v=Gs41NcHVtyA" 28
        ]
      )
    , ( "legislacao-penal-especial"
      , [ Lesson "Fábio Roque Araújo" "Aula 1 - Lei de Crimes Hediondos" "https://www.youtube.com/watch?v=iN_YNIzEw_8" 30
        , Lesson "Fábio Roque Araújo" "Aula 1.2 - Lei de Crimes Hediondos" "https://www.youtube.com/watch?v=htMRaB7YYO8" 29
        , Lesson "Fábio Roque Araújo" "Aula 1.3 - Lei de Crimes Hediondos" "https://www.youtube.com/watch?v=QrBfkwtkPLU" 30
        , Lesson "Fábio Roque Araújo" "Aula 1.4 - Lei de Crimes Hediondos" "https://www.youtube.com/watch?v=wG0e1fgeIHg" 31
        , Lesson "Fábio Roque Araújo" "Aula 2.1 - Lei do Crime de Tortura" "https://www.youtube.com/watch?v=Fig7QOmBRIY" 30
        , Lesson "Fábio Roque Araújo" "Aula 2.2 - Lei do Crime de Tortura" "https://www.youtube.com/watch?v=5UFCvswxLMw" 29
        , Lesson "Fábio Roque Araújo" "Aula 2.3 - Lei do Crime de Tortura" "https://www.youtube.com/watch?v=xAYf6NTNQbQ" 30
        , Lesson "Fábio Roque Araújo" "Aula 2.4 - Lei do Crime de Tortura" "https://www.youtube.com/watch?v=aze6HvaPT_Q" 27
        , Lesson "Fábio Roque Araújo" "Aula 3.1 - Lei de Interceptação Telefônica" "https://www.youtube.com/watch?v=ZNlTnHKfawM" 25
        , Lesson "Fábio Roque Araújo" "Aula 3.2 - Lei de Interceptação Telefônica" "https://www.youtube.com/watch?v=KLb4hbuc4K8" 25
        , Lesson "Fábio Roque Araújo" "Aula 4.1 - Crime de Lavagem de Dinheiro" "https://www.youtube.com/watch?v=l6mAPnMyGxA" 31
        , Lesson "Fábio Roque Araújo" "Aula 4.2 - Crime de Lavagem de Dinheiro" "https://www.youtube.com/watch?v=aA2rjISzR7Q" 28
        , Lesson "Fábio Roque Araújo" "Aula 4.3 - Crime de Lavagem de Dinheiro" "https://www.youtube.com/watch?v=v5b56qR7_iE" 28
        , Lesson "Fábio Roque Araújo" "Aula 4.4 - Crime de Lavagem de Dinheiro" "https://www.youtube.com/watch?v=O8kLkiBh0LA" 32
        , Lesson "Fábio Roque Araújo" "Aula 5.1 - Identificação Criminal" "https://www.youtube.com/watch?v=gU40IVvjz0U" 26
        , Lesson "Fábio Roque Araújo" "Aula 5.2 - Identificação Criminal" "https://www.youtube.com/watch?v=P7MawPs34Z4" 25
        , Lesson "Fábio Roque Araújo" "Aula 6.1 - Lei de Drogas" "https://www.youtube.com/watch?v=6-GIkrKWHB8" 25
        , Lesson "Fábio Roque Araújo" "Aula 6.2 - Lei de Drogas" "https://www.youtube.com/watch?v=43R26gU92YM" 25
        , Lesson "Fábio Roque Araújo" "Aula 6.3 - Lei de Drogas" "https://www.youtube.com/watch?v=siODebji_4E" 25
        , Lesson "Fábio Roque Araújo" "Aula 6.4 - Lei de Drogas" "https://www.youtube.com/watch?v=KVCZdpsEAus" 25
        , Lesson "Fábio Roque Araújo" "Aula 6.5 - Lei de Drogas" "https://www.youtube.com/watch?v=Ya33lrSwnic" 28
        , Lesson "Fábio Roque Araújo" "Aula 6.6 - Lei de Drogas" "https://www.youtube.com/watch?v=At5jVTEGT7E" 22
        , Lesson "Fábio Roque Araújo" "Aula 6.7 - Lei de Drogas" "https://www.youtube.com/watch?v=fcsMyb82Dio" 24
        , Lesson "Fábio Roque Araújo" "Aula 6.8 - Lei de Drogas" "https://www.youtube.com/watch?v=cFb8ZeDKI48" 27
        , Lesson "Fábio Roque Araújo" "Aula 6.9 - Lei de Drogas" "https://www.youtube.com/watch?v=_srJQ-zCtik" 30
        , Lesson "Fábio Roque Araújo" "Aula 6.10 - Lei de Drogas" "https://www.youtube.com/watch?v=Zt3gOzsuOGk" 35
        , Lesson "Fábio Roque Araújo" "Aula 7.1 - Crimes Tributários" "https://www.youtube.com/watch?v=5_0KmAhmLoA" 26
        , Lesson "Fábio Roque Araújo" "Aula 7.2 - Crimes Tributários" "https://www.youtube.com/watch?v=36fnnKr6-XQ" 26
        , Lesson "Fábio Roque Araújo" "Aula 8.1 - Organização Criminosa" "https://www.youtube.com/watch?v=qd0esQHsevU" 31
        , Lesson "Fábio Roque Araújo" "Aula 8.2 - Organização Criminosa" "https://www.youtube.com/watch?v=RkDRzRs7__o" 32
        , Lesson "Fábio Roque Araújo" "Aula 8.3 - Organização Criminosa" "https://www.youtube.com/watch?v=icpKNT2JE9M" 30
        , Lesson "Fábio Roque Araújo" "Aula 8.4 - Organização Criminosa" "https://www.youtube.com/watch?v=NhtpgmU71v0" 30
        , Lesson "Fábio Roque Araújo" "Aula 9.1 - Responsabilidade dos Prefeitos e Vereadores" "https://www.youtube.com/watch?v=6P8nJzeguF8" 27
        , Lesson "Fábio Roque Araújo" "Aula 9.2 - Responsabilidade dos Prefeitos e Vereadores" "https://www.youtube.com/watch?v=4lQkyldBE9g" 25
        , Lesson "Fábio Roque Araújo" "Aula 10.1 - Crime de Genocídio" "https://www.youtube.com/watch?v=3IwwGe1scbo" 26
        , Lesson "Fábio Roque Araújo" "Aula 10.2 - Crime de Genocídio" "https://www.youtube.com/watch?v=_QosZ7DJfIE" 28
        , Lesson "Fábio Roque Araújo" "Aula 10.3 - Crime de Genocídio" "https://www.youtube.com/watch?v=bJw-u85hMzg" 23
        , Lesson "Fábio Roque Araújo" "Aula 11.1 - Atribuições da Policia Federal" "https://www.youtube.com/watch?v=dsHsJQyTgpc" 28
        , Lesson "Fábio Roque Araújo" "Aula 11.2 - Atribuições da Policia Federal" "https://www.youtube.com/watch?v=XthXouFkrRo" 12
        , Lesson "Fábio Roque Araújo" "Aula 12.1 - Lei Maria da Penha" "https://www.youtube.com/watch?v=NyV5ooneEyQ" 12
        , Lesson "Fábio Roque Araújo" "Aula 12.2 - Lei Maria da Penha" "https://www.youtube.com/watch?v=y-tS2x7kyPs" 27
        , Lesson "Fábio Roque Araújo" "Aula 12.3 - Lei Maria da Penha" "https://www.youtube.com/watch?v=ohlKm61OEBY" 27
        , Lesson "Fábio Roque Araújo" "Aula 12.4 - Lei Maria da Penha" "https://www.youtube.com/watch?v=WbJEXVllCB8" 35
        , Lesson "Fábio Roque Araújo" "Aula 13.1 - Lei do Crime de Terrorismo" "https://www.youtube.com/watch?v=klM7p3t2Xuc" 28
        , Lesson "Fábio Roque Araújo" "Aula 13.2 - Lei do Crime de Terrorismo" "https://www.youtube.com/watch?v=5L4bqDK-Mic" 25
        , Lesson "Fábio Roque Araújo" "Aula 13.3 - Lei do Crime de Terrorismo" "https://www.youtube.com/watch?v=qVVtoFUMdk0" 21
        , Lesson "Fábio Roque Araújo" "Aula 14.1 - Crimes de Trânsito" "https://www.youtube.com/watch?v=wKIR587Dhqc" 26
        , Lesson "Fábio Roque Araújo" "Aula 14.2 - Crimes de Trânsito" "https://www.youtube.com/watch?v=iNQbxBpkkac" 24
        , Lesson "Fábio Roque Araújo" "Aula 14.3 - Crimes de Trânsito" "https://www.youtube.com/watch?v=YXu0gHtywnU" 28
        , Lesson "Fábio Roque Araújo" "Aula 14.4 - Crimes de Trânsito" "https://www.youtube.com/watch?v=PrXi7YB34Gk" 24
        , Lesson "Fábio Roque Araújo" "Aula 15.1 - Estatuto do Desarmamento" "https://www.youtube.com/watch?v=YTh0agHPFtk" 29
        , Lesson "Fábio Roque Araújo" "Aula 15.2 - Estatuto do Desarmamento" "https://www.youtube.com/watch?v=7w61pKtNUUc" 34
        , Lesson "Fábio Roque Araújo" "Aula 16.1 - Estatuto do Índio" "https://www.youtube.com/watch?v=VL8uqIM5ea4" 28
        , Lesson "Fábio Roque Araújo" "Aula 16.2 - Estatuto do Índio" "https://www.youtube.com/watch?v=PwN2R5qGQ2M" 29
        ]
      )
    , ( "direitos-humanos"
      , [ Lesson "Rafael Barretto" "Aula 01 - Teoria geral dos direitos humanos" "https://www.youtube.com/watch?v=spwDIfqtW2k" 79
        , Lesson "Rafael Barretto" "Aula 02 - Teoria geral dos direitos humanos" "https://www.youtube.com/watch?v=82MUrKRubfI" 76
        , Lesson "Rafael Barretto" "Aula 03 - Teoria geral dos direitos humanos" "https://www.youtube.com/watch?v=oKOBysS34GQ" 98
        , Lesson "Rafael Barretto" "Aula 04 - O Brasil e os direitos humanos" "https://www.youtube.com/watch?v=XlBR1qNslgA" 81
        , Lesson "Rafael Barretto" "Aula 05 - O Brasil e os direitos humanos" "https://www.youtube.com/watch?v=b9WKIdrNyE0" 70
        , Lesson "Rafael Barretto" "Aula 06 - O Brasil e os direitos humanos" "https://www.youtube.com/watch?v=OX5cmmH6kt8" 67
        , Lesson "Rafael Barretto" "Aula 07 - Proteção internacional dos direitos humanos" "https://www.youtube.com/watch?v=YmcV9snoXRA" 75
        , Lesson "Rafael Barretto" "Aula 08 - Proteção internacional dos direitos humanos" "https://www.youtube.com/watch?v=CYM_rEgx5ck" 87
        , Lesson "Rafael Barretto" "Aula 09 - Sistema universal de proteção" "https://www.youtube.com/watch?v=2JGnENEuOdM" 87
        , Lesson "Rafael Barretto" "Aula 10 - Sistema universal de proteção" "https://www.youtube.com/watch?v=SF4MIFAEfWk" 78
        , Lesson "Rafael Barretto" "Aula 11 - Pacto Internacional de Direitos Civis e Políticos" "https://www.youtube.com/watch?v=hFbe0SMwFPs" 81
        , Lesson "Rafael Barretto" "Aula 12 - Pacto Internacional de Direitos Econômicos, Sociais e Culturais" "https://www.youtube.com/watch?v=csrG3Nbf0j4" 68
        , Lesson "Rafael Barretto" "Aula 13 - Convenção da ONU sobre discriminação racial" "https://www.youtube.com/watch?v=Yf7BQEdic1M" 60
        , Lesson "Rafael Barretto" "Aula 14 - Convenção da ONU sobre discriminação contra a mulher" "https://www.youtube.com/watch?v=rJx0PbwgZ1w" 70
        , Lesson "Rafael Barretto" "Aula 15 - Convenção contra a tortura" "https://www.youtube.com/watch?v=ClsC9JFDwZY" 61
        , Lesson "Rafael Barretto" "Aula 16 - Convenção sobre os direitos da criança" "https://www.youtube.com/watch?v=6t9NtZ7oKMQ" 97
        , Lesson "Rafael Barretto" "Aula 17 - Convenção sobre os direitos da criança" "https://www.youtube.com/watch?v=ggumhEkm3_M" 45
        , Lesson "Rafael Barretto" "Aula 18 - Convenção sobre os direitos dos trabalhadores migrantes" "https://www.youtube.com/watch?v=JCV5UlhtyDQ" 66
        , Lesson "Rafael Barretto" "Aula 19 - Convenção sobre os direitos dos trabalhadores migrantes" "https://www.youtube.com/watch?v=c291KjchoAM" 44
        , Lesson "Rafael Barretto" "Aula 20 - Sistema interamericano de proteção" "https://www.youtube.com/watch?v=AHOrFtm8Jmw" 45
        , Lesson "Rafael Barretto" "Aula 21 - Sistema interamericano de proteção" "https://www.youtube.com/watch?v=0oaVc0HacrE" 66
        , Lesson "Rafael Barretto" "Aula 22 - Sistema interamericano de proteção" "https://www.youtube.com/watch?v=Vb_D2liOnRo" 72
        , Lesson "Rafael Barretto" "Aula 23 - Sistema interamericano de proteção" "https://www.youtube.com/watch?v=7mRweesAXXU" 76
        , Lesson "Rafael Barretto" "Aula 24 - Outros temas do edital" "https://www.youtube.com/watch?v=oYTArxb_tsM" 76
        , Lesson "Rafael Barretto" "Aula 25 - Trabalho escravo" "https://www.youtube.com/watch?v=AOgrHaiIYA8" 55
        , Lesson "Rafael Barretto" "Aula 26 - Trabalho escravo" "https://www.youtube.com/watch?v=UWHsxPgCAT0" 63
        , Lesson "Rafael Barretto" "Aula 27 - Temas finais do edital" "https://www.youtube.com/watch?v=Dgbkw7khtNA" 64
        ]
      )
    , ( "contabilidade-geral"
      , [ Lesson "JC Concursos" "Aula 01 - Conceitos Iniciais" "https://www.youtube.com/watch?v=aZHPixqBvhI" 25
        , Lesson "JC Concursos" "Aula 02 - Estudo do Patrimônio" "https://www.youtube.com/watch?v=LhslWBz5R7w" 25
        , Lesson "JC Concursos" "Aula 03 - Situações Patrimoniais" "https://www.youtube.com/watch?v=4BP_uflzXv8" 29
        , Lesson "JC Concursos" "Aula 04 - Contas" "https://www.youtube.com/watch?v=oLkFQjV5mKA" 28
        , Lesson "JC Concursos" "Aula 05 - Teoria das Contas" "https://www.youtube.com/watch?v=wSQhKfxRpOI" 26
        , Lesson "JC Concursos" "Aula 06 - Funcionamento das Contas" "https://www.youtube.com/watch?v=HLRV8SjL070" 26
        , Lesson "JC Concursos" "Aula 07 - Fatos Contábeis" "https://www.youtube.com/watch?v=y41F652LyMo" 26
        , Lesson "JC Concursos" "Aula 08 - Escrituração" "https://www.youtube.com/watch?v=SV1l6df6RJo" 25
        , Lesson "JC Concursos" "Aula 09 - Livros de Escrituração" "https://www.youtube.com/watch?v=Hbo81e7JbUk" 30
        , Lesson "JC Concursos" "Aula 10 - Fórmulas de Lançamento" "https://www.youtube.com/watch?v=YGC2jR5U-OM" 21
        , Lesson "JC Concursos" "Aula 11 - Correção de Erros de Escrituração" "https://www.youtube.com/watch?v=o40-KEny5Rg" 20
        , Lesson "JC Concursos" "Aula 12 - Regimes Contábeis" "https://www.youtube.com/watch?v=EusSFUYePLs" 22
        , Lesson "JC Concursos" "Aula 13 - Plano de Contas e Balancete" "https://www.youtube.com/watch?v=VrtcnLvDAW4" 26
        , Lesson "JC Concursos" "Aula 14 - Exercício Social e Demonstrações Contábeis" "https://www.youtube.com/watch?v=b310V-KQOPQ" 29
        , Lesson "JC Concursos" "Aula 15 - Estrutura do Balanço Patrimonial" "https://www.youtube.com/watch?v=pSL-8UIS4yg" 26
        , Lesson "JC Concursos" "Aula 16 - Ativo Circulante" "https://www.youtube.com/watch?v=SPpM-ed--Yc" 23
        , Lesson "JC Concursos" "Aula 17 - Recebimentos de Vendas a Prazo" "https://www.youtube.com/watch?v=qWTcBP8xeEA" 24
        , Lesson "JC Concursos" "Aula 18 - Despesas e Receitas Antecipadas" "https://www.youtube.com/watch?v=1ls3tY5Op1U" 24
        , Lesson "JC Concursos" "Aula 19 - Custo de Aquisição de Estoques" "https://www.youtube.com/watch?v=1kVqFk_fFyY" 23
        , Lesson "JC Concursos" "Aula 20 - Tributos na Compra de Estoques" "https://www.youtube.com/watch?v=b1NmmEGrpfA" 22
        , Lesson "JC Concursos" "Aula 21 - Operações com Mercadorias/Inventário Periódico" "https://www.youtube.com/watch?v=Dw4IHA_KypQ" 24
        , Lesson "JC Concursos" "Aula 22 - Inventário Permanente - Custo Específico e Método do Varejo" "https://www.youtube.com/watch?v=wELobpjhHcY" 22
        , Lesson "JC Concursos" "Aula 23 - Inventário Permanente - PEPS/UEPS" "https://www.youtube.com/watch?v=vusf5arSzRI" 27
        , Lesson "JC Concursos" "Aula 24 - Inventário Permanente - MPM/MPF" "https://www.youtube.com/watch?v=UJfox0IZwGE" 27
        , Lesson "JC Concursos" "Aula 25 - Critérios de Avaliação de Estoques" "https://www.youtube.com/watch?v=gRo0T1XewZU" 28
        , Lesson "JC Concursos" "Aula 26 - Ativo Realizável a Longo Prazo e Investimentos" "https://www.youtube.com/watch?v=fuaCEkkcLUA" 28
        , Lesson "JC Concursos" "Aula 28 - Depreciação" "https://www.youtube.com/watch?v=TVanXUFu3vk" 28
        , Lesson "JC Concursos" "Intangível - Parte 1" "https://www.youtube.com/watch?v=it_c-Umr-oo" 25
        , Lesson "JC Concursos" "Intangível - Parte 2" "https://www.youtube.com/watch?v=05-sJwv4OGE" 26
        , Lesson "JC Concursos" "CPC 01 - Redução ao Valor Recuperável de Ativos - Questões - Parte 2" "https://www.youtube.com/watch?v=1PKP015Yu4E" 28
        ]
      )
    , ( "direito-tributario"
      , [ Lesson "TecConcursos" "01.01 - Apresentação e Conceito de Tributo" "https://www.youtube.com/watch?v=RAAnDPWMwBA" 40
        , Lesson "TecConcursos" "01.02 - Classificação Doutrinária dos Tributos" "https://www.youtube.com/watch?v=ujm6EOZz9FA" 11
        , Lesson "TecConcursos" "01.03 - Natureza jurídica específica dos tributos" "https://www.youtube.com/watch?v=Bd9FIJQoAsc" 15
        , Lesson "TecConcursos" "02.01 - Impostos" "https://www.youtube.com/watch?v=3geyJaKp5BE" 40
        , Lesson "TecConcursos" "02.02 - Taxas" "https://www.youtube.com/watch?v=HtXSiav9tXM" 51
        , Lesson "TecConcursos" "02.03 - Taxas x Preços Públicos x Pedágio" "https://www.youtube.com/watch?v=6_FBrYRA_ug" 30
        , Lesson "TecConcursos" "02.04 - Contribuições de Melhoria CF/1988 e CTN" "https://www.youtube.com/watch?v=twL-Mnp2P_M" 29
        , Lesson "TecConcursos" "02.05 - Empréstimos Compulsórios" "https://www.youtube.com/watch?v=3GXCJ60DvFc" 20
        , Lesson "TecConcursos" "02.06 - Contribuições Especiais CF/1988" "https://www.youtube.com/watch?v=lgRW9Z51HcE" 54
        , Lesson "TecConcursos" "03.01 - Princípios - Parte 1" "https://www.youtube.com/watch?v=aM3bo9mZMqg" 21
        , Lesson "TecConcursos" "03.01 - Princípios Tributários - Parte 2 - Legalidade" "https://www.youtube.com/watch?v=Bq5VXI4m9ZI" 40
        , Lesson "TecConcursos" "03.01 - Princípios Tributários - Parte 3" "https://www.youtube.com/watch?v=CUU_dlRgtl8" 30
        , Lesson "TecConcursos" "03.01 - Princípios Tributários - Parte 4" "https://www.youtube.com/watch?v=fkUsVg1RLxE" 31
        , Lesson "TecConcursos" "03.01 - Princípios Tributários - Parte 5 - Anterioridade do Exercício" "https://www.youtube.com/watch?v=QMSaiP7ZlrQ" 23
        , Lesson "TecConcursos" "03.01 - Princípios Tributários - Parte 6 - Anterioridade Nonagesimal" "https://www.youtube.com/watch?v=-jtVkZFIaeA" 21
        , Lesson "TecConcursos" "03.01 - Princípios Tributários - Parte 7" "https://www.youtube.com/watch?v=oPCbRVgSdP4" 33
        , Lesson "TecConcursos" "03.01 - Princípios Tributários - Parte 8" "https://www.youtube.com/watch?v=GcP8BdHeuG0" 38
        , Lesson "TecConcursos" "03.01 - Princípios Tributários - Parte 9" "https://www.youtube.com/watch?v=CwRH_ciUvXw" 25
        , Lesson "TecConcursos" "03.02 - Imunidades Tributárias - Parte 1 - Introdução" "https://www.youtube.com/watch?v=zh3CDGbKfGk" 32
        , Lesson "TecConcursos" "03.02 - Imunidades Tributárias - Parte 2 - Imunidade Recíproca" "https://www.youtube.com/watch?v=ygpssy588Jk" 36
        , Lesson "TecConcursos" "03.02 - Imunidades Tributárias - Parte 3 - Outras Imunidades" "https://www.youtube.com/watch?v=eOSsv7ikRt8" 41
        , Lesson "TecConcursos" "04.01 - Competência para Legislar sobre Direito Tributário" "https://www.youtube.com/watch?v=9UsimbL3_sU" 24
        , Lesson "TecConcursos" "04.02 - Competência tributária - conceito e características" "https://www.youtube.com/watch?v=xD8d3qmCb_o" 32
        , Lesson "TecConcursos" "04.03 - Repartição da competência tributária" "https://www.youtube.com/watch?v=vhBoyrD2C_w" 22
        , Lesson "TecConcursos" "04.04 - Bitributação e bis in idem" "https://www.youtube.com/watch?v=QTMbIhtjNlE" 16
        , Lesson "TecConcursos" "05.01 - Disposições Gerais da Legislação arts. 96 a 100 do CTN" "https://www.youtube.com/watch?v=nqn9_D2EUxA" 58
        , Lesson "TecConcursos" "05.02 - Vigência e Aplicação da Legislação Tributária" "https://www.youtube.com/watch?v=ztxzrAeMVv0" 47
        , Lesson "TecConcursos" "05.03 - Interpretação e Integração da Legislação Tributária" "https://www.youtube.com/watch?v=Oz6lwd2yeTI" 45
        , Lesson "TecConcursos" "06.01 - Obrigação tributária - conceito, obrigação principal e acessória" "https://www.youtube.com/watch?v=xGJniwvDiLg" 19
        , Lesson "TecConcursos" "06.02 - Fato Gerador - arts. 114 a 118 do CTN" "https://www.youtube.com/watch?v=cgqxMiYuxPg" 63
        , Lesson "TecConcursos" "06.03 - Sujeito Ativo e Passivo" "https://www.youtube.com/watch?v=SDz8m-fIPso" 33
        , Lesson "TecConcursos" "06.04 - Solidariedade" "https://www.youtube.com/watch?v=qYVXGrKjjMM" 21
        , Lesson "TecConcursos" "06.05 - Capacidade Tributária" "https://www.youtube.com/watch?v=9wNsme6-Ubw" 11
        , Lesson "TecConcursos" "06.06 - Domicílio Tributário" "https://www.youtube.com/watch?v=XDDRfG75z8k" 15
        , Lesson "TecConcursos" "06.07 - Responsabilidade Tributária - Parte 1" "https://www.youtube.com/watch?v=ZxI93XOfm70" 48
        , Lesson "TecConcursos" "06.07 - Responsabilidade Tributária - Parte 2" "https://www.youtube.com/watch?v=h0aVYObD3vs" 51
        , Lesson "TecConcursos" "06.07 - Responsabilidade Tributária - Parte 3" "https://www.youtube.com/watch?v=T8wni3W8h1s" 41
        , Lesson "TecConcursos" "07.01 - Disposições Gerais do Crédito Tributário" "https://www.youtube.com/watch?v=QdcLxxh5tus" 13
        , Lesson "TecConcursos" "07.02 - Lançamento e Constituição do Crédito Tributário - Parte 1" "https://www.youtube.com/watch?v=h3_Gp1diPdo" 56
        , Lesson "TecConcursos" "07.02 - Lançamento e Constituição do Crédito Tributário - Parte 2" "https://www.youtube.com/watch?v=4TsZmzg6F6g" 54
        , Lesson "TecConcursos" "07.03 - Suspensão da Exigibilidade do Crédito Tributário" "https://www.youtube.com/watch?v=2pw1y4cxeTQ" 61
        , Lesson "TecConcursos" "07.04 - Extinção do Crédito Tributário - Parte 1" "https://www.youtube.com/watch?v=Qq76zZErikc" 48
        , Lesson "TecConcursos" "07.04 - Extinção do Crédito Tributário - Parte 2" "https://www.youtube.com/watch?v=RDobd57cstk" 38
        , Lesson "TecConcursos" "07.04 - Extinção do Crédito Tributário - Parte 3" "https://www.youtube.com/watch?v=zH_WQ9mzaBQ" 49
        , Lesson "TecConcursos" "07.04 - Extinção do Crédito Tributário - Parte 4" "https://www.youtube.com/watch?v=zaCTmuwDJ_E" 41
        , Lesson "TecConcursos" "07.05 - Exclusão do Crédito Tributário" "https://www.youtube.com/watch?v=C9N3Ngspfco" 35
        , Lesson "TecConcursos" "07.07 - Garantias e Privilégios do Crédito Tributário" "https://www.youtube.com/watch?v=meko3C5xJDQ" 37
        , Lesson "TecConcursos" "08.01 - Fiscalização Tributária" "https://www.youtube.com/watch?v=wcRKo35UXLY" 50
        , Lesson "TecConcursos" "08.02 - Dívida Ativa" "https://www.youtube.com/watch?v=ZtiQhHY8BXg" 16
        , Lesson "TecConcursos" "08.03 - Certidão Negativa" "https://www.youtube.com/watch?v=M-HsXeoWqV4" 14
        , Lesson "TecConcursos" "09.01.01 - Imposto sobre rendas e proventos de qualquer natureza" "https://www.youtube.com/watch?v=KYgKNHV7meg" 25
        , Lesson "TecConcursos" "09.01.02 - Imposto sobre Produtos Industrializados" "https://www.youtube.com/watch?v=LTA-9qHljGg" 18
        , Lesson "TecConcursos" "09.01.03 - Imposto sobre Operações Financeiras" "https://www.youtube.com/watch?v=tcg_typsiTA" 14
        , Lesson "TecConcursos" "09.01.05 - Imposto de Exportação" "https://www.youtube.com/watch?v=xD_7cc4SHNY" 8
        , Lesson "TecConcursos" "09.01.06 - Imposto de Importação" "https://www.youtube.com/watch?v=uv6G-Dti8gI" 8
        , Lesson "TecConcursos" "09.01.07 - Imposto Territorial Rural" "https://www.youtube.com/watch?v=NEWE1TmSSyE" 16
        , Lesson "TecConcursos" "09.02.02 - Imposto sobre Propriedade de Veículos Automotores" "https://www.youtube.com/watch?v=ufEop1m9C0k" 11
        , Lesson "TecConcursos" "09.02.03 - Imposto sobre a Transmissão Causa Mortis e Doação" "https://www.youtube.com/watch?v=ZthB5_3WG0U" 15
        , Lesson "TecConcursos" "09.03.01 - Imposto sobre Serviços de Qualquer Natureza - ISSQN" "https://www.youtube.com/watch?v=u2dub312ITU" 33
        , Lesson "TecConcursos" "09.03.02 - Imposto sobre a Propriedade Territorial Urbana - IPTU" "https://www.youtube.com/watch?v=BsnDUu0IwGU" 19
        , Lesson "TecConcursos" "09.03.03 - Imposto sobre Transmissão Inter Vivos de Bem Imóvel - ITBI" "https://www.youtube.com/watch?v=0Eku0b1wZSc" 15
        , Lesson "TecConcursos" "10 - Repartição de Receitas Tributárias" "https://www.youtube.com/watch?v=RYLRhadKukM" 24
        ]
      )
    , ( "estatistica-concursos"
      , [ Lesson "TecConcursos" "01.01.01 - Estatística descritiva, estatística inferencial, censo, amostra" "https://www.youtube.com/watch?v=t_99ZDXbrsM" 28
        , Lesson "TecConcursos" "01.01.02 - Tipos de variável - Parte 1" "https://www.youtube.com/watch?v=6719RimLA0c" 21
        , Lesson "TecConcursos" "01.01.02 - Tipos de variável - Parte 2" "https://www.youtube.com/watch?v=-kwMB5KuNqU" 32
        , Lesson "TecConcursos" "01.02.01 - Formas não agrupadas de apresentação de dados - Parte 1" "https://www.youtube.com/watch?v=3jsWdocGSsw" 23
        , Lesson "TecConcursos" "01.02.01 - Formas não agrupadas de apresentação de dados - Parte 2" "https://www.youtube.com/watch?v=p-KZBWOz6Gw" 16
        , Lesson "TecConcursos" "01.02.01 - Formas não agrupadas de apresentação de dados - Parte 3" "https://www.youtube.com/watch?v=ZGMw22Fe7QE" 18
        , Lesson "TecConcursos" "01.02.02 - Distribuição de frequências - Parte 1" "https://www.youtube.com/watch?v=5LidflOVXvM" 35
        , Lesson "TecConcursos" "01.02.02 - Distribuição de frequências - Parte 2" "https://www.youtube.com/watch?v=yyA-z0OxxJQ" 32
        , Lesson "TecConcursos" "01.02.04 - Dados em classe - Parte 1" "https://www.youtube.com/watch?v=E8XvCJ_B7zQ" 33
        , Lesson "TecConcursos" "01.02.04 - Dados em classe - Parte 2" "https://www.youtube.com/watch?v=iXWtiDPK8Tg" 15
        , Lesson "TecConcursos" "01.03.01.01 - Média para dados não agrupados - Parte 1" "https://www.youtube.com/watch?v=dmJJ2DAegMk" 18
        , Lesson "TecConcursos" "01.03.01.01 - Média para dados não agrupados - Parte 2" "https://www.youtube.com/watch?v=OUd4NRiQaY0" 17
        , Lesson "TecConcursos" "01.03.01.02 - Propriedades da média aritmética" "https://www.youtube.com/watch?v=dWvNNl-7SQU" 19
        , Lesson "TecConcursos" "01.03.01.03 - Média para dados agrupados por valor - Parte 1" "https://www.youtube.com/watch?v=9_LMlsOWAnM" 28
        , Lesson "TecConcursos" "01.03.01.03 - Média para dados agrupados por valor - Parte 2" "https://www.youtube.com/watch?v=Bak99VCwk3Q" 22
        , Lesson "TecConcursos" "01.03.01.04 - Média para dados em classe - Parte 1" "https://www.youtube.com/watch?v=SsZDIyKMBmc" 18
        , Lesson "TecConcursos" "01.03.01.04 - Média para dados em classe - Parte 2" "https://www.youtube.com/watch?v=hg6NF_poGz4" 24
        , Lesson "TecConcursos" "01.03.01.05 - Média ponderada - Parte 1" "https://www.youtube.com/watch?v=GWKMiUL-kig" 10
        , Lesson "TecConcursos" "01.03.01.05 - Média ponderada - Parte 2" "https://www.youtube.com/watch?v=05WcM5p6fdI" 17
        , Lesson "TecConcursos" "01.03.01.06 - Média geométrica" "https://www.youtube.com/watch?v=xVRoWarEGUM" 5
        , Lesson "TecConcursos" "01.03.01.07 - Média harmônica" "https://www.youtube.com/watch?v=mEXP105IE5E" 14
        , Lesson "TecConcursos" "01.03.02 - Quantis ou Mediana - Parte 1" "https://www.youtube.com/watch?v=YxAW6zMp7Vk" 28
        , Lesson "TecConcursos" "01.03.02 - Quantis ou Mediana - Parte 5" "https://www.youtube.com/watch?v=FJ789UTJpJs" 7
        , Lesson "TecConcursos" "01.03.02 - Quantis ou Mediana - Parte 6" "https://www.youtube.com/watch?v=XdP2K6kZlv0" 17
        , Lesson "TecConcursos" "01.03.02 - Quantis ou Mediana - Parte 7" "https://www.youtube.com/watch?v=rZXsWJTMfJg" 21
        , Lesson "TecConcursos" "01.03.02 - Quantis ou Mediana - Parte 8" "https://www.youtube.com/watch?v=BHT6qxoUrpQ" 35
        , Lesson "TecConcursos" "01.03.02 - Quantis ou Mediana - Parte 9" "https://www.youtube.com/watch?v=eUupVAanKpg" 15
        , Lesson "TecConcursos" "01.03.03 - Moda - Parte 1" "https://www.youtube.com/watch?v=uE003XecJQI" 14
        , Lesson "TecConcursos" "01.03.03 - Moda - Parte 2" "https://www.youtube.com/watch?v=QZaR7XuaaWk" 26
        , Lesson "TecConcursos" "01.03.03 - Moda - Parte 3" "https://www.youtube.com/watch?v=9PrGIOzxFOU" 14
        , Lesson "TecConcursos" "01.03.03 - Moda - Parte 4" "https://www.youtube.com/watch?v=_8iT9InO45k" 22
        , Lesson "TecConcursos" "01.03.03 - Moda - Parte 5" "https://www.youtube.com/watch?v=oTNC3mXXvoQ" 35
        , Lesson "TecConcursos" "01.04.01 - Introdução às medidas de dispersão - Parte 1" "https://www.youtube.com/watch?v=qUlnUxbw6NI" 11
        , Lesson "TecConcursos" "01.04.01 - Introdução às medidas de dispersão - Parte 2" "https://www.youtube.com/watch?v=pFXn7YppiAw" 16
        , Lesson "TecConcursos" "01.04.02 - Intervalo interquartílico - Parte 1" "https://www.youtube.com/watch?v=8GCxgMLo7UE" 18
        , Lesson "TecConcursos" "01.04.02 - Intervalo interquartílico - Parte 2" "https://www.youtube.com/watch?v=fRp1aS5YoL0" 21
        , Lesson "TecConcursos" "01.04.03 - Desvio em relação à média aritmética" "https://www.youtube.com/watch?v=fj49_oeyaI8" 24
        , Lesson "TecConcursos" "01.04.04 - Desvio médio - Parte 1" "https://www.youtube.com/watch?v=WOF_p-hzD_g" 14
        , Lesson "TecConcursos" "01.04.04 - Desvio médio - Parte 2" "https://www.youtube.com/watch?v=Qs5s8F9wHk4" 32
        , Lesson "TecConcursos" "01.04.04 - Desvio médio - Parte 3" "https://www.youtube.com/watch?v=M5H1tlh9Cyo" 23
        , Lesson "TecConcursos" "01.04.05 - Desvio padrão e variância - Parte 1" "https://www.youtube.com/watch?v=2sXIq68K-Nc" 21
        , Lesson "TecConcursos" "01.04.05 - Desvio padrão e variância - Parte 2" "https://www.youtube.com/watch?v=wExZlJ6Ag98" 29
        , Lesson "TecConcursos" "01.04.05 - Desvio padrão e variância - Parte 3 (Opcional)" "https://www.youtube.com/watch?v=Evt48hobKsE" 15
        , Lesson "TecConcursos" "01.04.05 - Desvio padrão e variância - Parte 4" "https://www.youtube.com/watch?v=zTq41hYnT5M" 14
        , Lesson "TecConcursos" "01.04.05 - Desvio padrão e variância - Parte 5" "https://www.youtube.com/watch?v=GS5NpCg9HHs" 16
        , Lesson "TecConcursos" "01.04.05 - Desvio padrão e variância - Parte 6" "https://www.youtube.com/watch?v=JmSBbj2kIuY" 16
        , Lesson "TecConcursos" "01.04.05 - Desvio padrão e variância - Parte 7" "https://www.youtube.com/watch?v=PGTzkJDbZX8" 21
        , Lesson "TecConcursos" "01.09 - Box Plot" "https://www.youtube.com/watch?v=AC-OW6fFBF4" 30
        , Lesson "TecConcursos" "01.11.02 - Coeficiente de correlação linear - Parte 1" "https://www.youtube.com/watch?v=bqHrXPM7f3I" 30
        , Lesson "TecConcursos" "01.11.02 - Coeficiente de correlação linear - Parte 2" "https://www.youtube.com/watch?v=DdE5wCa7I5I" 16
        , Lesson "TecConcursos" "01.11.02 - Coeficiente de correlação linear - Parte 3" "https://www.youtube.com/watch?v=tCm3HWcumRs" 25
        , Lesson "TecConcursos" "01.11.02 - Coeficiente de correlação linear - Parte 4" "https://www.youtube.com/watch?v=eL5-eTYIZKw" 21
        , Lesson "TecConcursos" "01.11.02 - Coeficiente de correlação linear - Parte 5 - Exercícios" "https://www.youtube.com/watch?v=zHRsa0MXL5o" 46
        , Lesson "TecConcursos" "01.11.02 - Coeficiente de correlação linear - Parte 6" "https://www.youtube.com/watch?v=KasWkFLwrWg" 24
        , Lesson "TecConcursos" "02.01 - Probabilidade - Parte 1" "https://www.youtube.com/watch?v=9lFGDHu2xck" 32
        , Lesson "TecConcursos" "02.01 - Probabilidade - Parte 2" "https://www.youtube.com/watch?v=7CiGsALYeHE" 22
        , Lesson "TecConcursos" "02.02 - Probabilidade Condicional - Parte 1" "https://www.youtube.com/watch?v=bui-UIvuonk" 12
        , Lesson "TecConcursos" "02.02 - Probabilidade Condicional - Parte 2" "https://www.youtube.com/watch?v=7e0qoaJkbIs" 34
        , Lesson "TecConcursos" "02.03 - Probabilidade da intersecção - Parte 4" "https://www.youtube.com/watch?v=xf8i3GaBtPY" 25
        , Lesson "TecConcursos" "02.03 - Probabilidade da intersecção - Parte 1" "https://www.youtube.com/watch?v=JQoNoNgAzcU" 16
        , Lesson "TecConcursos" "02.03 - Probabilidade da intersecção - Parte 1" "https://www.youtube.com/watch?v=vgqlu6kOlJM" 15
        , Lesson "TecConcursos" "02.03 - Probabilidade da intersecção - Parte 3" "https://www.youtube.com/watch?v=wgPF7X_31og" 11
        , Lesson "TecConcursos" "02.04 - Probabilidade da união - Parte 1" "https://www.youtube.com/watch?v=4cN5qbozxuY" 26
        , Lesson "TecConcursos" "02.04 - Probabilidade da união - Parte 2" "https://www.youtube.com/watch?v=EsYDkRzf_Gw" 28
        , Lesson "TecConcursos" "02.05 - Eventos independentes e mutuamente excludentes - Parte 1" "https://www.youtube.com/watch?v=kHJOS-WN0A8" 21
        , Lesson "TecConcursos" "02.05 - Eventos independentes e mutuamente excludentes - Parte 2" "https://www.youtube.com/watch?v=RVVPEuBqUhQ" 26
        , Lesson "TecConcursos" "02.06 - Probabilidade do evento complementar - Parte 1" "https://www.youtube.com/watch?v=eI69gdyqb-g" 18
        , Lesson "TecConcursos" "02.06 - Probabilidade do evento complementar - Parte 2" "https://www.youtube.com/watch?v=s_CXfyELxUk" 36
        , Lesson "TecConcursos" "02.07 - Teorema da probabilidade total - Parte 1" "https://www.youtube.com/watch?v=6eG1s9wyy6A" 20
        , Lesson "TecConcursos" "02.07 - Teorema da probabilidade total - Parte 2" "https://www.youtube.com/watch?v=lUfE5Fbixeg" 44
        , Lesson "TecConcursos" "02.08 - Teorema de Bayes - Parte 1" "https://www.youtube.com/watch?v=GIquzgp2RFw" 28
        , Lesson "TecConcursos" "02.08 - Teorema de Bayes - Parte 2" "https://www.youtube.com/watch?v=JN2OFC38_n0" 28
        , Lesson "TecConcursos" "02.09 - Probabilidade e análise combinatória - Parte 1" "https://www.youtube.com/watch?v=XxHrZoozvPY" 12
        , Lesson "TecConcursos" "02.09 - Probabilidade e análise combinatória - Parte 2" "https://www.youtube.com/watch?v=vaFT-28gmNU" 46
        , Lesson "TecConcursos" "02.09 - Probabilidade e análise combinatória - Parte 3" "https://www.youtube.com/watch?v=5xabgZQsj7w" 29
        , Lesson "TecConcursos" "02.09 - Probabilidade e análise combinatória - Parte 4" "https://www.youtube.com/watch?v=IqovoCYY5rM" 50
        , Lesson "TecConcursos" "03.00 - Introdução às variáveis aleatórias" "https://www.youtube.com/watch?v=ke6uLFutDdU" 21
        , Lesson "TecConcursos" "03.01.01 - Distribuição de probabilidade de uma variável discreta - Parte 1" "https://www.youtube.com/watch?v=JOWx1sCnf20" 17
        , Lesson "TecConcursos" "03.01.01 - Distribuição de probabilidade de uma variável discreta - Parte 2" "https://www.youtube.com/watch?v=QBamYusF8t4" 33
        , Lesson "TecConcursos" "03.01.01 - Distribuição de probabilidade de uma variável discreta - Parte 3" "https://www.youtube.com/watch?v=hGruhlvaWNo" 31
        , Lesson "TecConcursos" "03.01.02 - Esperança, moda e quantis para variáveis discretas - Parte 1" "https://www.youtube.com/watch?v=uaT3VF4F97A" 32
        , Lesson "TecConcursos" "03.01.02 - Esperança, moda e quantis para variáveis discretas - Parte 2" "https://www.youtube.com/watch?v=wXox-afOjRg" 16
        , Lesson "TecConcursos" "03.01.02 - Esperança, moda e quantis para variáveis discretas - Parte 3" "https://www.youtube.com/watch?v=9zvjijy5V4g" 14
        , Lesson "TecConcursos" "03.01.02 - Esperança, moda e quantis para variáveis discretas - Parte 4" "https://www.youtube.com/watch?v=G7HWvhTMrEo" 6
        , Lesson "TecConcursos" "03.01.03 - Medidas de dispersão para variáveis discretas - Parte 1" "https://www.youtube.com/watch?v=jID-8uHK8YE" 16
        , Lesson "TecConcursos" "03.01.03 - Medidas de dispersão para variáveis discretas - Parte 2" "https://www.youtube.com/watch?v=4Ww-b3SszSA" 13
        , Lesson "TecConcursos" "03.01.03 - Medidas de dispersão para variáveis discretas - Parte 3" "https://www.youtube.com/watch?v=_W2PEeOn0uc" 7
        , Lesson "TecConcursos" "03.01.03 - Medidas de dispersão para variáveis discretas - Parte 4" "https://www.youtube.com/watch?v=QSZbXgByUiQ" 8
        , Lesson "TecConcursos" "03.02 - Covariância - Parte 1" "https://www.youtube.com/watch?v=NcidZX4wt4Y" 37
        , Lesson "TecConcursos" "03.02 - Covariância - Parte 2" "https://www.youtube.com/watch?v=gipnW12B9xE" 18
        , Lesson "TecConcursos" "03.02 - Covariância - Parte 3" "https://www.youtube.com/watch?v=HK-3bg-kzYA" 12
        , Lesson "TecConcursos" "03.03 - Correlação linear entre variáveis aleatórias" "https://www.youtube.com/watch?v=_oxjh5woChE" 27
        , Lesson "TecConcursos" "03.04.01 - Função densidade de probabilidade - Parte 1" "https://www.youtube.com/watch?v=MqKKNVt0PA8" 33
        , Lesson "TecConcursos" "03.04.01 - Função densidade de probabilidade - Parte 2" "https://www.youtube.com/watch?v=Ud8EEOQP4Ig" 25
        , Lesson "TecConcursos" "03.04.01 - Função densidade de probabilidade - Parte 3" "https://www.youtube.com/watch?v=OusqQ6cGUHc" 25
        , Lesson "TecConcursos" "03.04.02 - Função densidade de probabilidade - com integral" "https://www.youtube.com/watch?v=wRlJ0N570SI" 28
        , Lesson "TecConcursos" "03.04.03 - FDP para variáveis contínuas" "https://www.youtube.com/watch?v=8pOX9Iv5zOw" 25
        , Lesson "TecConcursos" "03.04.04 - FDP para variáveis contínuas - com integral" "https://www.youtube.com/watch?v=_ewwJxG7fhs" 24
        , Lesson "TecConcursos" "03.04.05 - Esperança, mediana e moda para variáveis contínuas - Parte 1" "https://www.youtube.com/watch?v=iF8D2XnS1F8" 18
        , Lesson "TecConcursos" "03.04.05 - Esperança, mediana e moda para variáveis contínuas - Parte 2" "https://www.youtube.com/watch?v=F9w4pXxce9A" 17
        , Lesson "TecConcursos" "03.04.05 - Esperança, mediana e moda para variáveis contínuas - Parte 3" "https://www.youtube.com/watch?v=vJPYNbOFnOo" 11
        , Lesson "TecConcursos" "03.04.05 - Esperança, mediana e moda para variáveis contínuas - Parte 4" "https://www.youtube.com/watch?v=Z7VZuZxc7j0" 14
        , Lesson "TecConcursos" "03.04.06 - Medidas de dispersão para variáveis contínuas" "https://www.youtube.com/watch?v=J4vlibc487g" 12
        , Lesson "TecConcursos" "03.05 - Teorema de Chebyshev" "https://www.youtube.com/watch?v=W3ESVrwwnjI" 26
        , Lesson "TecConcursos" "04.01 - Distribuição uniforme discreta" "https://www.youtube.com/watch?v=aordCOs1ggM" 29
        , Lesson "TecConcursos" "04.02 - Distribuição de Bernoulli" "https://www.youtube.com/watch?v=j0HmgMNcOOQ" 28
        , Lesson "TecConcursos" "04.03 - Distribuição Binomial - Parte 1" "https://www.youtube.com/watch?v=O2WwMfC4Do4" 26
        , Lesson "TecConcursos" "04.03 - Distribuição Binomial - Parte 2" "https://www.youtube.com/watch?v=b_yNn4IdAMw" 41
        , Lesson "TecConcursos" "04.03 - Distribuição Binomial - Parte 3" "https://www.youtube.com/watch?v=LLcUYSYERAM" 28
        , Lesson "TecConcursos" "04.03 - Distribuição Binomial - Parte 4" "https://www.youtube.com/watch?v=GE8Dx8yGLtk" 40
        , Lesson "TecConcursos" "04.04 - Distribuição de Poisson - Parte 1" "https://www.youtube.com/watch?v=ZctEapUDGLk" 25
        , Lesson "TecConcursos" "04.04 - Distribuição de Poisson - Parte 2" "https://www.youtube.com/watch?v=-DbE04taKmA" 31
        , Lesson "TecConcursos" "04.04 - Distribuição de Poisson - Parte 3" "https://www.youtube.com/watch?v=4zO3wjcK0TY" 16
        , Lesson "TecConcursos" "04.05 - Distribuição Geométrica" "https://www.youtube.com/watch?v=yb7Qn66Ff00" 29
        , Lesson "TecConcursos" "04.06 - Distribuição Hipergeométrica - Parte 1" "https://www.youtube.com/watch?v=Ow8fvVZcEYQ" 26
        , Lesson "TecConcursos" "04.06 - Distribuição Hipergeométrica - Parte 2" "https://www.youtube.com/watch?v=z6-kuSdYCYY" 13
        , Lesson "TecConcursos" "04.07 - Distribuição binomial negativa - Parte 1" "https://www.youtube.com/watch?v=ubmU8QRnGUM" 47
        , Lesson "TecConcursos" "04.07 - Distribuição binomial negativa - Parte 2" "https://www.youtube.com/watch?v=ySnc0sbwBdk" 34
        , Lesson "TecConcursos" "05.01 - Distribuição uniforme contínua" "https://www.youtube.com/watch?v=sj3-3JCs-4E" 24
        , Lesson "TecConcursos" "05.02 - Distribuição normal - Parte 1" "https://www.youtube.com/watch?v=Mh0fGw-nFVw" 35
        , Lesson "TecConcursos" "05.02 - Distribuição normal - Parte 2" "https://www.youtube.com/watch?v=eLDzTwxTa_0" 19
        , Lesson "TecConcursos" "05.02 - Distribuição normal - Parte 3" "https://www.youtube.com/watch?v=gqaP0c4MU3U" 42
        , Lesson "TecConcursos" "05.02 - Distribuição normal - Parte 4" "https://www.youtube.com/watch?v=HpKp2gHBqKQ" 30
        , Lesson "TecConcursos" "05.02 - Distribuição normal - Parte 5" "https://www.youtube.com/watch?v=dqMpaVdkoKY" 27
        , Lesson "TecConcursos" "05.02 - Distribuição normal - Parte 6" "https://www.youtube.com/watch?v=oG7YUynHNPQ" 33
        , Lesson "TecConcursos" "05.02 - Distribuição normal - Parte 7" "https://www.youtube.com/watch?v=rUlSMJd_IyY" 14
        , Lesson "TecConcursos" "05.03 - Aproximação normal à binomial - Parte 1" "https://www.youtube.com/watch?v=9v5_BqCEtYI" 38
        , Lesson "TecConcursos" "05.03 - Aproximação normal à binomial - Parte 2" "https://www.youtube.com/watch?v=WOL248xwliA" 58
        , Lesson "TecConcursos" "05.04 - Distribuição exponencial - Parte 1" "https://www.youtube.com/watch?v=0regS0C1LZk" 15
        , Lesson "TecConcursos" "05.04 - Distribuição exponencial - Parte 2" "https://www.youtube.com/watch?v=k6nRNlKsjFc" 21
        , Lesson "TecConcursos" "05.04 - Distribuição exponencial - Parte 3" "https://www.youtube.com/watch?v=TpcA9TNu47M" 32
        ]
      )
    , ( "conhecimentos-bancarios"
      , [ Lesson "Renan Duarte" "Estatuto Social da Caixa" "https://www.youtube.com/watch?v=3Mj8COs8IPk" 58
        , Lesson "Renan Duarte" "Aula 01 - Introdução aos Conhecimentos Bancários" "https://www.youtube.com/watch?v=ONrA5Yazj_Q" 43
        , Lesson "Renan Duarte" "Aula 02 - Órgãos Normativos e Instituições Supervisoras (1)" "https://www.youtube.com/watch?v=1yPetH3stFo" 28
        , Lesson "Renan Duarte" "Aula 03 - Órgãos Normativos e Instituições Supervisoras (2)" "https://www.youtube.com/watch?v=UizhdtRsGJg" 21
        , Lesson "Renan Duarte" "Aula 04 - Órgãos Normativos e Instituições Supervisoras (3)" "https://www.youtube.com/watch?v=ASx5xPH1DnA" 23
        , Lesson "Renan Duarte" "Aula 05 - Órgãos Normativos e Instituições Supervisoras (4)" "https://www.youtube.com/watch?v=UPMO9wKxdRQ" 24
        , Lesson "Renan Duarte" "Aula 06 - Órgãos Normativos e Instituições Supervisoras (5)" "https://www.youtube.com/watch?v=2cQnqdtfEC8" 6
        , Lesson "Renan Duarte" "Aula 07 - Órgãos Normativos e Instituições Supervisoras (6)" "https://www.youtube.com/watch?v=5AjhQx9S5nE" 8
        , Lesson "Renan Duarte" "Aula 08 - Órgãos Normativos e Instituições Supervisoras (7)" "https://www.youtube.com/watch?v=-VhMOjP89hc" 8
        , Lesson "Renan Duarte" "Aula 09 - Órgãos Normativos e Instituições Supervisoras (8)" "https://www.youtube.com/watch?v=tjYhZOSnLoc" 17
        , Lesson "Renan Duarte" "Aula 10 - Instituições Executoras e Operadoras (1)" "https://www.youtube.com/watch?v=HzujlBuIfhg" 22
        , Lesson "Renan Duarte" "Aula 11 - Instituições Executoras e Operadoras (2)" "https://www.youtube.com/watch?v=I2D-UeYyTP4" 10
        , Lesson "Renan Duarte" "Aula 12 - Instituições Executoras e Operadoras (3)" "https://www.youtube.com/watch?v=IhDgBehmKSw" 8
        , Lesson "Renan Duarte" "Aula 13 - Instituições Executoras e Operadoras (4)" "https://www.youtube.com/watch?v=GP7AzRZ0L2I" 7
        , Lesson "Renan Duarte" "Aula 14 - Instituições Executoras e Operadoras (5)" "https://www.youtube.com/watch?v=68pctyND9xI" 12
        , Lesson "Renan Duarte" "Aula 15 - Instituições Executoras e Operadoras (6)" "https://www.youtube.com/watch?v=7JbBTHmkF_M" 20
        , Lesson "Renan Duarte" "Aula 16 - Instituições Executoras e Operadoras (7)" "https://www.youtube.com/watch?v=ESuaZEMV5ls" 6
        , Lesson "Renan Duarte" "Aula 17 - Instituições Executoras e Operadoras (8)" "https://www.youtube.com/watch?v=784tRIXcpCQ" 6
        , Lesson "Renan Duarte" "Aula 18 - Instituições Executoras e Operadoras (9)" "https://www.youtube.com/watch?v=5vz5PEl11dE" 6
        , Lesson "Renan Duarte" "Aula 19 - Instituições Executoras e Operadoras (10)" "https://www.youtube.com/watch?v=gdo5XRilkKY" 6
        , Lesson "Renan Duarte" "Aula 20 - Instituições Executoras e Operadoras (11)" "https://www.youtube.com/watch?v=iXDfaU1ryWI" 6
        , Lesson "Renan Duarte" "Aula 21 - Instituições Executoras e Operadoras (12)" "https://www.youtube.com/watch?v=yyrYcg397AE" 12
        , Lesson "Renan Duarte" "Aula 22 - Instituições Executoras e Operadoras (13)" "https://www.youtube.com/watch?v=G43BztRRkBE" 10
        , Lesson "Renan Duarte" "Aula 23 - Instituições Executoras e Operadoras (14)" "https://www.youtube.com/watch?v=AbhQMle2tWo" 10
        , Lesson "Renan Duarte" "Aula 24 - Instituições Executoras e Operadoras (15)" "https://www.youtube.com/watch?v=59EgTyKjMbw" 6
        , Lesson "Renan Duarte" "Aula 25 - Instituições Executoras e Operadoras (16)" "https://www.youtube.com/watch?v=OtIMshDC6oY" 9
        , Lesson "Renan Duarte" "Aula 26 - Instituições Executoras e Operadoras (17)" "https://www.youtube.com/watch?v=pD3ZL9hnYqc" 8
        , Lesson "Renan Duarte" "Aula 27 - Mercado Financeiro e seus Desdobramentos" "https://www.youtube.com/watch?v=qSe3GVQx7pA" 10
        , Lesson "Renan Duarte" "Aula 28 - Bancos na Era Digital" "https://www.youtube.com/watch?v=Qu2COqO0Vbs" 11
        , Lesson "Renan Duarte" "Aula 29 - Internet Banking" "https://www.youtube.com/watch?v=ZzcO5bYmE2M" 8
        , Lesson "Renan Duarte" "Aula 30 - Open Finance" "https://www.youtube.com/watch?v=VpYPfR6zdMo" 16
        , Lesson "Renan Duarte" "Aula 30.1 - Real Digital (DREX)" "https://www.youtube.com/watch?v=N4MLENdSHEo" 23
        , Lesson "Renan Duarte" "Aula 31 - Novos Modelos de Negócio" "https://www.youtube.com/watch?v=PkkU-qvusw8" 11
        , Lesson "Renan Duarte" "Aula 32 - Fintechs" "https://www.youtube.com/watch?v=anEPDgfvFcM" 16
        , Lesson "Renan Duarte" "Aula 33 - Startups e Bigtechs" "https://www.youtube.com/watch?v=vRIQ2Dy-Hb4" 10
        , Lesson "Renan Duarte" "Aula 34 - Sistema de Bancos-Sombra (Shadow banking)" "https://www.youtube.com/watch?v=vwwWQj31rEQ" 11
        , Lesson "Renan Duarte" "Aula 35 - Moedas e Ativos Digitais - Blockchain, Bitcoin" "https://www.youtube.com/watch?v=_ks7BjPadzY" 25
        , Lesson "Renan Duarte" "Aula 36 - Correspondentes Bancários" "https://www.youtube.com/watch?v=j33LJ6HT_jo" 10
        , Lesson "Renan Duarte" "Aula 37 - Sistema de Pagamentos Instantâneos (PIX)" "https://www.youtube.com/watch?v=sEo_ZCBun9c" 25
        , Lesson "Renan Duarte" "Aula 38 - Transformação Digital no Sistema Financeiro" "https://www.youtube.com/watch?v=GhhDsYZljQ8" 9
        , Lesson "Renan Duarte" "Questões comentadas da aula 38 - Transformação Digital no Sistema Financeiro" "https://www.youtube.com/watch?v=CIrrRH6S_yg" 2
        , Lesson "Renan Duarte" "Aula 39 - Moeda e Funções da Moeda" "https://www.youtube.com/watch?v=QFvkHnfcQsA" 16
        , Lesson "Renan Duarte" "Questões comentadas da aula 39 - Moeda e Funções da Moeda" "https://www.youtube.com/watch?v=vkNcGwma1SI" 4
        , Lesson "Renan Duarte" "Aula 40 - Moeda e Políticas Monetária" "https://www.youtube.com/watch?v=M-9fpGnPRXQ" 29
        , Lesson "Renan Duarte" "Questões comentadas da aula 40 - Moeda e Políticas Monetária" "https://www.youtube.com/watch?v=EXoVPc-MJX8" 10
        , Lesson "Renan Duarte" "Aula 41 - Políticas Monetárias Não-Convencionais (Quantitative Easing)" "https://www.youtube.com/watch?v=YoqQUN4E4JE" 4
        , Lesson "Renan Duarte" "Aula 42 - Taxa SELIC e Operações Compromissadas" "https://www.youtube.com/watch?v=cNl_NgXpuLw" 8
        , Lesson "Renan Duarte" "Aula 43 - O Debate sobre os Depósitos Remunerados" "https://www.youtube.com/watch?v=yY7GKSullc4" 8
        , Lesson "Renan Duarte" "Aula 44 - Orçamento Público" "https://www.youtube.com/watch?v=oSEsQ4t7EJc" 23
        , Lesson "Renan Duarte" "Aula 45 - Dívida Pública" "https://www.youtube.com/watch?v=ugK4ypfK9Us" 9
        , Lesson "Renan Duarte" "Aula 46 - Títulos do Tesouro Nacional" "https://www.youtube.com/watch?v=iuU2j8SRMD8" 29
        , Lesson "Renan Duarte" "Aula 47 - Noções de Cartões de Crédito e Débito" "https://www.youtube.com/watch?v=3gLF8-tedVk" 42
        , Lesson "Renan Duarte" "Mudança no cartão de crédito que pode cair na prova" "https://www.youtube.com/watch?v=eGwpoVM_Bgc" 10
        , Lesson "Renan Duarte" "Aula 48 - Crédito Direto ao Consumidor" "https://www.youtube.com/watch?v=KyS1W5j6Dps" 11
        , Lesson "Renan Duarte" "Aula 49 - Crédito Rural" "https://www.youtube.com/watch?v=xnYbwEhKoI8" 12
        , Lesson "Renan Duarte" "Aula 50 - Poupança" "https://www.youtube.com/watch?v=3CrhhubP-7A" 19
        , Lesson "Renan Duarte" "Aula 51 - Capitalização" "https://www.youtube.com/watch?v=XjEDTiF4gKw" 18
        , Lesson "Renan Duarte" "Aula 52 - Previdência" "https://www.youtube.com/watch?v=fAbIjDDff3E" 44
        , Lesson "Renan Duarte" "Aula 53 - Consórcio" "https://www.youtube.com/watch?v=Ks6ZelUcr84" 35
        , Lesson "Renan Duarte" "Aula 54 - Investimentos" "https://www.youtube.com/watch?v=azozugekMt0" 26
        , Lesson "Renan Duarte" "Aula 55 - Investimentos (2)" "https://www.youtube.com/watch?v=HWZTpG6Ps2U" 12
        , Lesson "Renan Duarte" "Aula 56 - Investimentos (3)" "https://www.youtube.com/watch?v=00QxqRhSnGc" 20
        , Lesson "Renan Duarte" "Aula 57 - Seguros" "https://www.youtube.com/watch?v=cSyWKt0Ilfk" 30
        , Lesson "Renan Duarte" "Aula 58 - Noções de Mercado de Capitais" "https://www.youtube.com/watch?v=39_GFgm3o28" 28
        , Lesson "Renan Duarte" "Aula 59 - Noções de Mercado de Câmbio - Instituições Autorizadas e Operações" "https://www.youtube.com/watch?v=SGyb4VEFitg" 21
        , Lesson "Renan Duarte" "Aula 60 - Regimes de Taxas de Câmbio Fixas, Flutuantes e Intermediários" "https://www.youtube.com/watch?v=gtbKi4QOcfs" 37
        , Lesson "Renan Duarte" "Aula 61 - Taxas de Câmbio Nominais e Reais" "https://www.youtube.com/watch?v=eqNWa7ek5Uo" 41
        , Lesson "Renan Duarte" "Aula 62 - Impactos das Taxas de Câmbio, Diferencial de Juros, Prêmios de Risco" "https://www.youtube.com/watch?v=AELF3r9SRf0" 10
        , Lesson "Renan Duarte" "Revisão de Mercado de Câmbio" "https://www.youtube.com/watch?v=HYhcEWjMB50" 82
        , Lesson "Renan Duarte" "Aula 63 - Dinâmica do Mercado - Operações no Mercado Interbancário" "https://www.youtube.com/watch?v=Sl4z-uZyMiE" 10
        , Lesson "Renan Duarte" "Aula 64 - Operações de Tesouraria, Varejo Bancário e Recuperação de Crédito" "https://www.youtube.com/watch?v=sfwtBOij3iw" 18
        , Lesson "Renan Duarte" "Aula 65 - Curva de Juros e Taxas de Juros Nominais e Reais" "https://www.youtube.com/watch?v=SwuG7Gc9fGM" 25
        , Lesson "Renan Duarte" "Aula 66 - Garantias do Sistema Financeiro Nacional" "https://www.youtube.com/watch?v=MIsEYdIupkA" 33
        , Lesson "Renan Duarte" "Aula 67 - Autorregulação Bancária" "https://www.youtube.com/watch?v=oUT5tttQncU" 18
        , Lesson "Renan Duarte" "Aula 68 - Programas Sociais e Benefícios do Trabalhador" "https://www.youtube.com/watch?v=Tf-TwNen1lc" 20
        , Lesson "Renan Duarte" "Aula 69 - Lei Complementar nº 7/1970 (PIS)" "https://www.youtube.com/watch?v=mmh0AMLNPw8" 9
        , Lesson "Renan Duarte" "Aula 70 - Lei nº 8.036/1990 (FGTS) - Condições de Utilização/Saque" "https://www.youtube.com/watch?v=Bcy_krD9Z8g" 39
        , Lesson "Renan Duarte" "Aula 71 - Lei nº 14.601/2023 (Bolsa Família)" "https://www.youtube.com/watch?v=ifz_Jm5q_y4" 20
        , Lesson "Renan Duarte" "Aula 72 - Lei nº 7.998/1990 (Programa Seguro-Desemprego e Abono Salarial)" "https://www.youtube.com/watch?v=AptSgImtXSA" 12
        , Lesson "Renan Duarte" "Aula 73 - Abertura e Movimentação de Contas" "https://www.youtube.com/watch?v=zTT6eeOH_8c" 30
        , Lesson "Renan Duarte" "Aula 74 - Pessoa Física e Jurídica (Capacidade, Representação e Domicílio) (1)" "https://www.youtube.com/watch?v=UcxF6jiYu24" 17
        , Lesson "Renan Duarte" "Aula 75 - Pessoa Física e Jurídica (Capacidade, Representação e Domicílio) (2)" "https://www.youtube.com/watch?v=VbQEc0bvd-A" 17
        , Lesson "Renan Duarte" "Aula 76 - Sistema de Pagamentos Brasileiro" "https://www.youtube.com/watch?v=PwpvQdwxvyQ" 29
        , Lesson "Renan Duarte" "Aula 77 - Arranjos de Pagamento (SPB)" "https://www.youtube.com/watch?v=Cprwf7n5QPM" 14
        , Lesson "Renan Duarte" "Aula 78 - Saúde e Bem-Estar, Ergonomia" "https://www.youtube.com/watch?v=nWUbUbi6baU" 7
        , Lesson "Renan Duarte" "Aula 79 - Negociação, Escuta Empática" "https://www.youtube.com/watch?v=ICNMHgWSVyA" 11
        , Lesson "Renan Duarte" "Aula 80 - Noções de Estratégia Empresarial" "https://www.youtube.com/watch?v=_M3w168M240" 42
        , Lesson "Renan Duarte" "Aula 81 - Análise de Mercado" "https://www.youtube.com/watch?v=X-FO1074uxA" 16
        , Lesson "Renan Duarte" "Aula 82 - Forças Competitivas" "https://www.youtube.com/watch?v=kz-sjaHmqW8" 17
        , Lesson "Renan Duarte" "Aula 83 - Imagem Institucional, Identidade e Posicionamento" "https://www.youtube.com/watch?v=KPwv-6A1BME" 15
        , Lesson "Renan Duarte" "Aula 84 - Segmentação de Mercado" "https://www.youtube.com/watch?v=QnPGFMhemso" 10
        , Lesson "Renan Duarte" "Aula 85 - CRM" "https://www.youtube.com/watch?v=epzglkbM1xY" 18
        , Lesson "Renan Duarte" "Aula 86 - Características dos Serviços" "https://www.youtube.com/watch?v=ohh_izIFSnE" 20
        , Lesson "Renan Duarte" "Aula 87 - Gestão da Qualidade em Serviços" "https://www.youtube.com/watch?v=gW6GbAfJvkk" 19
        , Lesson "Renan Duarte" "Simulado de Conhecimentos Bancários" "https://www.youtube.com/watch?v=lVCbBNSZbac" 106
        , Lesson "Renan Duarte" "Revisão geral de Conhecimentos Bancários" "https://www.youtube.com/watch?v=QW25XpS0nRU" 155
        ]
      )
    , ( "matematica-financeira"
      , [ Lesson "TecConcursos" "01 - Conceitos iniciais (parte 1)" "https://www.youtube.com/watch?v=dfs7VJotfks" 25
        , Lesson "TecConcursos" "01 - Conceitos iniciais (parte 2)" "https://www.youtube.com/watch?v=0Jm5EgsWtw4" 22
        , Lesson "TecConcursos" "02.01 - Juros simples (parte 1)" "https://www.youtube.com/watch?v=BeQDlEqx-wQ" 17
        , Lesson "TecConcursos" "02.01 - Juros simples (parte 2)" "https://www.youtube.com/watch?v=Nror3Upwkr4" 13
        , Lesson "TecConcursos" "02.02 - Juros exatos, bancários e comerciais" "https://www.youtube.com/watch?v=DmN6SezL_4Y" 37
        , Lesson "TecConcursos" "02.03 - Taxas equivalentes e proporcionais no regime simples" "https://www.youtube.com/watch?v=k_03rWhMykA" 19
        , Lesson "TecConcursos" "02.04 - Capital médio, taxa média e prazo médio (parte 1)" "https://www.youtube.com/watch?v=ztU2vm3UcLQ" 26
        , Lesson "TecConcursos" "02.04 - Capital médio, taxa média e prazo médio (parte 2)" "https://www.youtube.com/watch?v=USDFO1jd8Gc" 27
        , Lesson "TecConcursos" "02.05 - Desconto racional simples (parte 1)" "https://www.youtube.com/watch?v=4fALI0T2JNA" 22
        , Lesson "TecConcursos" "02.05 - Desconto racional simples (parte 2)" "https://www.youtube.com/watch?v=YzpHdODJwqY" 36
        , Lesson "TecConcursos" "02.06 - Desconto comercial simples (parte 1)" "https://www.youtube.com/watch?v=2RzdqI2EXBs" 22
        , Lesson "TecConcursos" "02.06 - Desconto comercial simples (parte 2)" "https://www.youtube.com/watch?v=9w9lONtWqJw" 20
        , Lesson "TecConcursos" "02.06 - Desconto comercial simples (parte 3)" "https://www.youtube.com/watch?v=Lg_HRi0ciTY" 30
        , Lesson "TecConcursos" "02.07 - Relação entre desconto comercial simples e racional simples" "https://www.youtube.com/watch?v=V0rs92om9HQ" 18
        , Lesson "TecConcursos" "02.08 - Desconto simples e cálculo de taxa efetiva" "https://www.youtube.com/watch?v=v9oaOMDI6C8" 25
        , Lesson "TecConcursos" "03.01 - Juros compostos (parte 1)" "https://www.youtube.com/watch?v=TeXWf8JKQrI" 26
        , Lesson "TecConcursos" "03.01 - Juros compostos (parte 2)" "https://www.youtube.com/watch?v=wuxllPuuB7Y" 18
        , Lesson "TecConcursos" "03.03 - Taxas (parte 1)" "https://www.youtube.com/watch?v=cv_N4JU-xDg" 30
        , Lesson "TecConcursos" "03.03 - Taxas (parte 2)" "https://www.youtube.com/watch?v=kUXmmUtKAHo" 43
        , Lesson "TecConcursos" "03.04 - Convenção linear e convenção exponencial" "https://www.youtube.com/watch?v=CXkSa9gos5c" 24
        , Lesson "TecConcursos" "03.05 - Comparação entre juros simples e juros compostos" "https://www.youtube.com/watch?v=M8FjTDx44Qw" 29
        , Lesson "TecConcursos" "03.06 - Desconto racional composto" "https://www.youtube.com/watch?v=c7f3D48fqMw" 25
        , Lesson "TecConcursos" "03.07 - Desconto comercial composto" "https://www.youtube.com/watch?v=n6XxACZT4bw" 28
        , Lesson "TecConcursos" "03.08 - Desconto composto e cálculo da taxa efetiva" "https://www.youtube.com/watch?v=fBO677In2LQ" 35
        , Lesson "TecConcursos" "03.09 - Capitalização contínua" "https://www.youtube.com/watch?v=NhMEPrPPhLU" 44
        , Lesson "TecConcursos" "04 - Custo efetivo em transações com tarifas adicionais (parte 1)" "https://www.youtube.com/watch?v=RV5T_QB6wjQ" 23
        , Lesson "TecConcursos" "04 - Custo efetivo em transações com tarifas adicionais (parte 2)" "https://www.youtube.com/watch?v=qWczokrlEEs" 26
        , Lesson "TecConcursos" "05 - Inflação, juros reais e juros aparentes (parte 1)" "https://www.youtube.com/watch?v=0WOrR48-7xk" 18
        , Lesson "TecConcursos" "05 - Inflação, juros reais e juros aparentes (parte 2)" "https://www.youtube.com/watch?v=3Qy7gZd02mo" 32
        , Lesson "TecConcursos" "06 - Equivalência de capitais (parte 1)" "https://www.youtube.com/watch?v=CqDoXkiMq5U" 32
        , Lesson "TecConcursos" "06 - Equivalência de capitais (parte 2)" "https://www.youtube.com/watch?v=4fGDYbaG3d4" 33
        , Lesson "TecConcursos" "06 - Equivalência de capitais (parte 3)" "https://www.youtube.com/watch?v=bVG5jg4gclA" 33
        , Lesson "TecConcursos" "07.01 - Classificação das rendas" "https://www.youtube.com/watch?v=H3JhaykXPq4" 17
        , Lesson "TecConcursos" "07.02.01 - Valor atual de uma série de pagamentos (parte 1)" "https://www.youtube.com/watch?v=NZGVf6kZKhc" 43
        , Lesson "TecConcursos" "07.02.01 - Valor atual de uma série de pagamentos (parte 2)" "https://www.youtube.com/watch?v=VuvwpJu2Fgk" 26
        , Lesson "TecConcursos" "07.02.01 - Valor atual de uma série de pagamentos (parte 3)" "https://www.youtube.com/watch?v=VcLQ5_egY14" 16
        , Lesson "TecConcursos" "07.02.02 - Valor futuro de uma série de pagamentos (parte 1)" "https://www.youtube.com/watch?v=DgWeb5XOSs8" 28
        , Lesson "TecConcursos" "07.02.02 - Valor futuro de uma série de pagamentos (parte 2)" "https://www.youtube.com/watch?v=DqvCL8ib-yo" 19
        , Lesson "TecConcursos" "07.02.03 - Renda uniforme no regime simples" "https://www.youtube.com/watch?v=y0J5Nk9tNtU" 29
        , Lesson "TecConcursos" "07.02.04 - Rearranjo do fluxo de caixa" "https://www.youtube.com/watch?v=5O4JusdorVM" 43
        , Lesson "TecConcursos" "07.02.05 - Títulos com cupons periódicos - Bonds (parte 1)" "https://www.youtube.com/watch?v=YXXzoFUhb4c" 32
        , Lesson "TecConcursos" "07.02.05 - Títulos com cupons periódicos - Bonds (parte 2)" "https://www.youtube.com/watch?v=ACwTKgLbaNg" 35
        , Lesson "TecConcursos" "07.03 - Rendas perpétuas" "https://www.youtube.com/watch?v=HaRPX0L47mk" 26
        , Lesson "TecConcursos" "08.01 - Sistema de amortização constante - SAC (parte 1)" "https://www.youtube.com/watch?v=4AnOQXF7FDQ" 32
        , Lesson "TecConcursos" "08.01 - Sistema de amortização constante - SAC (parte 2)" "https://www.youtube.com/watch?v=y9lqu_XzIbk" 18
        , Lesson "TecConcursos" "08.02 - Sistema de amortização francês - Price (parte 1)" "https://www.youtube.com/watch?v=jpFTK78qc7Q" 31
        , Lesson "TecConcursos" "08.02 - Sistema de amortização francês - Price (parte 2)" "https://www.youtube.com/watch?v=QDob2t3_P6U" 19
        , Lesson "TecConcursos" "08.02 - Sistema de amortização francês - Price (parte 3)" "https://www.youtube.com/watch?v=0zzieEbXVsM" 28
        , Lesson "TecConcursos" "08.03 - Sistema de amortização americano (parte 1)" "https://www.youtube.com/watch?v=ZmQVcELmjzc" 33
        , Lesson "TecConcursos" "08.03 - Sistema de amortização americano (parte 2)" "https://www.youtube.com/watch?v=ORYZkhk4_mM" 40
        , Lesson "TecConcursos" "08.05 - Sistemas mistos de amortização (parte 1)" "https://www.youtube.com/watch?v=PmO4Wc-XZs0" 26
        , Lesson "TecConcursos" "08.05 - Sistemas mistos de amortização (parte 2)" "https://www.youtube.com/watch?v=U18xJCnEFWM" 40
        , Lesson "TecConcursos" "09.01 - Valor presente líquido - VPL (parte 1)" "https://www.youtube.com/watch?v=U8vMwKyPIFI" 36
        , Lesson "TecConcursos" "09.01 - Valor presente líquido - VPL (parte 2)" "https://www.youtube.com/watch?v=YGpK2JxaBSw" 44
        , Lesson "TecConcursos" "09.02 - Taxa interna de retorno (TIR) (parte 1)" "https://www.youtube.com/watch?v=ZvtE31LnYs8" 33
        , Lesson "TecConcursos" "09.02 - Taxa interna de retorno (TIR) (parte 2)" "https://www.youtube.com/watch?v=6xPdWc0ogjU" 40
        , Lesson "TecConcursos" "09.02 - Taxa interna de retorno (TIR) (parte 3)" "https://www.youtube.com/watch?v=tI3UXysOLt0" 24
        , Lesson "TecConcursos" "09.02 - Taxa interna de retorno (parte 4)" "https://www.youtube.com/watch?v=Fsyc3GfecA8" 31
        , Lesson "TecConcursos" "09.02 - Taxa interna de retorno (parte 5)" "https://www.youtube.com/watch?v=aGBr6sl0UwQ" 42
        , Lesson "TecConcursos" "09.03 - Payback e payback descontado (parte 1)" "https://www.youtube.com/watch?v=oMGoAj1BZLc" 22
        , Lesson "TecConcursos" "09.03 - Payback e payback descontado (parte 2)" "https://www.youtube.com/watch?v=si9OfKel_go" 38
        ]
      )
    , ( "vendas-negociacao"
      , [ Lesson "Renan Duarte" "Aula 01 - Noções de Estratégia Empresarial" "https://www.youtube.com/watch?v=ltbohFmjdOE" 51
        , Lesson "Renan Duarte" "Aula 02 - Análise de Mercado" "https://www.youtube.com/watch?v=g9OILTQVEho" 16
        , Lesson "Renan Duarte" "Aula 03 - Forças Competitivas" "https://www.youtube.com/watch?v=gPXjMqCZi-s" 17
        , Lesson "Renan Duarte" "Aula 04 - Imagem Institucional, Identidade e Posicionamento" "https://www.youtube.com/watch?v=911elC57MYs" 15
        , Lesson "Renan Duarte" "Aula 05 - Segmentação de Mercado" "https://www.youtube.com/watch?v=kuWbq0NIRC4" 10
        , Lesson "Renan Duarte" "Aula 06 - CRM" "https://www.youtube.com/watch?v=40dC0ijBecQ" 18
        , Lesson "Renan Duarte" "Aula 07 - Características dos Serviços" "https://www.youtube.com/watch?v=lZBY945LlYU" 20
        , Lesson "Renan Duarte" "Aula 08 - Gestão da Qualidade em Serviços" "https://www.youtube.com/watch?v=1ErP9g5SQG0" 19
        , Lesson "Renan Duarte" "Aula 09 - Ações para Aumentar o Valor Percebido pelo Cliente" "https://www.youtube.com/watch?v=6qHt0y0iNgY" 13
        , Lesson "Renan Duarte" "Aula 10 - Gestão da Experiência do Cliente" "https://www.youtube.com/watch?v=Lebx9boMRdM" 20
        , Lesson "Renan Duarte" "Aula 11 - Técnicas de Vendas - da Pré-Abordagem ao Pós-Vendas" "https://www.youtube.com/watch?v=UDoBAvk06Gw" 19
        , Lesson "Renan Duarte" "Aula 12 - Noções de Marketing Digital" "https://www.youtube.com/watch?v=GWtWf4NvSMA" 20
        , Lesson "Renan Duarte" "Aula 13 - Ética e Conduta Profissional em Vendas" "https://www.youtube.com/watch?v=dEvEXr9xKZ8" 10
        , Lesson "Renan Duarte" "Aula 14 - Clientecentrismo" "https://www.youtube.com/watch?v=0L-tPjLu0PY" 17
        , Lesson "Renan Duarte" "Aula 15 - Padrões de Qualidade no Atendimento aos Clientes" "https://www.youtube.com/watch?v=hUhUtWfe6nY" 14
        , Lesson "Renan Duarte" "Aula 16 - Atendimento Qualificado por Canais Remotos" "https://www.youtube.com/watch?v=LveSWaT-hek" 9
        , Lesson "Renan Duarte" "Aula 17 - Comportamento do Consumidor e sua Relação com Vendas e Negociação" "https://www.youtube.com/watch?v=eeoduWwlq9Q" 12
        , Lesson "Renan Duarte" "Aula 18 - Resolução CMN 4.949/21 (Política de Relacionamento)" "https://www.youtube.com/watch?v=5WuyjGojcaE" 21
        , Lesson "Renan Duarte" "Aula 19 - Resolução CMN nº 4.860 (Ouvidoria)" "https://www.youtube.com/watch?v=0kjnkngTiPM" 23
        , Lesson "Renan Duarte" "Aula 20 - Lei Brasileira de Inclusão da Pessoa com Deficiência (1)" "https://www.youtube.com/watch?v=W7ZQRkkYQP8" 32
        , Lesson "Renan Duarte" "Aula 21 - Lei Brasileira de Inclusão da Pessoa com Deficiência (2)" "https://www.youtube.com/watch?v=qUkx0snetpI" 21
        , Lesson "Renan Duarte" "Aula 22 - Código de Proteção e Defesa do Consumidor (CDC)" "https://www.youtube.com/watch?v=Ife26c20_q0" 52
        , Lesson "Renan Duarte" "Aula 23 - Código de Proteção e Defesa do Consumidor (CDC) (2)" "https://www.youtube.com/watch?v=uJU8OCuOFLw" 19
        , Lesson "Renan Duarte" "Aula 24 - Código de Proteção e Defesa do Consumidor (CDC) (3)" "https://www.youtube.com/watch?v=bA4tMq-jAbI" 40
        , Lesson "Renan Duarte" "Aula 25 - Autorregulação Bancária - SARB nº 27/2023" "https://www.youtube.com/watch?v=SnQEwH8Kymo" 21
        , Lesson "Renan Duarte" "Aula 26 - Autorregulação Bancária - SARB nº 27/2023 (2)" "https://www.youtube.com/watch?v=eJPojxROTmw" 32
        , Lesson "Renan Duarte" "Aula 27 - Estatuto do Idoso (Lei 10.741 de 2003)" "https://www.youtube.com/watch?v=Tqwx0YTstbk" 24
        , Lesson "Renan Duarte" "Aula 28 - Lei 10.048/2000" "https://www.youtube.com/watch?v=8HUASDyNyQE" 11
        , Lesson "Renan Duarte" "Aula 29 - Lei n° 12.764/2012 - Atendimento ao Autista" "https://www.youtube.com/watch?v=Pzr51oQeEWc" 17
        , Lesson "Renan Duarte" "Aula 30 - Decreto nº 8.727 de 2016" "https://www.youtube.com/watch?v=Xtb6Q9QQAeM" 7
        , Lesson "Renan Duarte" "Aula 31 - Decreto nº 5.296 de 2004" "https://www.youtube.com/watch?v=tMF8V5jQLkw" 14
        , Lesson "Renan Duarte" "Aula 32 - Decreto nº 5.904 de 2006" "https://www.youtube.com/watch?v=svea37-qL3w" 14
        , Lesson "Renan Duarte" "Simulado de Atendimento Bancário" "https://www.youtube.com/watch?v=EN6IWxA8yj0" 75
        , Lesson "Renan Duarte" "Revisão geral de Atendimento Bancário" "https://www.youtube.com/watch?v=zDdbs5YgeVI" 110
        ]
      )
    , ( "direito-previdenciario"
      , [ Lesson "Prof. Eduardo Tanaka" "Aula 01 - Seguridade Social Conceito e Organização" "https://www.youtube.com/watch?v=F9Pnxmoqv2I" 24
        , Lesson "Prof. Eduardo Tanaka" "Aula 02 - Seguridade Social Princípios Constitucionais Gerais" "https://www.youtube.com/watch?v=OOHvRPMazyA" 13
        , Lesson "Prof. Eduardo Tanaka" "Aula 03 - Seguridade Social Princípios Constitucionais Art 194, I a V, CF" "https://www.youtube.com/watch?v=K2tthLEYP-Y" 32
        , Lesson "Prof. Eduardo Tanaka" "Aula 04 - Seguridade Social Princípios Art 194, VI, CF" "https://www.youtube.com/watch?v=iuXIi6xfY80" 8
        , Lesson "Prof. Eduardo Tanaka" "Aula 05 - Seguridade Social Princípios Art 194, VII, CF" "https://www.youtube.com/watch?v=QiSszMFjgYQ" 12
        , Lesson "Prof. Eduardo Tanaka" "Aula 06 - Seguridade Social Princípios Art 195, §5º, CF" "https://www.youtube.com/watch?v=Z_y8YtsGsMA" 9
        , Lesson "Prof. Eduardo Tanaka" "Aula 07 - Seguridade Social Princípios Art 195, §3º e 6º, CF" "https://www.youtube.com/watch?v=eGIxIPs9N7U" 12
        , Lesson "Prof. Eduardo Tanaka" "Aula 08 - Seguridade Social Princípios Art 195, caput, CF" "https://www.youtube.com/watch?v=Mxh0VisF1v0" 15
        , Lesson "Prof. Eduardo Tanaka" "Aula 09 - Seguridade Social Princípios Art 195, I a IV, CF" "https://www.youtube.com/watch?v=hOslQIIfRp0" 16
        , Lesson "Prof. Eduardo Tanaka" "Aula 10 - Seguridade Social Princípios Art 195, § 1, 2, 4 e 7, CF" "https://www.youtube.com/watch?v=0SaoBYQotew" 22
        , Lesson "Prof. Eduardo Tanaka" "Aula 11 - Seguridade Social Princípios - Art 195, § 8º, CF" "https://www.youtube.com/watch?v=b5Nu7SBG4-A" 10
        , Lesson "Prof. Eduardo Tanaka" "Aula 12 - Seguridade Social Princípios - Art 195, § 9º e 10, CF" "https://www.youtube.com/watch?v=It_CE-PTSFg" 7
        , Lesson "Prof. Eduardo Tanaka" "Aula 13 - Seguridade Social Princípios - Art 195, § 11, CF" "https://www.youtube.com/watch?v=6w0_Tkcn52g" 7
        , Lesson "Prof. Eduardo Tanaka" "Aula 14 - Seguridade Social Princípios - Art 195, § 12 e 14, CF" "https://www.youtube.com/watch?v=FmI2FX1WzTU" 9
        , Lesson "Prof. Eduardo Tanaka" "Aula 15 - Regime Geral de Previdência Social - RGPS" "https://www.youtube.com/watch?v=QnpE7I07ODE" 21
        , Lesson "Prof. Eduardo Tanaka" "Aula 16 - Tipos de Segurados do RGPS" "https://www.youtube.com/watch?v=xzZtgoroPYM" 17
        , Lesson "Prof. Eduardo Tanaka" "Aula 16A - Atualização dos Segurados Obrigatórios - Empregados" "https://www.youtube.com/watch?v=n_8drcFi1dE" 6
        , Lesson "Prof. Eduardo Tanaka" "Aula 17 - Tipos de Segurados do RGPS - Empregados II" "https://www.youtube.com/watch?v=a9C60MpkZVE" 11
        , Lesson "Prof. Eduardo Tanaka" "Aula 18 - Tipos de Segurados do RGPS - Empregados III" "https://www.youtube.com/watch?v=Ykt8AQqm5g4" 20
        , Lesson "Prof. Eduardo Tanaka" "Aula 19 - Tipos de Segurados do RGPS - Empregados IV" "https://www.youtube.com/watch?v=JzRkFpwCSYE" 18
        , Lesson "Prof. Eduardo Tanaka" "Aula 20 - Tipos de Segurados do RGPS - Empregados V" "https://www.youtube.com/watch?v=85hScTrz_us" 14
        , Lesson "Prof. Eduardo Tanaka" "Aula 21 - Tipos de Segurados do RGPS - Empregados Domésticos" "https://www.youtube.com/watch?v=sTIjMSMMOAg" 19
        , Lesson "Prof. Eduardo Tanaka" "Aula 21A - Atualização dos Empregados Domésticos" "https://www.youtube.com/watch?v=N_ws06xzP-U" 3
        , Lesson "Prof. Eduardo Tanaka" "Aula 22 - Tipos de Segurados do RGPS - Trabalhadores Avulsos" "https://www.youtube.com/watch?v=8Df7W3essNI" 16
        , Lesson "Prof. Eduardo Tanaka" "Aula 23 - Segurados Especiais parte 1 - Tipos Segurados RGPS" "https://www.youtube.com/watch?v=W8CbYMNxcMo" 21
        , Lesson "Prof. Eduardo Tanaka" "Aula 24 - Segurados Especiais parte 2 - Tipos Segurados RGPS" "https://www.youtube.com/watch?v=bi77CW538Ng" 23
        , Lesson "Prof. Eduardo Tanaka" "Aula 25 - Segurados Especiais parte 3 - Tipos Segurados RGPS" "https://www.youtube.com/watch?v=KBoXTIWH5Dw" 18
        , Lesson "Prof. Eduardo Tanaka" "Aula 26 - Contribuinte Individual parte 1 - Tipos Segurados RGPS" "https://www.youtube.com/watch?v=aGqeMgvRU6w" 14
        , Lesson "Prof. Eduardo Tanaka" "Aula 27 - Contribuinte Individual parte 2 - Tipos Segurados RGPS" "https://www.youtube.com/watch?v=lwbCEI3384M" 22
        , Lesson "Prof. Eduardo Tanaka" "Aula 28 - Contribuinte Individual parte 3 - Tipos Segurados RGPS" "https://www.youtube.com/watch?v=-N-XO_O-qpM" 13
        , Lesson "Prof. Eduardo Tanaka" "Aula 29 - Contribuinte Individual parte 4 - Tipos Segurados RGPS" "https://www.youtube.com/watch?v=Xf6tnxUxZWI" 15
        , Lesson "Prof. Eduardo Tanaka" "Aula 30 - Segurados Facultativos - Tipos Segurados RGPS" "https://www.youtube.com/watch?v=G0ausbNiQ3Y" 18
        , Lesson "Prof. Eduardo Tanaka" "Aula 31 - Filiação e Inscrição" "https://www.youtube.com/watch?v=iUTK-E8dkRc" 11
        , Lesson "Prof. Eduardo Tanaka" "Aula 32 - Inscrição parte 2 - RGPS" "https://www.youtube.com/watch?v=_WcVfML9uLw" 12
        , Lesson "Prof. Eduardo Tanaka" "Aula 33 - Empresa e Empregador Doméstico" "https://www.youtube.com/watch?v=-gyraA0sMrQ" 12
        , Lesson "Prof. Eduardo Tanaka" "Aula 34 - Matrícula da Empresa" "https://www.youtube.com/watch?v=wyocQyN0ksc" 5
        , Lesson "Prof. Eduardo Tanaka" "Aula 35 - Regimes de Financiamento" "https://www.youtube.com/watch?v=Gq_BpdGqQqI" 10
        , Lesson "Prof. Eduardo Tanaka" "Aula 36 - Contribuições Sociais da União" "https://www.youtube.com/watch?v=5rG-dJ80iek" 10
        , Lesson "Prof. Eduardo Tanaka" "Aula 37 - Receitas das Contribuições Sociais" "https://www.youtube.com/watch?v=ha8pqNIQSuM" 13
        , Lesson "Prof. Eduardo Tanaka" "Aula 38 - Receitas dos Segurados do RGPS - Empregados" "https://www.youtube.com/watch?v=x9Zjc50YJNo" 9
        , Lesson "Prof. Eduardo Tanaka" "Aula 39 - Receitas dos Segurados Empregados - parte 1" "https://www.youtube.com/watch?v=KBwYyUzZEI4" 24
        , Lesson "Prof. Eduardo Tanaka" "Aula 40 - Receitas dos Segurados Empregados - parte 2" "https://www.youtube.com/watch?v=a4PHXtjsbTg" 23
        , Lesson "Prof. Eduardo Tanaka" "Aula 41 - Receitas dos Segurados - múltiplos vínculos" "https://www.youtube.com/watch?v=mVr2zkpSaBo" 13
        , Lesson "Prof. Eduardo Tanaka" "Aula 42 - Receitas dos Segurados FACULTATIVOS - parte 1" "https://www.youtube.com/watch?v=bHFcDNQIj7I" 14
        , Lesson "Prof. Eduardo Tanaka" "Aula 43 - Receitas dos Contribuintes Individuais" "https://www.youtube.com/watch?v=dWKnZGnG3TQ" 21
        , Lesson "Prof. Eduardo Tanaka" "Aula 44 - Receita Contribuintes Individuais - parte 2" "https://www.youtube.com/watch?v=eaIBUakyc-w" 19
        , Lesson "Prof. Eduardo Tanaka" "Aula 45 - Receita Contribuintes Individuais - parte 3" "https://www.youtube.com/watch?v=ClG3TcWGCck" 20
        , Lesson "Prof. Eduardo Tanaka" "Aula 46 - Receita dos Facultativos" "https://www.youtube.com/watch?v=eql-_TWydS4" 15
        , Lesson "Prof. Eduardo Tanaka" "Aula 47 - Contribuições dos Segurados Especiais" "https://www.youtube.com/watch?v=6hG-ux5mje4" 19
        , Lesson "Prof. Eduardo Tanaka" "Aula 48 - Contribuições dos Segurados Especiais - Parte 2" "https://www.youtube.com/watch?v=SbfT2HhVcEI" 15
        , Lesson "Prof. Eduardo Tanaka" "Aula 49 - Contribuições dos Segurados Especiais - Parte 3" "https://www.youtube.com/watch?v=0qGRO0ayo-s" 19
        , Lesson "Prof. Eduardo Tanaka" "Aula 50 - Complementação e Agrupamento de Contribuições" "https://www.youtube.com/watch?v=qutlM5LuBNY" 14
        , Lesson "Prof. Eduardo Tanaka" "Aula 51 - Contribuição do Empregador Doméstico" "https://www.youtube.com/watch?v=J8NSbhosjII" 13
        , Lesson "Prof. Eduardo Tanaka" "Aula 52 - Contribuição da Empresa - Parte 1" "https://www.youtube.com/watch?v=_T0zNOKlIZ0" 12
        , Lesson "Prof. Eduardo Tanaka" "Aula 53 - Receita da Empresa sobre Contribuinte Individual" "https://www.youtube.com/watch?v=ucjdiUK_wWo" 13
        , Lesson "Prof. Eduardo Tanaka" "Aula 54 - Cooperativa de Trabalho" "https://www.youtube.com/watch?v=ft8aqlQuhRI" 11
        , Lesson "Prof. Eduardo Tanaka" "Aula 55 - Contribuição da empresa - GILRAT" "https://www.youtube.com/watch?v=kMlbp2eFD0A" 22
        , Lesson "Prof. Eduardo Tanaka" "Aula 56 - Contribuição da empresa - FAP" "https://www.youtube.com/watch?v=6u23m3dKOv8" 11
        , Lesson "Prof. Eduardo Tanaka" "Aula 57 - Contribuição Substitutiva Futebol Profissional" "https://www.youtube.com/watch?v=0dYAbGBwpZA" 26
        , Lesson "Prof. Eduardo Tanaka" "Aula 58 - Contribuição Substitutiva Produtor Rural Pessoa Física" "https://www.youtube.com/watch?v=PEZ-JCug91g" 21
        , Lesson "Prof. Eduardo Tanaka" "Aula 59A - Desoneração da Folha de Pagamento" "https://www.youtube.com/watch?v=aQhcSc-sUEk" 5
        , Lesson "Prof. Eduardo Tanaka" "Aula 60 - Concursos de Prognósticos" "https://www.youtube.com/watch?v=7b0bApRMibo" 9
        , Lesson "Prof. Eduardo Tanaka" "Aula 61 - Outras Receitas da Seguridade Social" "https://www.youtube.com/watch?v=A90K_AKK7sM" 12
        , Lesson "Prof. Eduardo Tanaka" "Aula 62 - Salário de Contribuição - Introdução" "https://www.youtube.com/watch?v=TumXbnUQg2Y" 25
        , Lesson "Prof. Eduardo Tanaka" "Aula 63 - Salário de Contribuição - Parcelas Integrantes" "https://www.youtube.com/watch?v=8-ZPBXRkONY" 10
        , Lesson "Prof. Eduardo Tanaka" "Aula 64 - Salário de Contribuição - Parcelas Não Integrantes - parte I" "https://www.youtube.com/watch?v=AUVKpO-CgRA" 13
        , Lesson "Prof. Eduardo Tanaka" "Aula 65 - Salário de Contribuição - Parcelas Não Integrantes - parte 2" "https://www.youtube.com/watch?v=1DNRJ-G8jhw" 18
        , Lesson "Prof. Eduardo Tanaka" "Aula 66 - Salário de Contribuição - Parcelas Não Integrantes - parte 3" "https://www.youtube.com/watch?v=w5sPd3b1dzA" 17
        , Lesson "Prof. Eduardo Tanaka" "Aula 67 - Salário de Contribuição - Parcelas Não Integrantes - parte 4" "https://www.youtube.com/watch?v=bafm3iV_A_4" 12
        , Lesson "Prof. Eduardo Tanaka" "Aula 68 - Salário de Contribuição - Parcelas Não Integrantes - parte 5" "https://www.youtube.com/watch?v=whd6N-Ke3V4" 11
        , Lesson "Prof. Eduardo Tanaka" "Aula 69 - Proporcionalidade" "https://www.youtube.com/watch?v=Z7B67_QWWuc" 6
        , Lesson "Prof. Eduardo Tanaka" "Aula 70 - Reajustamento do Salário de Contribuição" "https://www.youtube.com/watch?v=LW5X69HWs0I" 8
        , Lesson "Prof. Eduardo Tanaka" "Aula 71 - Arrecadação e Recolhimento - Parte 1" "https://www.youtube.com/watch?v=Q8yxKiU2bKo" 10
        , Lesson "Prof. Eduardo Tanaka" "Aula 72 - Arrecadação e Recolhimento - Parte 2" "https://www.youtube.com/watch?v=hl0FgYPqDtk" 19
        , Lesson "Prof. Eduardo Tanaka" "Aula 73 - Recolhimento Fora de Prazo" "https://www.youtube.com/watch?v=oGC-eqQRJm4" 14
        , Lesson "Prof. Eduardo Tanaka" "Aula 74 - Recolhimento Fora de Prazo - Parte 2" "https://www.youtube.com/watch?v=0abdcAdweOk" 12
        , Lesson "Prof. Eduardo Tanaka" "Aula 75 - Obrigações Acessórias - Folha de Pagamento" "https://www.youtube.com/watch?v=iX_erZR-rps" 15
        , Lesson "Prof. Eduardo Tanaka" "Aula 76 - Obrigações Acessórias - GFIP e GPS" "https://www.youtube.com/watch?v=wIl8Rncsgik" 10
        , Lesson "Prof. Eduardo Tanaka" "Aula 77 - Obrigações Acessórias - eSocial, EFD-Reinf e DCTFWeb" "https://www.youtube.com/watch?v=H65bYG7Bq_w" 14
        , Lesson "Prof. Eduardo Tanaka" "Aula 78 - Demais Obrigações Acessórias - Parte 1" "https://www.youtube.com/watch?v=IWEMy4tWAPM" 13
        , Lesson "Prof. Eduardo Tanaka" "Aula 79 - Demais Obrigações Acessórias - Parte 2" "https://www.youtube.com/watch?v=1uoEMYVDs6w" 22
        , Lesson "Prof. Eduardo Tanaka" "Aula 80 - Exame da Contabilidade - Parte 1" "https://www.youtube.com/watch?v=g51Uy2_lf_8" 10
        , Lesson "Prof. Eduardo Tanaka" "Aula 81 - Exame da Contabilidade - Parte 2" "https://www.youtube.com/watch?v=EtN_UnzPRcQ" 9
        , Lesson "Prof. Eduardo Tanaka" "Aula 82 - Retenção de 11% sobre Nota Fiscal - Parte 1" "https://www.youtube.com/watch?v=ZhleOC33dvM" 31
        , Lesson "Prof. Eduardo Tanaka" "Aula 83 - Retenção de 11% sobre Nota Fiscal - Parte 2" "https://www.youtube.com/watch?v=d7lCXapGMec" 12
        , Lesson "Prof. Eduardo Tanaka" "Aula 84 - Solidariedade - Parte 1" "https://www.youtube.com/watch?v=K_LuTn2XMQQ" 22
        , Lesson "Prof. Eduardo Tanaka" "Aula 85 - Solidariedade - Parte 2" "https://www.youtube.com/watch?v=Dn3Pwz3dpr4" 11
        , Lesson "Prof. Eduardo Tanaka" "Aula 86 - Solidariedade - Parte 3" "https://www.youtube.com/watch?v=DZn--ItsxeA" 10
        , Lesson "Prof. Eduardo Tanaka" "Aula 87 - Decadência e Prescrição no Custeio" "https://www.youtube.com/watch?v=Om-btVRr-bc" 16
        , Lesson "Prof. Eduardo Tanaka" "Aula 88 - Decadência e Prescrição nos Benefícios" "https://www.youtube.com/watch?v=-xee0sR--Rw" 12
        , Lesson "Prof. Eduardo Tanaka" "Aula 89 - Crime de Apropriação Indébita Previdenciária" "https://www.youtube.com/watch?v=mrvalkpxlAs" 19
        , Lesson "Prof. Eduardo Tanaka" "Aula 90 - Crime - Sonegação de Contribuição Previdenciária" "https://www.youtube.com/watch?v=0Tkq1nMKbN0" 20
        , Lesson "Prof. Eduardo Tanaka" "Aula 91 - Princípios da Previdência Social" "https://www.youtube.com/watch?v=GoznJh_-Ym0" 11
        , Lesson "Prof. Eduardo Tanaka" "Aula 92 - Previdência Social na Constituição Federal" "https://www.youtube.com/watch?v=zD9cBmdynZ0" 16
        , Lesson "Prof. Eduardo Tanaka" "Aula 93 - Previdência Social na Constituição Federal" "https://www.youtube.com/watch?v=lL4DrRrk3RQ" 14
        , Lesson "Prof. Eduardo Tanaka" "Aula 94 - Previdência Social na Constituição Federal - Parte 3" "https://www.youtube.com/watch?v=Bo_5LzRbdMg" 9
        , Lesson "Prof. Eduardo Tanaka" "Aula 95 - Previdência Social na Constituição Federal - Parte 4" "https://www.youtube.com/watch?v=d9RJfczYiis" 10
        , Lesson "Prof. Eduardo Tanaka" "Aula 96 - Plano de Benefícios da Previdência Social - Espécies de Prestações - Parte I" "https://www.youtube.com/watch?v=Z3oNkuRTaIg" 11
        , Lesson "Prof. Eduardo Tanaka" "Aula 97 - Plano de Benefícios da Previdência Social - Espécies de Prestações - Parte 2" "https://www.youtube.com/watch?v=ch2fB5OQuZI" 13
        , Lesson "Prof. Eduardo Tanaka" "Aula 98 - Beneficiários - Dependentes" "https://www.youtube.com/watch?v=OkHHHyWuKGY" 8
        , Lesson "Prof. Eduardo Tanaka" "Aula 99 - Beneficiários - Dependentes - Classificação" "https://www.youtube.com/watch?v=6be7x9NDAZI" 22
        , Lesson "Prof. Eduardo Tanaka" "Aula 100 - Dependentes - Regras" "https://www.youtube.com/watch?v=mVrSL7kwbSo" 16
        , Lesson "Prof. Eduardo Tanaka" "Aula 101 - Comprovação dos Dependentes" "https://www.youtube.com/watch?v=CAHilV1bR1c" 18
        , Lesson "Prof. Eduardo Tanaka" "Aula 102 - Dependente - Cônjuge ou Companheiro Separado" "https://www.youtube.com/watch?v=E6sG3iWwPE0" 17
        , Lesson "Prof. Eduardo Tanaka" "Aula 103 - Perda da Qualidade de Dependente - Beneficiários" "https://www.youtube.com/watch?v=ti4B9hS_V4E" 7
        , Lesson "Prof. Eduardo Tanaka" "Aula 104 - Perda da Qualidade de Dependente - Cônjuge/Companheiro" "https://www.youtube.com/watch?v=gDbnvpptRhU" 11
        , Lesson "Prof. Eduardo Tanaka" "Aula 105 - Perda da Qualidade de Dependente - Cônjuge/Companheiro - Parte 2" "https://www.youtube.com/watch?v=ypwmCfedAqQ" 11
        , Lesson "Prof. Eduardo Tanaka" "Aula 106 - Ação de Reconhecimento de Dependente" "https://www.youtube.com/watch?v=9r-jF4xPANg" 13
        , Lesson "Prof. Eduardo Tanaka" "Aula 107 - Manutenção de Qualidade de Segurado" "https://www.youtube.com/watch?v=KrYYd73dfNs" 13
        , Lesson "Prof. Eduardo Tanaka" "Aula 108 - Manutenção de Qualidade de Segurado - Parte 2" "https://www.youtube.com/watch?v=MBw4E-BotCc" 9
        , Lesson "Prof. Eduardo Tanaka" "Aula 109 - Perda da Qualidade de Segurado" "https://www.youtube.com/watch?v=iMuBzkewy58" 9
        , Lesson "Prof. Eduardo Tanaka" "Aula 110 - Período de Carência" "https://www.youtube.com/watch?v=big2YY1xh3Y" 18
        , Lesson "Prof. Eduardo Tanaka" "Aula 111 - Período de Carência - Contagem" "https://www.youtube.com/watch?v=zzgOeBfWKVs" 8
        , Lesson "Prof. Eduardo Tanaka" "Aula 112 - Carência - Regra da Metade" "https://www.youtube.com/watch?v=jwrtlGOWoag" 9
        , Lesson "Prof. Eduardo Tanaka" "Aula 113 - Salário de Benefício" "https://www.youtube.com/watch?v=2Tr_UvLBtkQ" 13
        , Lesson "Prof. Eduardo Tanaka" "Aula 114 - Salário de Benefício do Segurado Especial" "https://www.youtube.com/watch?v=7asZWLN26sY" 15
        , Lesson "Prof. Eduardo Tanaka" "Aula 115 - Salário de Benefício - Regras Específicas" "https://www.youtube.com/watch?v=yNYodqSLhU4" 17
        , Lesson "Prof. Eduardo Tanaka" "Aula 116 - Salário de Benefício - Regras Específicas - Parte 2" "https://www.youtube.com/watch?v=zFWi7rTyXMU" 11
        , Lesson "Prof. Eduardo Tanaka" "Aula 117 - Renda Mensal de Benefício - Introdução" "https://www.youtube.com/watch?v=u9CqtOFLH5g" 18
        , Lesson "Prof. Eduardo Tanaka" "Aula 118 - Renda Mensal do Benefício - Percentuais - Parte 1" "https://www.youtube.com/watch?v=rQLqtOdOq5Q" 13
        , Lesson "Prof. Eduardo Tanaka" "Aula 119 - Renda Mensal do Benefício - Percentuais - Parte 2" "https://www.youtube.com/watch?v=bZ13ehVsVF4" 18
        , Lesson "Prof. Eduardo Tanaka" "Aula 120 - Reajustamento do Valor dos Benefícios" "https://www.youtube.com/watch?v=fi9BGl11r08" 4
        , Lesson "Prof. Eduardo Tanaka" "Aula 121 - Aposentadoria por Incapacidade Permanente - Parte 1" "https://www.youtube.com/watch?v=_x3KrTgoQZo" 15
        , Lesson "Prof. Eduardo Tanaka" "Aula 122 - Aposentadoria por Incapacidade Permanente - Parte 2" "https://www.youtube.com/watch?v=iFVn6YM_9Zk" 15
        , Lesson "Prof. Eduardo Tanaka" "Aula 123 - Aposentadoria por Incapacidade Permanente - Parte 3" "https://www.youtube.com/watch?v=yrrsxnj24TQ" 17
        , Lesson "Prof. Eduardo Tanaka" "Aula 124 - Aposentadoria por Incapacidade Permanente - Parte 4" "https://www.youtube.com/watch?v=XRbK9YM6tAM" 18
        , Lesson "Prof. Eduardo Tanaka" "Aula 125 - Aposentadoria Programada - Parte 1" "https://www.youtube.com/watch?v=ElVii0xP2yc" 22
        , Lesson "Prof. Eduardo Tanaka" "Aula 126 - Aposentadoria Programada - Parte 2" "https://www.youtube.com/watch?v=Hu4b_0OavBc" 19
        , Lesson "Prof. Eduardo Tanaka" "Aula 127 - Aposentadoria Programada - Parte 3" "https://www.youtube.com/watch?v=fc0BYLK1yfo" 22
        , Lesson "Prof. Eduardo Tanaka" "Aula 128 - Aposentadoria Programada - Parte 4 - Prova de Tempo de Contribuição" "https://www.youtube.com/watch?v=osi_cnNP7Xc" 20
        , Lesson "Prof. Eduardo Tanaka" "Aula 129 - Aposentadoria Programada - Parte 5 - Justificação Administrativa" "https://www.youtube.com/watch?v=Un3BG8EGcuk" 15
        , Lesson "Prof. Eduardo Tanaka" "Aula 130 - Aposentadoria Programada - Parte 6 - Contagem Reciproca do Tempo Contribuição" "https://www.youtube.com/watch?v=ZHG4fZqsciU" 16
        , Lesson "Prof. Eduardo Tanaka" "Aula 131 - Aposentadoria Programada - Parte 7 - Aposentadoria Compulsória" "https://www.youtube.com/watch?v=R6yo4tDQkDk" 8
        , Lesson "Prof. Eduardo Tanaka" "Aula 132 - Regras de Transição das Aposentadorias. Segurados com Direito Adquirido - Parte 1" "https://www.youtube.com/watch?v=IFVRBkxnhLM" 19
        , Lesson "Prof. Eduardo Tanaka" "Aula 133 - Regras de Transição das Aposentadorias. Segurados com Direito Adquirido - Parte 2" "https://www.youtube.com/watch?v=Vq2z7eXAKJ4" 13
        , Lesson "Prof. Eduardo Tanaka" "Aula 134 - Aposentadoria por Tempo de Contribuição - Sistema de Pontos - Regras de Transição" "https://www.youtube.com/watch?v=hderBeqKexE" 13
        , Lesson "Prof. Eduardo Tanaka" "Aula 135 - Aposentadoria por Tempo de Contribuição e Idade Mínima - Regras de Transição" "https://www.youtube.com/watch?v=gz9zyXtkR1s" 7
        , Lesson "Prof. Eduardo Tanaka" "Aula 136 - Aposentadoria por Tempo de Contribuição. Período Adicional de 50%. Regras de Transição" "https://www.youtube.com/watch?v=Oi81GqQGhOs" 9
        , Lesson "Prof. Eduardo Tanaka" "Aula 137 - Aposentadoria por Tempo de Contribuição e Período Adicional de 100%. Regras de Transição" "https://www.youtube.com/watch?v=4teWGt8veU0" 8
        , Lesson "Prof. Eduardo Tanaka" "Aula 138 - Regra de Transição - Aposentadoria por Idade" "https://www.youtube.com/watch?v=JCePRURLGqA" 4
        , Lesson "Prof. Eduardo Tanaka" "Aula 139 - Aposentadoria Especial - Parte 1 - Introdução" "https://www.youtube.com/watch?v=N_eyOkBO1Dw" 15
        , Lesson "Prof. Eduardo Tanaka" "Aula 140 - Aposentadoria Especial - Parte 2" "https://www.youtube.com/watch?v=2OlPAVrm0v8" 10
        , Lesson "Prof. Eduardo Tanaka" "Aula 141 - Aposentadoria Especial - parte 3 - Perfil Profissiográfico Previdenciário PPP" "https://www.youtube.com/watch?v=ssEyiu2ceQ4" 15
        , Lesson "Prof. Eduardo Tanaka" "Aula 142 - Aposentadoria Especial - parte 4 - Eliminação e Neutralização/Conversão de Tempo" "https://www.youtube.com/watch?v=qkaB9zL9d3s" 19
        , Lesson "Prof. Eduardo Tanaka" "Aula 143 - Regras de Transição da Aposentadoria Especial" "https://www.youtube.com/watch?v=uW0sZakxgVs" 6
        , Lesson "Prof. Eduardo Tanaka" "Aula 144 - Aposentadoria do Segurado com Deficiência" "https://www.youtube.com/watch?v=qwDGWCCuVq0" 10
        , Lesson "Prof. Eduardo Tanaka" "Aula 145 - Aposentadoria do Segurado com Deficiência" "https://www.youtube.com/watch?v=THg3x0tzVH8" 5
        , Lesson "Prof. Eduardo Tanaka" "Aula 146 - Aposentadoria Tempo de Contribuição do Segurado com Deficiência" "https://www.youtube.com/watch?v=NPI-lfIYVCU" 12
        , Lesson "Prof. Eduardo Tanaka" "Aula 147 - Auxílio por Incapacidade Temporária auxílio-doença" "https://www.youtube.com/watch?v=k7-phmXoaKw" 17
        , Lesson "Prof. Eduardo Tanaka" "Aula 148 - Auxílio Incapacidade Temporária auxílio-doença Regras Específicas Parte 1" "https://www.youtube.com/watch?v=USSnmzcGhl0" 24
        , Lesson "Prof. Eduardo Tanaka" "Aula 149 - Auxílio Incapacidade Temporária auxílio-doença Regras Específicas Parte 2" "https://www.youtube.com/watch?v=9_tecAiXUqA" 12
        , Lesson "Prof. Eduardo Tanaka" "Aula 150 - Salário-Família - Regras Básicas" "https://www.youtube.com/watch?v=nPkavhM4GA4" 17
        , Lesson "Prof. Eduardo Tanaka" "Aula 151 - Salário-Família - Regras Específicas" "https://www.youtube.com/watch?v=RpqMoqYOPDw" 17
        , Lesson "Prof. Eduardo Tanaka" "Aula 152 - Salário-Família - Regras Específicas" "https://www.youtube.com/watch?v=HBMSEl3imeg" 14
        , Lesson "Prof. Eduardo Tanaka" "Aula 153 - Salário-Maternidade - Regras Básicas" "https://www.youtube.com/watch?v=l0Dh9ld6vNI" 17
        , Lesson "Prof. Eduardo Tanaka" "Aula 154 - Salário-Maternidade - Regras Específicas" "https://www.youtube.com/watch?v=XTMf3sAauN4" 14
        , Lesson "Prof. Eduardo Tanaka" "Aula 155 - Salário-Maternidade - Regras Específicas - Parte 2" "https://www.youtube.com/watch?v=oN0PqlzrmUE" 13
        , Lesson "Prof. Eduardo Tanaka" "Aula 156 - Salário-Maternidade - Regras Específicas - Parte 3" "https://www.youtube.com/watch?v=KCVH045FW3M" 13
        , Lesson "Prof. Eduardo Tanaka" "Aula 157 - Auxílio-Acidente - Regras Básicas" "https://www.youtube.com/watch?v=N-HJTDvSk5w" 15
        , Lesson "Prof. Eduardo Tanaka" "Aula 158 - Auxílio-Acidente - Regras Especificas" "https://www.youtube.com/watch?v=dTyHVGdcZa4" 13
        , Lesson "Prof. Eduardo Tanaka" "Aula 159 - Pensão Por Morte - Regras Básicas" "https://www.youtube.com/watch?v=LIUEt2Z0YXE" 11
        , Lesson "Prof. Eduardo Tanaka" "Aula 160 - Pensão Por Morte - Regras Específicas" "https://www.youtube.com/watch?v=R_Gbjt3uruU" 20
        , Lesson "Prof. Eduardo Tanaka" "Aula 161 - Pensão Por Morte - Regras Específicas" "https://www.youtube.com/watch?v=NsZjZWSmO3A" 23
        , Lesson "Prof. Eduardo Tanaka" "Aula 162 - Auxílio Reclusão - Regras Básicas" "https://www.youtube.com/watch?v=pUeV4ESZdKQ" 16
        , Lesson "Prof. Eduardo Tanaka" "Aula 163 - Auxílio Reclusão - Regras Específicas" "https://www.youtube.com/watch?v=2ZOG1XBBjWw" 18
        , Lesson "Prof. Eduardo Tanaka" "Aula 164 - Serviço Social" "https://www.youtube.com/watch?v=NyTrdlhMgrQ" 10
        , Lesson "Prof. Eduardo Tanaka" "Aula 165 - Habilitação e Reabilitação Profissional - Parte 1" "https://www.youtube.com/watch?v=BBGbSP3dJ2U" 14
        , Lesson "Prof. Eduardo Tanaka" "Aula 166 - Habilitação e Reabilitação Profissional - Parte Específica" "https://www.youtube.com/watch?v=pRa_FIj4-CM" 18
        , Lesson "Prof. Eduardo Tanaka" "Aula A - Seguridade Social - Origem e Evolução Legislativa do Benefício" "https://www.youtube.com/watch?v=dS7hL1RFv6k" 21
        , Lesson "Prof. Eduardo Tanaka" "Aula 133 - Origem e Evolução Legislativa no Brasil - Parte II" "https://www.youtube.com/watch?v=eYUte-RhufE" 15
        , Lesson "Prof. Eduardo Tanaka" "Aula C - Competências do INSS e da Secretaria RFB - Parte I" "https://www.youtube.com/watch?v=F1hQAb-oqoo" 16
        , Lesson "Prof. Eduardo Tanaka" "Aula D - Competências do INSS e da Secretaria RFB - Parte II" "https://www.youtube.com/watch?v=wHO-bbgYQHY" 9
        , Lesson "Prof. Eduardo Tanaka" "Aula E - Legislação Previdenciária - Parte I" "https://www.youtube.com/watch?v=yIAgUpylzCc" 15
        , Lesson "Prof. Eduardo Tanaka" "Aula 137 - Legislação Previdenciária - Parte II" "https://www.youtube.com/watch?v=ch-8_KII2fs" 19
        , Lesson "Prof. Eduardo Tanaka" "Aula 167 - Abono Anual" "https://www.youtube.com/watch?v=147wHSEj_cI" 7
        , Lesson "Prof. Eduardo Tanaka" "Aula 168 - Acumulação de Benefícios" "https://www.youtube.com/watch?v=Cac57hIsHtw" 15
        , Lesson "Prof. Eduardo Tanaka" "Aula 169 - Acumulação com Pensão por Morte" "https://www.youtube.com/watch?v=TLeidG5y5KE" 16
        , Lesson "Prof. Eduardo Tanaka" "Aula 170 - Legislação Acidentária - Acidente do Trabalho - Parte 1" "https://www.youtube.com/watch?v=yiuCenLX9Ms" 16
        , Lesson "Prof. Eduardo Tanaka" "Aula 171 - Legislação Acidentária - Acidente do Trabalho - Parte 2" "https://www.youtube.com/watch?v=URwzWvhklOo" 20
        , Lesson "Prof. Eduardo Tanaka" "Aula 172 - Legislação Acidentária - Acidente do Trabalho - Parte 3" "https://www.youtube.com/watch?v=-SJPQh0pTz0" 17
        , Lesson "Prof. Eduardo Tanaka" "Aula 173 - Recursos das Decisões Administrativas" "https://www.youtube.com/watch?v=AxffBT4WvOE" 10
        , Lesson "Prof. Eduardo Tanaka" "Aula 174 - Procuração para Recebimento de Benefícios" "https://www.youtube.com/watch?v=hOb5hhI-zfU" 12
        , Lesson "Prof. Eduardo Tanaka" "Aula 175 - Assistência Social na Constituição Federal" "https://www.youtube.com/watch?v=UjoH3xKhbJE" 23
        , Lesson "Prof. Eduardo Tanaka" "Aula 176 - Lei de Assistência Social - LOAS - Art. 1° e 2°" "https://www.youtube.com/watch?v=BmcAUFv7ros" 16
        , Lesson "Prof. Eduardo Tanaka" "Aula 177 - Lei de Assistência Social - LOAS - Art. 3° ao 5°" "https://www.youtube.com/watch?v=PRW8veE6i1o" 19
        , Lesson "Prof. Eduardo Tanaka" "Aula 178 - Lei de Assistência Social - LOAS - Art. 6°" "https://www.youtube.com/watch?v=yfirdXOCIV0" 14
        , Lesson "Prof. Eduardo Tanaka" "Aula 179 - Lei de Assistência Social - LOAS - Art 6°-A ao 6°-E CRAS e CREAS" "https://www.youtube.com/watch?v=W-BrNQyAuFM" 16
        , Lesson "Prof. Eduardo Tanaka" "Aula 180 - Lei de Assistência Social - LOAS Art. 6°-F ao 11" "https://www.youtube.com/watch?v=VwrIyzGk7fg" 19
        , Lesson "Prof. Eduardo Tanaka" "Aula 181 - Lei de Assistência Social - LOAS - Art 12 e 12-A" "https://www.youtube.com/watch?v=jC9zou3DqLQ" 13
        , Lesson "Prof. Eduardo Tanaka" "Aula 182 - Lei de Assistência Social - LOAS - Art 13 ao 15" "https://www.youtube.com/watch?v=sjRCwMgfB5M" 13
        , Lesson "Prof. Eduardo Tanaka" "Aula 183 - Lei de Assistência Social - LOAS - Art 16 ao 18" "https://www.youtube.com/watch?v=XqvHJe2I2eU" 19
        , Lesson "Prof. Eduardo Tanaka" "Aula 184 - Lei de Assistência Social - LOAS - Art 19 - PNAS" "https://www.youtube.com/watch?v=UN_eT1cQbGw" 11
        , Lesson "Prof. Eduardo Tanaka" "Aula 185 - Lei de Assistência Social - LOAS - Art 20 - BPC" "https://www.youtube.com/watch?v=LWuqCsHD41U" 15
        , Lesson "Prof. Eduardo Tanaka" "Aula 186 - Lei de Assistência Social - LOAS - Art 20 - BPC" "https://www.youtube.com/watch?v=rXJJvxq15Bw" 12
        , Lesson "Prof. Eduardo Tanaka" "Aula 187 - Lei de Assistência Social - LOAS - Art 20 - BPC" "https://www.youtube.com/watch?v=J0QDR5lpgx8" 11
        , Lesson "Prof. Eduardo Tanaka" "Aula 188 - Lei de Assistência Social - BPC - Decreto 6214/07" "https://www.youtube.com/watch?v=LsBISNYGy04" 20
        , Lesson "Prof. Eduardo Tanaka" "Aula 189 - Lei de Assistência Social - BPC - Decreto 6214/07" "https://www.youtube.com/watch?v=4bF4OlImo_8" 12
        , Lesson "Prof. Eduardo Tanaka" "Aula 190 - Lei de Assistência Social - BPC - Decreto 6214/07" "https://www.youtube.com/watch?v=Fr7BAA__kuU" 14
        , Lesson "Prof. Eduardo Tanaka" "Aula 191 - Lei de Assistência Social - BPC - Decreto 6214/07" "https://www.youtube.com/watch?v=tlpBrGLoJMM" 5
        , Lesson "Prof. Eduardo Tanaka" "Aula 192 - Lei de Assistência Social - LOAS Auxílio Inclusão" "https://www.youtube.com/watch?v=XTaLeFN5I6U" 16
        , Lesson "Prof. Eduardo Tanaka" "Aula 193 - Lei de Assistência Social - LOAS Auxílio Inclusão" "https://www.youtube.com/watch?v=vtgoy37xYHo" 6
        , Lesson "Prof. Eduardo Tanaka" "Aula 194 - Benefícios decorrentes de legislações especiais Pensão Síndrome da Talidomida Lei n° 7070" "https://www.youtube.com/watch?v=FWGAGrIucF8" 12
        , Lesson "Prof. Eduardo Tanaka" "Aula 195 - Pensão Especial dos Seringueiros - Lei n° 7.986/1989" "https://www.youtube.com/watch?v=RSrK4kh0hMo" 12
        , Lesson "Prof. Eduardo Tanaka" "Aula 196 - Pensão Especial de Ex-Combatentes - Lei n° 8.059/1990" "https://www.youtube.com/watch?v=OOORI8zttQg" 11
        , Lesson "Prof. Eduardo Tanaka" "Aula 197 - Pensão Especial Ex-Combatentes Lei 8059/1990 Parte 2" "https://www.youtube.com/watch?v=ZmqSBzEX7i4" 12
        , Lesson "Prof. Eduardo Tanaka" "Aula 198 - Pensão Especial Vítimas de Hemodiálise em Caruaru Lei 9422/96" "https://www.youtube.com/watch?v=ax6dG5B3WYQ" 10
        , Lesson "Prof. Eduardo Tanaka" "Aula 199 - Pensão Vitalícia às Vítimas do Césio 137 Lei 9425/96" "https://www.youtube.com/watch?v=EoFqzycG-ek" 15
        , Lesson "Prof. Eduardo Tanaka" "Aula 200 - Aposentadoria e Pensão Excepcional ao Anistiado Político Lei 10559 Parte 1" "https://www.youtube.com/watch?v=QM6vFjTHm6Y" 25
        , Lesson "Prof. Eduardo Tanaka" "Aula 201 - Aposentadoria e Pensão Excepcional ao Anistiado Político Lei 10559 Parte 2" "https://www.youtube.com/watch?v=PIbcsmHmqrw" 12
        , Lesson "Prof. Eduardo Tanaka" "Aula 202 - Aposentadoria e Pensão Excepcional ao Anistiado Político Lei 10559 Parte 3" "https://www.youtube.com/watch?v=emX1H1yNsRw" 14
        , Lesson "Prof. Eduardo Tanaka" "Aula 203 - Pensão Especial às Pessoas Atingidas pela Hanseníase - Lei 11520/2007" "https://www.youtube.com/watch?v=emoXwtditEU" 13
        , Lesson "Prof. Eduardo Tanaka" "Aula 204 - Pensão Especial Destinadas a Crianças com Síndrome Congênita do Zika Vírus Lei 13985/2020" "https://www.youtube.com/watch?v=ilsfzEkY95c" 9
        , Lesson "Prof. Eduardo Tanaka" "Aula 205 - Seguro Desemprego Pescador Artesanal Seguro Defeso - Lei 10779/03 Parte 1" "https://www.youtube.com/watch?v=GvVgGqWd6gQ" 15
        , Lesson "Prof. Eduardo Tanaka" "Aula 206 - Seguro Desemprego Pescador Artesanal Seguro Defeso - Lei 10779/03 Parte 2" "https://www.youtube.com/watch?v=zMFWaT8XxH0" 10
        , Lesson "Prof. Eduardo Tanaka" "Aula 207 - Questões Inéditas - Pensão Especial Síndrome da Talidomida" "https://www.youtube.com/watch?v=UD6jvyNN-Po" 15
        , Lesson "Prof. Eduardo Tanaka" "Aula 208 - Questões Inéditas - Pensão Especial dos Seringueiros" "https://www.youtube.com/watch?v=U_W9J6S8eP8" 7
        , Lesson "Prof. Eduardo Tanaka" "Aula 209 - Questões Inéditas - Pensão Especial às Vítimas de Hemodiálise de Caruaru" "https://www.youtube.com/watch?v=5D2RhnKfRss" 5
        , Lesson "Prof. Eduardo Tanaka" "Aula 210 - Questões Inéditas - Pensão Especial de Ex-Combatente" "https://www.youtube.com/watch?v=X9IWJtXs6eU" 10
        , Lesson "Prof. Eduardo Tanaka" "Aula 211 - Regimes Próprios de Previdência Social - RPPS" "https://www.youtube.com/watch?v=JJwUw_4jQYs" 22
        , Lesson "Prof. Eduardo Tanaka" "Aula 212 - RPPS - Compensação Previdenciária e Contagem Recíproca - Parte 1" "https://www.youtube.com/watch?v=-PNk1HjS76c" 16
        , Lesson "Prof. Eduardo Tanaka" "Aula 213 - RPPS - Compensação Previdenciária e Contagem Recíproca - Parte 2" "https://www.youtube.com/watch?v=ex_aR-TRMLE" 20
        , Lesson "Prof. Eduardo Tanaka" "Aula 214 - RPPS - Compensação Previdenciária e Contagem Recíproca - Parte 3" "https://www.youtube.com/watch?v=oRHN9RWUdUY" 13
        , Lesson "Prof. Eduardo Tanaka" "Aula 215 - RPPS - Compensação Previdenciária e Contagem Recíproca - Parte 4" "https://www.youtube.com/watch?v=g-Y9puMDWcY" 14
        , Lesson "Prof. Eduardo Tanaka" "Aula 216 - RPPS - Certidão de Tempo de Contribuição" "https://www.youtube.com/watch?v=KO6cTws3KX4" 13
        , Lesson "Prof. Eduardo Tanaka" "Aula 217 - Instrução Normativa - PRES/INSS 128/2022 - Parte 1" "https://www.youtube.com/watch?v=oWrT7J879XI" 30
        , Lesson "Prof. Eduardo Tanaka" "Aula 218 - Instrução Normativa - PRES/INSS 128/2022 - Parte 2" "https://www.youtube.com/watch?v=awfVtagTeyk" 24
        , Lesson "Prof. Eduardo Tanaka" "Aula 219 - Instrução Normativa - PRES/INSS 128/2022 - Parte 3" "https://www.youtube.com/watch?v=Iej8J_CV25s" 12
        , Lesson "Prof. Eduardo Tanaka" "Aula 220 - Instrução Normativa - PRES/INSS 128/2022 - Parte 4" "https://www.youtube.com/watch?v=vyoUaSX6RYc" 21
        , Lesson "Prof. Eduardo Tanaka" "Aula 221 - Instrução Normativa - PRES/INSS 128/2022 - Parte 5" "https://www.youtube.com/watch?v=Oreeblc6Z1c" 28
        , Lesson "Prof. Eduardo Tanaka" "Aula 222 - Questões Inéditas - Pensão Vitalicia às Vítimas do Césio 137" "https://www.youtube.com/watch?v=JE1O3rlMUI4" 12
        , Lesson "Prof. Eduardo Tanaka" "Aula 223 - Questões Inéditas - Pensão Excepcional ao Anistiado Político" "https://www.youtube.com/watch?v=uc4pCautQHk" 11
        , Lesson "Prof. Eduardo Tanaka" "Aula 224 - Questões Inéditas Pensão Especial Crianças Síndrome Congênita Zika Vírus" "https://www.youtube.com/watch?v=3qo-Xpie25E" 7
        , Lesson "Prof. Eduardo Tanaka" "Aula 226 - Questões Inéditas Seguro Desemprego Pescador Artesanal Seguro Defeso" "https://www.youtube.com/watch?v=D9ReT1-Pt4A" 10
        ]
      )
    , ( "didatica"
      , [ Lesson "UNIVESP" "Apresentação" "https://www.youtube.com/watch?v=0vx6R3FgYSo" 3
        , Lesson "UNIVESP" "Didática e ensino escolar, múltiplos aspectos" "https://www.youtube.com/watch?v=SJuXaSm0vhs" 9
        , Lesson "UNIVESP" "A relação pedagógica (1)" "https://www.youtube.com/watch?v=iDe7lOsWSgA" 10
        , Lesson "UNIVESP" "Planejamento" "https://www.youtube.com/watch?v=TOi4XLtY6K8" 12
        , Lesson "UNIVESP" "A identificação da didática" "https://www.youtube.com/watch?v=pDMjytkuJJw" 16
        , Lesson "UNIVESP" "O aluno e o saber" "https://www.youtube.com/watch?v=-k1Qj1Mnd2g" 21
        , Lesson "UNIVESP" "Breve história da educação no Brasil" "https://www.youtube.com/watch?v=eTYWvbW8XPw" 5
        , Lesson "UNIVESP" "A relação pedagógica (2)" "https://www.youtube.com/watch?v=ia5r2Ff-5kc" 16
        , Lesson "UNIVESP" "A aula, o ato pedagógico em si" "https://www.youtube.com/watch?v=CO58mB_hNoY" 19
        , Lesson "UNIVESP" "Estratégias de ensino" "https://www.youtube.com/watch?v=vuvhKS-fApQ" 13
        , Lesson "UNIVESP" "Conteúdos" "https://www.youtube.com/watch?v=bdSkSb2wEYk" 16
        , Lesson "UNIVESP" "Planejamento de aula" "https://www.youtube.com/watch?v=otZP6XhiWx8" 17
        , Lesson "UNIVESP" "Avaliação da aprendizagem, formativa ou somativa?" "https://www.youtube.com/watch?v=G5VEkMf5DRk" 16
        , Lesson "UNIVESP" "Avaliação" "https://www.youtube.com/watch?v=beuoldA1eps" 13
        , Lesson "UNIVESP" "O ensino e o aprendizado" "https://www.youtube.com/watch?v=ILy_PZ1e2y4" 19
        , Lesson "UNIVESP" "Profissão docente" "https://www.youtube.com/watch?v=RMR0yk4RZKM" 15
        , Lesson "UNIVESP" "Educação por competências no ensino básico, com Nilson Machado" "https://www.youtube.com/watch?v=GNh2goLlRcg" 14
        ]
      )
    , ( "psicologia-educacao"
      , [ Lesson "UNIVESP" "Apresentação e introdução da disciplina" "https://www.youtube.com/watch?v=74LyXVseCIg" 18
        , Lesson "UNIVESP" "Relações entre os processos de desenvolvimento e de aprendizagem" "https://www.youtube.com/watch?v=bEYst4hlZQs" 13
        , Lesson "UNIVESP" "Neurociência e educação inclusiva" "https://www.youtube.com/watch?v=0cx6GUifxIw" 12
        , Lesson "UNIVESP" "Psicanálise e educação" "https://www.youtube.com/watch?v=UZIyEOfsfVI" 15
        , Lesson "UNIVESP" "A epistemologia genética de Jean Piaget" "https://www.youtube.com/watch?v=_7HkwA_rVZA" 14
        , Lesson "UNIVESP" "O papel do docente na aquisição do conhecimento em contexto escolar" "https://www.youtube.com/watch?v=I6J6Z_Rvkio" 11
        , Lesson "UNIVESP" "A psicologia sócio-histórica de Vygotsky" "https://www.youtube.com/watch?v=UddkORw_P5M" 14
        , Lesson "UNIVESP" "Uma didática para a pedagogia histórico-crítica" "https://www.youtube.com/watch?v=c3IantZE-38" 13
        , Lesson "UNIVESP" "A psicogenética de Henri Wallon" "https://www.youtube.com/watch?v=Vq3KzirSXAU" 18
        , Lesson "UNIVESP" "A afetividade na relação professor-aluno e no processo ensino-aprendizagem" "https://www.youtube.com/watch?v=k4C9TY4bQLY" 14
        , Lesson "UNIVESP" "Vygotsky, Wallon e Piaget na prática pedagógica" "https://www.youtube.com/watch?v=XovuwtIORNs" 18
        ]
      )
    , ( "curriculo-escolar"
      , [ Lesson "UNIVESP" "Apresentação do curso" "https://www.youtube.com/watch?v=xjytbB7IAW8" 10
        , Lesson "UNIVESP" "Currículo, história e concepções" "https://www.youtube.com/watch?v=YWys2JtHYrs" 19
        , Lesson "UNIVESP" "Teorias tradicionais, pedagogia tradicional" "https://www.youtube.com/watch?v=S2EJaCn4kI8" 14
        , Lesson "UNIVESP" "Teorias tradicionais, escolanovismo" "https://www.youtube.com/watch?v=-J2YXURxPXg" 16
        , Lesson "UNIVESP" "Teorias tradicionais, tecnicismo" "https://www.youtube.com/watch?v=zLNex2F2yuQ" 16
        , Lesson "UNIVESP" "Teorias críticas, reprodutivistas" "https://www.youtube.com/watch?v=JTNBzQy49pc" 21
        , Lesson "UNIVESP" "Teorias críticas, reconceptualistas e neomarxistas" "https://www.youtube.com/watch?v=QLrYOm7tep0" 19
        , Lesson "UNIVESP" "Teorias críticas, Nova Sociologia da Educação" "https://www.youtube.com/watch?v=ZSiUf7cxF1M" 13
        , Lesson "UNIVESP" "Teorias críticas, pedagogia libertadora" "https://www.youtube.com/watch?v=Gx5MGxpz1BY" 17
        , Lesson "UNIVESP" "Teorias críticas, pedagogia dos conteúdos" "https://www.youtube.com/watch?v=pz2NxQYws48" 17
        , Lesson "UNIVESP" "Teorias pós-críticas, multiculturalismo crítico" "https://www.youtube.com/watch?v=pPGT6ZWTfwU" 19
        , Lesson "UNIVESP" "Teorias pós-críticas, estudos feministas e teoria queer" "https://www.youtube.com/watch?v=o3bLXPwkKVM" 20
        , Lesson "UNIVESP" "Teorias pós-críticas, pós-modernismo" "https://www.youtube.com/watch?v=m9e9sAF1eCo" 12
        , Lesson "UNIVESP" "Teorias pós-críticas, pós-estruturalismo" "https://www.youtube.com/watch?v=NKNimSPNvb0" 18
        , Lesson "UNIVESP" "Teorias pós-críticas, pós-colonialismo" "https://www.youtube.com/watch?v=lh-27JpCxc4" 18
        , Lesson "UNIVESP" "Teorias pós-críticas, estudos culturais" "https://www.youtube.com/watch?v=qhXkCr70CHs" 21
        , Lesson "UNIVESP" "Teorias pós-críticas, princípios curriculares" "https://www.youtube.com/watch?v=0LoNnmhG_GM" 14
        , Lesson "UNIVESP" "Políticas curriculares" "https://www.youtube.com/watch?v=RrXnHwuJB24" 15
        , Lesson "UNIVESP" "Documentos curriculares" "https://www.youtube.com/watch?v=WBQdlBh6Ezo" 23
        , Lesson "UNIVESP" "Projeto político-pedagógico" "https://www.youtube.com/watch?v=M_1gCThR1aE" 22
        , Lesson "UNIVESP" "Revisão" "https://www.youtube.com/watch?v=qD7xl0ZZjhk" 16
        ]
      )
    , ( "legislacao-educacional"
      , [ Lesson "Michelle Carvalho" "Aula 1 - Lei de Diretrizes e Bases da Educação (LDB)" "https://www.youtube.com/watch?v=a56PuyE0bSg" 12
        , Lesson "Michelle Carvalho" "Aula 2 - Lei de Diretrizes e Bases da Educação (LDB)" "https://www.youtube.com/watch?v=PF2wk3tDN3A" 11
        , Lesson "Michelle Carvalho" "Aula 3 - Lei de Diretrizes e Bases da Educação (LDB)" "https://www.youtube.com/watch?v=0R_68aFAUxo" 12
        , Lesson "Michelle Carvalho" "Aula 4 - Lei de Diretrizes e Bases da Educação (LDB)" "https://www.youtube.com/watch?v=ffceiGboOSY" 14
        , Lesson "Michelle Carvalho" "Aula 5 - Lei de Diretrizes e Bases da Educação (LDB)" "https://www.youtube.com/watch?v=IizOPINJv8c" 10
        , Lesson "Michelle Carvalho" "Aula 6 - Lei de Diretrizes e Bases da Educação (LDB)" "https://www.youtube.com/watch?v=YAUbo2r83jY" 14
        , Lesson "Michelle Carvalho" "Aula 1 - Alterações da LDB (2024 a 2026)" "https://www.youtube.com/watch?v=wnh_Kh4vfhY" 19
        , Lesson "Michelle Carvalho" "Aula 2 - Alterações da LDB (2024 a 2026)" "https://www.youtube.com/watch?v=FWUF33eXYxE" 28
        , Lesson "Michelle Carvalho" "Aula 1 - Estatuto da Criança e do Adolescente (ECA)" "https://www.youtube.com/watch?v=3-7TbdzL_Qo" 16
        , Lesson "Michelle Carvalho" "Aula 2 - Estatuto da Criança e do Adolescente (ECA)" "https://www.youtube.com/watch?v=BZH4aRduJFc" 14
        , Lesson "Michelle Carvalho" "Aula 3 - Estatuto da Criança e do Adolescente (ECA)" "https://www.youtube.com/watch?v=VCTimgkFpLU" 16
        , Lesson "Michelle Carvalho" "Aula 4 - Estatuto da Criança e do Adolescente (ECA)" "https://www.youtube.com/watch?v=GIp024FIZU4" 11
        , Lesson "Michelle Carvalho" "Aula 5 - Estatuto da Criança e do Adolescente (ECA)" "https://www.youtube.com/watch?v=9gHIYdV4rso" 10
        , Lesson "Michelle Carvalho" "Aula 6 - Estatuto da Criança e do Adolescente (ECA)" "https://www.youtube.com/watch?v=5H4usb9aXxk" 13
        , Lesson "Michelle Carvalho" "Aula 1 - Lei Brasileira de Inclusão (Lei 13.146/2015)" "https://www.youtube.com/watch?v=9VfbAr-kiPA" 13
        , Lesson "Michelle Carvalho" "Aula 2 - Lei Brasileira de Inclusão (Lei 13.146/2015)" "https://www.youtube.com/watch?v=bH8st1BNSm0" 14
        , Lesson "Michelle Carvalho" "Aula 1 - Diretrizes Curriculares da Educação Básica (Resolução CNE/CEB 4/2010)" "https://www.youtube.com/watch?v=2O9nCBlBfjw" 21
        , Lesson "Michelle Carvalho" "Aula 2 - Diretrizes Curriculares da Educação Básica (Resolução CNE/CEB 4/2010)" "https://www.youtube.com/watch?v=Zxe5bdmyUW8" 18
        , Lesson "Michelle Carvalho" "Aula 1 - BNCC, introdução" "https://www.youtube.com/watch?v=atAlAXaDM_8" 17
        , Lesson "Michelle Carvalho" "Aula 2 - BNCC, competências gerais" "https://www.youtube.com/watch?v=TWsUAe8of1I" 14
        , Lesson "Michelle Carvalho" "Aula 1 - Plano Nacional de Educação (Lei 15.388/2026)" "https://www.youtube.com/watch?v=62C-3jk97DA" 29
        ]
      )
    , ( "educacao-inclusiva"
      , [ Lesson "UNIVESP" "Apresentação" "https://www.youtube.com/watch?v=ggRUwXPPVic" 3
        , Lesson "UNIVESP" "Aspectos históricos da educação inclusiva" "https://www.youtube.com/watch?v=WeeiCmoOokc" 21
        , Lesson "UNIVESP" "Mecanismos, paradigmas sociais e perspectivas conceituais" "https://www.youtube.com/watch?v=NUmA2KGG5S4" 21
        , Lesson "UNIVESP" "Normas e direitos fundamentais, políticas públicas e legislações" "https://www.youtube.com/watch?v=fJ7b4E6V0wg" 14
        , Lesson "UNIVESP" "Análise crítica das políticas públicas de inclusão" "https://www.youtube.com/watch?v=f87N50sl540" 14
        , Lesson "UNIVESP" "Aspectos da educação especial, mundo, países, estados e municípios" "https://www.youtube.com/watch?v=a3YzVyIv3UY" 17
        , Lesson "UNIVESP" "Metodologias para o atendimento educacional especializado" "https://www.youtube.com/watch?v=UuEte3373Yo" 15
        , Lesson "UNIVESP" "Atendimento educacional especializado na instituição escolar" "https://www.youtube.com/watch?v=dlkQkhBNKOA" 16
        , Lesson "UNIVESP" "Estratégias para ensino colaborativo" "https://www.youtube.com/watch?v=MzPO54L9m0w" 14
        , Lesson "UNIVESP" "Estudos de caso, criando ambientes acessíveis para a inclusão" "https://www.youtube.com/watch?v=u8r36SUIl14" 18
        , Lesson "UNIVESP" "Conceitos, reflexões e práticas pedagógicas, estudos de caso" "https://www.youtube.com/watch?v=HzbDo-LPbLM" 29
        , Lesson "UNIVESP" "Educação especial e educação inclusiva, educação para todos" "https://www.youtube.com/watch?v=lEcPZQ_bQX8" 8
        , Lesson "UNIVESP" "Dificuldades de aprendizagem e suas implicações no cotidiano" "https://www.youtube.com/watch?v=TtG3tnM4jpg" 30
        , Lesson "UNIVESP" "Funcionamento executivo, TDAH e possibilidades inclusivas" "https://www.youtube.com/watch?v=FZlKlQadC6g" 16
        , Lesson "UNIVESP" "Estratégias pedagógicas para dificuldades de aprendizagem" "https://www.youtube.com/watch?v=eyLVQlA938k" 22
        , Lesson "UNIVESP" "Desenvolvimento de materiais didáticos inclusivos" "https://www.youtube.com/watch?v=eLc3rbMzyDQ" 19
        , Lesson "UNIVESP" "Casos práticos, adaptação de materiais e aulas inclusivas" "https://www.youtube.com/watch?v=toK36WpkAhY" 14
        , Lesson "UNIVESP" "Acessibilidade, tecnologias digitais e assistivas na educação" "https://www.youtube.com/watch?v=Q00jFdEtU6Q" 23
        , Lesson "UNIVESP" "Desenvolvimento de projetos de intervenção pedagógica" "https://www.youtube.com/watch?v=iqR-jPtV2dI" 19
        , Lesson "UNIVESP" "Implementando estratégias de inclusão, casos e exemplos" "https://www.youtube.com/watch?v=NRoUCQpygiw" 18
        , Lesson "UNIVESP" "Práticas pedagógicas inclusivas à pessoa com deficiência" "https://www.youtube.com/watch?v=Rs_4BCga76w" 17
        , Lesson "UNIVESP" "Revisão geral dos conteúdos" "https://www.youtube.com/watch?v=VYFu8QSvHws" 18
        ]
      )
    , ( "alfabetizacao-letramento"
      , [ Lesson "UNIVESP" "Alfabetização e a psicogênese da língua escrita" "https://www.youtube.com/watch?v=HYD_UYxbF90" 15
        , Lesson "UNIVESP" "Alfabetização e a perspectiva histórico-cultural" "https://www.youtube.com/watch?v=BIucrnTckQA" 15
        , Lesson "UNIVESP" "Alfabetização e linguística (1)" "https://www.youtube.com/watch?v=fJt0dui4SX8" 14
        , Lesson "UNIVESP" "Alfabetização e linguística (2)" "https://www.youtube.com/watch?v=Q8Q8HewzJ9s" 14
        , Lesson "UNIVESP" "Alfabetização e letramento, caminhos e descaminhos" "https://www.youtube.com/watch?v=TGOtWRgHBUc" 14
        , Lesson "UNIVESP" "Alfabetização e letramento literário" "https://www.youtube.com/watch?v=lOzakTgjfBg" 14
        , Lesson "UNIVESP" "Alfabetização e analfabetismo" "https://www.youtube.com/watch?v=8FUe5M0NPFA" 13
        , Lesson "UNIVESP" "Alfabetização e o método sociolinguístico" "https://www.youtube.com/watch?v=AfW88U-B7oY" 15
        , Lesson "UNIVESP" "Norma culta e oralidade" "https://www.youtube.com/watch?v=HwmOaMVHqZM" 19
        ]
      )
    , ( "gestao-escolar"
      , [ Lesson "UNIVESP" "Apresentação" "https://www.youtube.com/watch?v=kuZ9p_CY2t8" 15
        , Lesson "UNIVESP" "Concepções de gestão (1)" "https://www.youtube.com/watch?v=dBEPCGmQfso" 11
        , Lesson "UNIVESP" "Concepções de gestão (2)" "https://www.youtube.com/watch?v=W0sh1ak15kI" 14
        , Lesson "UNIVESP" "Gestão democrática, centralização versus descentralização" "https://www.youtube.com/watch?v=wcGVjlw0XcU" 15
        , Lesson "UNIVESP" "Gestão democrática" "https://www.youtube.com/watch?v=8PO-G2VNl_Q" 14
        , Lesson "UNIVESP" "Gestão participativa (1)" "https://www.youtube.com/watch?v=96tYQ6_NfqI" 17
        , Lesson "UNIVESP" "Gestão participativa (2)" "https://www.youtube.com/watch?v=aSPI27SNlOM" 15
        , Lesson "UNIVESP" "Gestão e formação docente (1)" "https://www.youtube.com/watch?v=HFAcYzk8Ddk" 17
        , Lesson "UNIVESP" "Gestão e formação docente (2)" "https://www.youtube.com/watch?v=k2KAN5Izhhk" 16
        , Lesson "UNIVESP" "Políticas e indicadores de larga escala, impactos e desafios para a gestão (1)" "https://www.youtube.com/watch?v=kE_R7Qq1BJM" 22
        , Lesson "UNIVESP" "Políticas e indicadores de larga escala, impactos e desafios para a gestão (2)" "https://www.youtube.com/watch?v=k4oTBrPweB0" 13
        , Lesson "UNIVESP" "Recursos financeiros na escola" "https://www.youtube.com/watch?v=CWR7AC7J53o" 11
        , Lesson "UNIVESP" "Práticas de gestores (1)" "https://www.youtube.com/watch?v=x5XSCseA67c" 18
        , Lesson "UNIVESP" "Práticas de gestores (2)" "https://www.youtube.com/watch?v=qGp2oSjnvVc" 13
        , Lesson "UNIVESP" "Semana de revisão (1)" "https://www.youtube.com/watch?v=p5bOLqQ7Wa8" 9
        , Lesson "UNIVESP" "Semana de revisão (2)" "https://www.youtube.com/watch?v=ZN5HLpW-9D4" 15
        ]
      )
    ]
