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
    ]
