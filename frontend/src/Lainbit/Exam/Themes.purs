module Lainbit.Exam.Themes
  ( Theme
  , Step
  , Skill
  , themes
  , steps
  , skills
  , guide
  ) where

import Prelude

type Theme = { exam :: String, source :: String, text :: String }

themes :: Array Theme
themes =
  [ enem "2026" "A valorização do Sistema Único de Saúde (SUS) como direito universal"
  , enem "2025" "Perspectivas acerca do envelhecimento na sociedade brasileira"
  , enem "2024" "Desafios para a valorização da herança africana no Brasil"
  , enem "2023" "Desafios para o enfrentamento da invisibilidade do trabalho de cuidado realizado pela mulher no Brasil"
  , enem "2022" "Desafios para a valorização de comunidades e povos tradicionais no Brasil"
  , enem "2021" "Invisibilidade e registro civil: garantia de acesso à cidadania no Brasil"
  , enem "2020" "O estigma associado às doenças mentais na sociedade brasileira"
  , enem "2019" "Democratização do acesso ao cinema no Brasil"
  , enem "2018" "Manipulação do comportamento do usuário pelo controle de dados na internet"
  , enem "2017" "Desafios para a formação educacional de surdos no Brasil"
  , enem "2016" "Caminhos para combater a intolerância religiosa no Brasil"
  , enem "2015" "A persistência da violência contra a mulher na sociedade brasileira"
  , fuvest "2024" "Educação básica e formação profissional: entre a multitarefa e a reflexão"
  , fuvest "2023" "Refugiados ambientais e vulnerabilidade social"
  , fuvest "2020" "O papel da ciência no mundo contemporâneo"
  ]
  where
  enem year text = { exam: "enem", source: "ENEM " <> year, text }
  fuvest year text = { exam: "fuvest", source: "Fuvest " <> year, text }

type Step = { title :: String, hint :: String }

steps :: String -> Array Step
steps exam =
  [ { title: "O que o tema afirma?", hint: "Com as suas palavras, sem repetir a frase." }
  , { title: "Por que isso acontece?", hint: "Duas causas. Elas viram seus dois parágrafos do meio." }
  , { title: "Que exemplo você conhece?", hint: "Um livro, um filme, uma lei, um fato da história. Só o que você sabe explicar." }
  , { title: "Qual é a sua tese?", hint: "Uma frase que diz o que você defende e por quê. Se serve para outro tema, está genérica." }
  ] <> if exam == "enem" then [ { title: "O que deve ser feito?", hint: "Quem faz, o que faz, como, para quê, e um detalhe a mais." } ] else []

type Skill = { code :: String, name :: String }

skills :: Array Skill
skills =
  [ { code: "C1", name: "Escrita formal" }
  , { code: "C2", name: "Tema e repertório" }
  , { code: "C3", name: "Argumentos" }
  , { code: "C4", name: "Ligação entre as ideias" }
  , { code: "C5", name: "Proposta de intervenção" }
  ]

guide :: { label :: String, url :: String }
guide =
  { label: "Cartilha da redação, do Inep"
  , url: "https://www.gov.br/inep/pt-br/centrais-de-conteudo/acervo-linha-editorial/publicacoes-institucionais/avaliacoes-e-exames-da-educacao-basica/a-redacao-do-enem-2026-cartilha-do-a-participante"
  }
