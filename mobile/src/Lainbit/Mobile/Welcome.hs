module Lainbit.Mobile.Welcome
  ( welcome
  ) where

import Lainbit.Notes (Page (..))
import Lainbit.Outline (Block (..))

welcome :: Page
welcome =
  Page
    { name = "Comece por aqui"
    , blocks =
        [ Block 0 "icone:: 🌸\ncor:: rosa"
        , Block 0 "Esta página é sua. Mude, apague, faça o que quiser."
        , Block 0 "Digite `/` numa linha vazia para ver tudo que dá para inserir"
        , Block 0 "Escreva `[[` para ligar esta página a outra"
        , Block 0 "Marque `#card` numa pergunta e escreva a resposta dentro dela. Ela aparece em Revisar"
        , Block 0 "Quanto é $2^{10}$? #card"
        , Block 1 "$1024$"
        , Block 0 "Para esconder um pedaço da frase, selecione as palavras e toque em Lacuna"
        , Block 0 "A {{mitocôndria}} faz a respiração celular #card"
        , Block 0 "Para treinar como na prova, escreva as alternativas como tarefas e marque a certa"
        , Block 0 "Qual destes biomas só existe no Brasil? #card"
        , Block 1 "TODO Pampa"
        , Block 1 "TODO Pantanal"
        , Block 1 "DONE Caatinga"
        , Block 1 "TODO Mata Atlântica"
        , Block 1 "A Caatinga ocupa perto de 10% do país, quase toda no Nordeste."
        , Block 0 "Estuda para o vestibular? Abra Prova e monte seu plano. Estuda computação? Abra Computação"
        ]
    }
