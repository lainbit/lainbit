module Lainbit.Words.Pages (Words, words) where

import Prelude

import Lainbit.Language (pick)

type Words =
  { pages :: String
  , newPage :: String
  , pageInside :: String
  , pageName :: String
  , untitled :: String
  , optionsFor :: String -> String
  , newPageIn :: String -> String
  , collapse :: String
  , expand :: String
  , gallery :: String
  , map :: String
  , close :: String
  , mentionedIn :: String
  , openBeside :: String
  , rename :: String
  , duplicate :: String
  , share :: String
  , linkCopied :: String
  , linkShown :: String
  , sharedWithYou :: String
  , sharedHint :: Int -> String
  , keepCopy :: String
  , keeping :: String
  , badLink :: String
  , opening :: String
  , pinToTop :: String
  , pinToSidebar :: String
  , unpin :: String
  , remove :: String
  , removePage :: String
  , reallyRemove :: String
  , move :: String
  , moveUp :: String
  , moveDown :: String
  , moveOut :: String
  , moveIn :: String
  , customize :: String
  , runAll :: String
  , runAllHint :: String
  , color :: String
  , icon :: String
  , none :: String
  , otherEmoji :: String
  , drawing :: String
  , cover :: String
  , withCover :: String
  , withoutCover :: String
  , nameTaken :: String
  , badName :: String
  , welcome :: { name :: String, lines :: Array { indent :: Number, text :: String } }
  }

words :: Words
words = pick { pt, en }

pt :: Words
pt =
  { pages: "Páginas"
  , newPage: "Nova página"
  , pageInside: "Página aqui dentro"
  , pageName: "Nome da página"
  , untitled: "Sem título"
  , optionsFor: \name -> "Opções de " <> name
  , newPageIn: \name -> "Criar página dentro de " <> name
  , collapse: "Recolher"
  , expand: "Expandir"
  , gallery: "Galeria"
  , map: "Mapa"
  , close: "Fechar"
  , mentionedIn: "Citada em"
  , openBeside: "Abrir ao lado"
  , rename: "Renomear"
  , duplicate: "Duplicar"
  , share: "Compartilhar por link"
  , linkCopied: "Link copiado. Quem abrir vê uma cópia desta página e pode guardar nas notas."
  , linkShown: "Não deu para copiar sozinho. Copie o link da barra de endereço."
  , sharedWithYou: "Página compartilhada com você"
  , sharedHint: \cards -> "Isto é uma cópia. Guarde nas suas notas para editar" <> (if cards == 0 then "." else if cards == 1 then " e revisar o cartão." else " e revisar os " <> show cards <> " cartões.")
  , keepCopy: "Guardar nas minhas notas"
  , keeping: "Guardando…"
  , badLink: "Este link está quebrado ou incompleto."
  , opening: "Abrindo a página…"
  , pinToTop: "Fixar no topo"
  , pinToSidebar: "Fixar na lateral"
  , unpin: "Desafixar"
  , remove: "Excluir"
  , removePage: "Excluir página"
  , reallyRemove: "Excluir mesmo"
  , move: "Mover"
  , moveUp: "Para cima"
  , moveDown: "Para baixo"
  , moveOut: "Tirar de dentro"
  , moveIn: "Pôr dentro da página de cima"
  , customize: "Personalizar"
  , runAll: "Rodar tudo"
  , runAllHint: "Roda todos os blocos de código da página, de cima para baixo"
  , color: "Cor"
  , icon: "Ícone"
  , none: "Nenhum"
  , otherEmoji: "Ou cole outro emoji"
  , drawing: "Desenho"
  , cover: "Capa"
  , withCover: "Com capa"
  , withoutCover: "Sem capa"
  , nameTaken: "Já existe uma nota com esse nome."
  , badName: "Nome de página inválido: vazio, longo demais ou com espaço nas pontas."
  , welcome:
      { name: "Comece por aqui"
      , lines:
          [ outer "icone:: 🌸\ncor:: rosa"
          , outer "Esta página é sua. Mude, apague, faça o que quiser."
          , outer "Digite `/` numa linha vazia para ver tudo que dá para inserir"
          , outer "Escreva `[[` para ligar esta página a outra"
          , outer "Marque `#card` numa pergunta e escreva a resposta dentro dela. Ela aparece em Revisar"
          , outer "Quanto é $2^{10}$? #card"
          , inner "$1024$"
          , outer "Para esconder um pedaço da frase, selecione as palavras e toque em Lacuna"
          , outer "A {{mitocôndria}} faz a respiração celular #card"
          , outer "Para treinar como na prova, escreva as alternativas como tarefas e marque a certa"
          , outer "Qual destes biomas só existe no Brasil? #card"
          , inner "TODO Pampa"
          , inner "TODO Pantanal"
          , inner "DONE Caatinga"
          , inner "TODO Mata Atlântica"
          , inner "A Caatinga ocupa perto de 10% do país, quase toda no Nordeste."
          , outer "Estuda para o vestibular? Abra Hoje e monte seu plano. Estuda computação? Abra Computação na lateral"
          ]
      }
  }

en :: Words
en =
  { pages: "Pages"
  , newPage: "New page"
  , pageInside: "New page inside"
  , pageName: "Page name"
  , untitled: "Untitled"
  , optionsFor: \name -> "Options for " <> name
  , newPageIn: \name -> "New page inside " <> name
  , collapse: "Collapse"
  , expand: "Expand"
  , gallery: "Gallery"
  , map: "Map"
  , close: "Close"
  , mentionedIn: "Mentioned in"
  , openBeside: "Open on the side"
  , rename: "Rename"
  , duplicate: "Duplicate"
  , share: "Share by link"
  , linkCopied: "Link copied. Anyone who opens it sees a copy of this page and can keep it."
  , linkShown: "Couldn't copy it for you. Copy the link from the address bar."
  , sharedWithYou: "A page shared with you"
  , sharedHint: \cards -> "This is a copy. Keep it in your notes to edit it" <> (if cards == 0 then "." else if cards == 1 then " and review its card." else " and review its " <> show cards <> " cards.")
  , keepCopy: "Keep in my notes"
  , keeping: "Keeping…"
  , badLink: "This link is broken or incomplete."
  , opening: "Opening the page…"
  , pinToTop: "Pin to top"
  , pinToSidebar: "Pin to sidebar"
  , unpin: "Unpin"
  , remove: "Delete"
  , removePage: "Delete page"
  , reallyRemove: "Yes, delete"
  , move: "Move"
  , moveUp: "Move up"
  , moveDown: "Move down"
  , moveOut: "Move out"
  , moveIn: "Move into the page above"
  , customize: "Customize"
  , runAll: "Run all"
  , runAllHint: "Runs every code block on the page, top to bottom"
  , color: "Color"
  , icon: "Icon"
  , none: "None"
  , otherEmoji: "Or paste another emoji"
  , drawing: "Drawing"
  , cover: "Cover"
  , withCover: "With cover"
  , withoutCover: "No cover"
  , nameTaken: "There's already a page with that name."
  , badName: "Page names can't be empty, too long, or start or end with a space."
  , welcome:
      { name: "Start here"
      , lines:
          [ outer "icone:: 🌸\ncor:: rosa"
          , outer "This page is yours. Change it, delete it, make it your own."
          , outer "Type `/` on an empty line to see everything you can add"
          , outer "Type `[[` to link this page to another one"
          , outer "Tag a question with `#card` and write the answer on the line inside it. It shows up in Review"
          , outer "What is $2^{10}$? #card"
          , inner "$1024$"
          , outer "To hide part of a sentence, select the words and tap Blank"
          , outer "The {{mitochondria}} carry out cellular respiration #card"
          , outer "To practice multiple choice, write the options as tasks and check the right one"
          , outer "Which of these planets has the most moons? #card"
          , inner "TODO Mars"
          , inner "TODO Jupiter"
          , inner "DONE Saturn"
          , inner "TODO Neptune"
          , inner "Saturn has more than 270 known moons, the most of any planet."
          , outer "Ready to learn computing? Open Computing at the top and start the course"
          ]
      }
  }

outer :: String -> { indent :: Number, text :: String }
outer = { indent: 0.0, text: _ }

inner :: String -> { indent :: Number, text :: String }
inner = { indent: 1.0, text: _ }
