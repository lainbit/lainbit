module Lainbit.Words.Landing (Facts, Course, Card, Bank, Stop, Answer, Words, portuguese, english) where

import Prelude

import Data.Array as Array
import Data.Int as Int
import Data.Maybe (Maybe(..))
import Data.String (joinWith)
import Lainbit.Dom.Intl as Intl

type Card = { name :: String, note :: String, summary :: String, track :: String }

type Course =
  { courses :: Int
  , areas :: Int
  , lessons :: Int
  , hours :: Int
  , semesters :: Int
  , stages :: Array Card
  }

type Facts =
  { pt :: Course
  , en :: Course
  , subjects :: Array Card
  , careers :: Array Card
  , careerTopics :: Int
  , careerLessons :: Int
  , topics :: Int
  , questions :: Int
  , entranceQuestions :: Int
  , careerQuestions :: Int
  , enemYears :: Int
  , offers :: Int
  , banks :: Array Bank
  }

type Bank = { name :: String, questions :: Int, first :: Int, last :: Int }

type Answer = { question :: String, answer :: String }

type Stop =
  { tone :: String
  , art :: String
  , title :: String
  , text :: String
  , shot :: Maybe { file :: String, alt :: String }
  }

type Words =
  { tag :: String
  , address :: String
  , title :: String
  , description :: String
  , social :: { image :: String, alt :: String, locale :: String }
  , other :: { name :: String, address :: String, tag :: String }
  , open :: String
  , hero :: { title :: String, mark :: String, lead :: String, start :: String, source :: String, logos :: Boolean }
  , shot :: { file :: String, alt :: String }
  , notes :: { next :: String, finish :: String }
  , trail :: { title :: String, prop :: String, lead :: String, stops :: Array Stop }
  , courses :: Array { title :: String, prop :: String, lead :: String, cards :: Array Card }
  , questions :: { title :: String, list :: Array Answer }
  , closing :: { title :: String, text :: String, start :: String }
  , footer :: { made :: String, source :: String, links :: Array { name :: String, address :: String } }
  }

grouped :: String -> Int -> String
grouped tag amount = Intl.number tag (Int.toNumber amount)

over :: Int -> String
over amount = "mais de " <> show (amount / 50000 * 50) <> " mil"

bank :: Bank -> String
bank { name, questions, first, last } =
  grouped "pt-BR" questions <> " questões " <> (if name == "ENEM" then "do " else "da ") <> name <> " de " <> show first <> " a " <> show last

listed :: Array String -> String
listed items = case Array.unsnoc items of
  Just { init, last } | not (Array.null init) -> joinWith ", " init <> " e " <> last
  _ -> joinWith "" items

portuguese :: Facts -> Words
portuguese facts =
  { tag: "pt-BR"
  , address: "/"
  , title: "lainbit, estudo grátis para ENEM, vestibulares e concursos"
  , description: "Resolva grátis " <> over facts.questions <> " questões de vestibulares e concursos públicos, com gabarito oficial, aulas, cronograma para o ENEM, simulados e revisão."
  , social: { image: "/social/pt.jpg", alt: "lainbit, estude de graça para o ENEM e concursos, com mais de 100 mil questões", locale: "pt_BR" }
  , other: { name: "English", address: "/en", tag: "en" }
  , open: "Abrir o app"
  , hero:
      { title: "Estude para o ENEM e concursos, de graça"
      , mark: "de graça"
      , lead: "Resolva " <> over facts.questions <> " questões de vestibulares e concursos públicos, com gabarito oficial. O que você errar vira revisão com um toque. Sem cadastro, sem anúncio e com código aberto."
      , start: "Começar a estudar"
      , source: "Ver o código-fonte"
      , logos: true
      }
  , shot: { file: "/shots/today.webp", alt: "Tela Hoje com as três tarefas do dia, redação, linguagens e matemática" }
  , notes:
      { next: "O que estudar hoje, do tamanho do seu dia"
      , finish: "Um toque e a tarefa está feita"
      }
  , trail:
      { title: "Do primeiro dia até a prova"
      , prop: "/props/clock.webp"
      , lead: "Cinco paradas, e o lainbit cuida da ordem."
      , stops:
          [ { tone: "blue"
            , art: "/art/journal.webp"
            , title: "Monte o plano do vestibular"
            , text: "Escolha a prova, a data e quanto tempo tem em cada dia. O lainbit distribui os " <> show facts.topics <> " assuntos até a prova e mostra quando você termina tudo."
            , shot: Just { file: "/shots/week.webp", alt: "Semana com os assuntos de cada dia e a data em que tudo termina" }
            }
          , { tone: "yellow"
            , art: "/art/sheet.webp"
            , title: "Resolva questões de verdade"
            , text: "São " <> grouped "pt-BR" facts.careerQuestions <> " questões de concursos e " <> grouped "pt-BR" facts.entranceQuestions <> " do ENEM, da Fuvest e da Unicamp, todas com o gabarito oficial."
            , shot: Just { file: "/shots/questions.webp", alt: "Questões do ENEM filtradas por área e ano" }
            }
          , { tone: "coral"
            , art: "/art/Writing.webp"
            , title: "Escreva uma redação por semana"
            , text: "Temas que já caíram no ENEM e na Fuvest, com uma hora no relógio. Antes de começar, o app ajuda você a montar a tese e a proposta de intervenção."
            , shot: Nothing
            }
          , { tone: "purple"
            , art: "/art/alarm.webp"
            , title: "Veja onde sua nota passa"
            , text: "Faça um simulado com o relógio correndo e compare sua nota com o corte de " <> grouped "pt-BR" facts.offers <> " cursos do Sisu, já com os pesos de cada um."
            , shot: Just { file: "/shots/sisu.webp", alt: "Busca de cursos de medicina no Sisu com a nota de corte de cada um" }
            }
          , { tone: "green"
            , art: "/art/cards.webp"
            , title: "Revise antes de esquecer"
            , text: "Errou uma questão? Ela vira um cartão que volta na hora certa, e alguns minutos por dia seguram o que você aprendeu."
            , shot: Nothing
            }
          ]
      }
  , courses:
      [ { title: "Todas as matérias do ENEM"
        , prop: "/props/globe.webp"
        , lead: show facts.topics <> " assuntos com o que cai na prova. Marque o que você já sabe e o plano pula."
        , cards: facts.subjects
        }
      , { title: grouped "pt-BR" facts.careerQuestions <> " questões de concursos públicos"
        , prop: "/props/CivilService.webp"
        , lead: "Todas com gabarito oficial, mais " <> show facts.careerTopics <> " disciplinas com " <> grouped "pt-BR" facts.careerLessons <> " aulas gratuitas. Comece pelas básicas e siga para a sua carreira."
        , cards: facts.careers
        }
      ]
  , questions:
      { title: "Perguntas frequentes"
      , list:
          [ { question: "O lainbit é grátis mesmo?"
            , answer: "Sim. Não tem plano pago, anúncio nem cadastro. As questões vêm de provas públicas e o código é aberto."
            }
          , { question: "Como montar um cronograma de estudos para o ENEM?"
            , answer: "Escolha a prova, a data e quanto tempo você tem em cada dia da semana. O lainbit distribui os " <> show facts.topics <> " assuntos até a prova, alterna as matérias e traz de volta o que você já estudou na hora de revisar."
            }
          , { question: "Tem questões do ENEM com gabarito?"
            , answer: "Tem " <> listed (facts.banks <#> bank) <> ", todas com o gabarito oficial. Dá para filtrar por ano, área e assunto, e o que você errar vira cartão de revisão."
            }
          , { question: "Serve para concurso público?"
            , answer: "Sim. São " <> show facts.careerTopics <> " disciplinas, das básicas às de tribunais, polícia, área fiscal, bancos e INSS, com aulas gratuitas e " <> grouped "pt-BR" facts.careerQuestions <> " questões de provas com o gabarito oficial. O cronograma automático, por enquanto, é só para vestibulares."
            }
          , { question: "Como saber se minha nota passa no Sisu?"
            , answer: "Faça um simulado no app ou digite suas notas. O lainbit compara com a nota de corte de " <> grouped "pt-BR" facts.offers <> " cursos da chamada regular do Sisu 2026, já com os pesos de cada curso."
            }
          , { question: "Serve para a Fuvest e a Unicamp?"
            , answer: "Sim. O plano aceita mais de uma prova, e o banco tem as questões da primeira fase da Fuvest e da Unicamp, além de temas de redação da Fuvest."
            }
          , { question: "Preciso criar conta?"
            , answer: "Não. Seu plano e suas anotações ficam salvos no seu navegador e podem ser baixados em Markdown quando quiser."
            }
          ]
      }
  , closing:
      { title: "Comece a estudar hoje"
      , text: "Escolha o ENEM, um vestibular ou um concurso e comece agora, sem criar conta."
      , start: "Começar a estudar"
      }
  , footer: { made: "Feito com provas e aulas gratuitas.", source: "Código no GitHub", links: [ { name: "Notas de corte do Sisu", address: "/sisu" } ] }
  }

english :: Facts -> Words
english facts =
  { tag: "en"
  , address: "/en"
  , title: "lainbit, a free online computer science degree"
  , description: "Learn computer science for free with " <> show facts.en.courses <> " full university courses from MIT, Harvard, Berkeley and more, in the order a degree teaches them."
  , social: { image: "/social/en.jpg", alt: "lainbit, a computer science degree at your own pace", locale: "en_US" }
  , other: { name: "Português", address: "/?lang=pt", tag: "pt-BR" }
  , open: "Open the app"
  , hero:
      { title: "A computer science degree, at your own pace"
      , mark: "your own pace"
      , lead: "Complete free university courses, in the order a degree would teach them. Free, no sign up and open source."
      , start: "Start studying"
      , source: "See the source code"
      , logos: false
      }
  , shot: { file: "/shots/course.webp", alt: "Course page with semesters, the next lecture and a finish date" }
  , notes:
      { next: "The next lecture is always one click away"
      , finish: "Say how many hours you have each week and see when you finish"
      }
  , trail:
      { title: "From the first lecture to the last"
      , prop: "/props/clock.webp"
      , lead: "Four stops, and lainbit keeps the order."
      , stops:
          [ { tone: "blue"
            , art: "/art/journal.webp"
            , title: "See the whole map"
            , text: "Computing split into " <> show facts.en.areas <> " areas, with disciplines in course order. Electives wait until you feel like it."
            , shot: Just { file: "/shots/areas.webp", alt: "Areas of computing, each with its map of disciplines" }
            }
          , { tone: "coral"
            , art: "/art/Writing.webp"
            , title: "Watch and take notes beside it"
            , text: "Each discipline follows one full course, from the first lecture to the last. Write while you watch, stamped with the minute."
            , shot: Just { file: "/shots/discipline.webp", alt: "Data structures discipline with modules, goals and lectures" }
            }
          , { tone: "purple"
            , art: "/art/cards.webp"
            , title: "Review before you forget"
            , text: "Whatever is worth remembering becomes a card. Each one comes back at the right time, and a few minutes a day keep what you learned."
            , shot: Nothing
            }
          , { tone: "green"
            , art: "/art/alarm.webp"
            , title: "Know when you finish"
            , text: "Say how many hours you have each week and the app shows the date you finish all " <> show facts.en.semesters <> " semesters."
            , shot: Nothing
            }
          ]
      }
  , courses:
      [ { title: "From your first program to distributed systems"
        , prop: "/props/Functional.webp"
        , lead: "Full lecture series from MIT, Harvard, UC Berkeley, Carnegie Mellon, ETH Zurich and more, free to watch."
        , cards: facts.en.stages
        }
      ]
  , questions:
      { title: "Questions"
      , list:
          [ { question: "Is it really free?"
            , answer: "Yes. Every lecture is free to watch, and there is no paid plan, no ads and no sign up."
            }
          , { question: "Where do the lectures come from?"
            , answer: "Full lecture series recorded at MIT, Harvard, UC Berkeley, Carnegie Mellon, ETH Zurich and other universities, published openly by them."
            }
          , { question: "How long does the course take?"
            , answer: "About " <> grouped "en" facts.en.hours <> " hours of video in " <> show facts.en.courses <> " disciplines over " <> show facts.en.semesters <> " semesters. Say how many hours you have each week and the app shows when you finish."
            }
          , { question: "Do I get a diploma?"
            , answer: "No. The course follows the order and depth of a degree so you learn the material for real, but it does not grant a diploma."
            }
          , { question: "Do I need an account?"
            , answer: "No. Your notes are saved in your browser and you can download them as Markdown whenever you like."
            }
          ]
      }
  , closing:
      { title: "Start with the first lecture today"
      , text: "It takes less than a minute."
      , start: "Open lainbit"
      }
  , footer: { made: "Made from free university lectures.", source: "Code on GitHub", links: [] }
  }
