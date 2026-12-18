module Lainbit.Words.Landing (Facts, Course, Card, Bank, Figure, Picture(..), Step, Extra, Answer, Words, portuguese, english) where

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
  , topics :: Int
  , questions :: Int
  , enemYears :: Int
  , offers :: Int
  , banks :: Array Bank
  }

type Bank = { name :: String, questions :: Int, first :: Int, last :: Int }

type Answer = { question :: String, answer :: String }

type Figure = { value :: String, label :: String }

data Picture
  = Screen { file :: String, alt :: String }
  | Sticker { art :: String, tone :: String }

type Step = { title :: String, text :: String, picture :: Picture }

type Extra = { title :: String, text :: String, art :: String, tone :: String }

type Words =
  { tag :: String
  , address :: String
  , title :: String
  , description :: String
  , social :: { image :: String, alt :: String, locale :: String }
  , other :: { name :: String, address :: String, tag :: String }
  , open :: String
  , hero :: { badge :: String, title :: String, mark :: String, lead :: String, start :: String, source :: String, logos :: Boolean }
  , shot :: { file :: String, alt :: String }
  , notes :: { next :: String, finish :: String }
  , figures :: Array Figure
  , steps :: { title :: String, list :: Array Step }
  , course :: { title :: String, lead :: String, cards :: Array Card }
  , extras :: Array Extra
  , questions :: { title :: String, list :: Array Answer }
  , closing :: { title :: String, text :: String, start :: String }
  , footer :: { made :: String, source :: String, links :: Array { name :: String, address :: String } }
  }

grouped :: String -> Int -> String
grouped tag amount = Intl.number tag (Int.toNumber amount)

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
  , title: "lainbit, cronograma de estudos grátis para ENEM e vestibulares"
  , description: "Cronograma de estudos grátis para o ENEM e vestibulares, com " <> grouped "pt-BR" facts.questions <> " questões com gabarito oficial, simulados, redação e notas de corte do Sisu. Sem cadastro."
  , social: { image: "/social/pt.jpg", alt: "lainbit, seu plano de estudos para o ENEM, de graça", locale: "pt_BR" }
  , other: { name: "English", address: "/en", tag: "en" }
  , open: "Abrir o app"
  , hero:
      { badge: "Grátis e de código aberto"
      , title: "Seu plano de estudos para o ENEM, de graça"
      , mark: "de graça"
      , lead: "Diga quanto tempo você tem por dia e o lainbit monta seu cronograma, com questões de provas de verdade, redação, simulados e revisão. Sem cadastro."
      , start: "Montar meu plano"
      , source: "Ver o código"
      , logos: true
      }
  , shot: { file: "/shots/today.webp", alt: "Tela Hoje com as três tarefas do dia, redação, linguagens e matemática" }
  , notes:
      { next: "O que estudar hoje, do tamanho do seu dia"
      , finish: "Um toque e a tarefa está feita"
      }
  , figures:
      [ { value: grouped "pt-BR" facts.questions, label: "questões de provas" }
      , { value: show facts.enemYears, label: "anos de ENEM" }
      , { value: show facts.topics, label: "assuntos" }
      , { value: grouped "pt-BR" facts.offers, label: "cursos no Sisu" }
      ]
  , steps:
      { title: "Como funciona"
      , list:
          [ { title: "Um plano que cabe na sua semana"
            , text: "Escolha a prova, a data e quanto tempo tem em cada dia. O lainbit distribui os " <> show facts.topics <> " assuntos até a prova e mostra quando você termina tudo."
            , picture: Screen { file: "/shots/week.webp", alt: "Semana com os assuntos de cada dia e a data em que tudo termina" }
            }
          , { title: "Questões de verdade, com gabarito oficial"
            , text: grouped "pt-BR" facts.questions <> " questões do ENEM, da Fuvest e da Unicamp, por ano, área e assunto. Errou? Vira cartão de revisão com um toque."
            , picture: Screen { file: "/shots/questions.webp", alt: "Questões do ENEM filtradas por área e ano" }
            }
          , { title: "Redação toda semana"
            , text: "Escreva sobre temas que já caíram no ENEM e na Fuvest, com uma hora no relógio. Antes de começar, o app ajuda você a montar a tese e a proposta de intervenção."
            , picture: Sticker { art: "/art/Writing.webp", tone: "coral" }
            }
          , { title: "Veja onde sua nota passa"
            , text: "Faça um simulado com o relógio correndo e compare sua nota com as notas de corte de " <> grouped "pt-BR" facts.offers <> " cursos do Sisu, já com os pesos de cada um."
            , picture: Screen { file: "/shots/sisu.webp", alt: "Busca de cursos de medicina no Sisu com a nota de corte de cada um" }
            }
          ]
      }
  , course:
      { title: "Todas as matérias do ENEM"
      , lead: show facts.topics <> " assuntos com o que cai na prova. Marque o que você já sabe e o plano pula."
      , cards: facts.subjects
      }
  , extras:
      [ { title: "Seu caderno fica com você"
        , text: "Não precisa criar conta. Tudo fica salvo no seu navegador e pode ser baixado em Markdown quando quiser."
        , art: "/art/parcel.webp"
        , tone: "orange"
        }
      , { title: "E computação também"
        , text: "Depois do vestibular, um curso completo de computação com " <> show facts.pt.courses <> " disciplinas de aulas gratuitas de universidades."
        , art: "/art/Algorithms.webp"
        , tone: "purple"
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
      , text: "Montar seu plano leva menos de um minuto."
      , start: "Montar meu plano"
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
      { badge: "Free and open source"
      , title: "A computer science degree, at your own pace"
      , mark: "your own pace"
      , lead: "Complete free university courses, in the order a degree would teach them. No sign up and nothing to pay."
      , start: "Start studying"
      , source: "See the code"
      , logos: false
      }
  , shot: { file: "/shots/course.webp", alt: "Course page with semesters, the next lecture and a finish date" }
  , notes:
      { next: "The next lecture is always one click away"
      , finish: "Say how many hours you have each week and see when you finish"
      }
  , figures:
      [ { value: show facts.en.courses, label: "disciplines" }
      , { value: grouped "en" facts.en.lessons, label: "lectures" }
      , { value: grouped "en" facts.en.hours, label: "hours of video" }
      , { value: show facts.en.semesters, label: "semesters" }
      ]
  , steps:
      { title: "How it works"
      , list:
          [ { title: "See the whole map"
            , text: "Computing split into " <> show facts.en.areas <> " areas, with disciplines in course order. Electives wait until you feel like it."
            , picture: Screen { file: "/shots/areas.webp", alt: "Areas of computing, each with its map of disciplines" }
            }
          , { title: "Watch and take notes beside it"
            , text: "Each discipline follows one full course, from the first lecture to the last. Write while you watch, stamped with the minute, and check off the goals of each module."
            , picture: Screen { file: "/shots/discipline.webp", alt: "Data structures discipline with modules, goals and lectures" }
            }
          , { title: "Review before you forget"
            , text: "Whatever is worth remembering becomes a card. Each one comes back at the right time, and a few minutes a day keep what you learned."
            , picture: Sticker { art: "/art/cards.webp", tone: "purple" }
            }
          ]
      }
  , course:
      { title: "From your first program to distributed systems"
      , lead: "Full lecture series from MIT, Harvard, UC Berkeley, Carnegie Mellon, ETH Zurich and more, free to watch."
      , cards: facts.en.stages
      }
  , extras:
      [ { title: "Your notebook stays with you"
        , text: "No account needed. Everything is saved in your browser, and you can download it as Markdown whenever you like."
        , art: "/art/parcel.webp"
        , tone: "orange"
        }
      , { title: "Open from end to end"
        , text: "Every lecture is free to watch, and the whole app is open source on GitHub."
        , art: "/art/Software.webp"
        , tone: "sand"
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
