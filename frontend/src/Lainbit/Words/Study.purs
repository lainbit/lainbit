module Lainbit.Words.Study (Words, words) where

import Prelude

import Data.Array as Array
import Data.Maybe (fromMaybe)
import Lainbit.Language (count, pick)

type Words =
  { loading :: String
  , computing :: String
  , close :: String
  , outOf :: Int -> Int -> String
  , status :: { locked :: String, available :: String, learning :: String, learned :: String }
  , errors :: { roadmap :: String, cardGone :: String, cantUndo :: String, noTopic :: String }
  , path ::
      { state :: { learned :: String, learning :: String, available :: String, later :: String, after :: String -> String }
      , remaining :: String -> String
      , pace :: String
      , perWeek :: Int -> String
      , finishIn :: String -> String
      , month :: { month :: Int, year :: Int } -> String
      , electives :: Int -> String
      , allAreas :: String
      , or :: String
      , pickProject :: String
      , watch :: Int -> String -> String
      , resume :: Int -> String -> String
      , openSubject :: String
      , finished :: Int -> String
      , current :: { number :: Int, name :: String, learned :: Int, total :: Int } -> String
      , welcome :: { subjects :: Int, semesters :: Int } -> String
      , continue :: String -> String
      , startWith :: String -> String
      , semester :: Int -> String
      }
  , topic ::
      { notes :: String
      , write :: String
      , addNote :: String
      , openNote :: String
      , photo :: String
      , tip :: String
      , hideTip :: String
      , speak :: String
      , project :: String
      , before :: String
      , after :: String
      , practice :: String
      , answer :: Int -> String
      , books :: String
      , reading :: String
      , amazon :: String
      , free :: String
      , watch :: String
      , resume :: String
      , studyAgain :: String
      , markLearned :: String
      , restart :: String
      , start :: String
      , known :: String
      }
  , trail ::
      { areas :: String
      , lead :: Int -> String
      , learned :: Int -> Int -> String
      , subjects :: { total :: Int, optional :: Int } -> String
      , open :: String
      , elective :: String
      , easierAfter :: String
      , teacher :: String -> String
      , anyTeacher :: String
      }
  , room ::
      { prefer :: String -> String
      , unprefer :: String -> String
      , notes :: String
      , back :: String
      , pause :: String
      , play :: String
      , stampHint :: String
      , stamp :: String
      , lectures :: String -> String
      , next :: String
      , finish :: String
      , blocked :: String
      , stuck :: String
      , retry :: String
      , youtube :: String
      , lost :: String
      , subjects :: String
      , course :: String
      }
  , lectures ::
      { stoppedAt :: String -> String
      , howWas :: String -> String
      , watched :: String
      , skipped :: String
      , unhelpful :: String
      , unmark :: String
      }
  , parts :: { lectures :: String, more :: String, practice :: String, fewer :: String, all :: Int -> String, count :: Int -> String }
  , areas :: { course :: String, areas :: String, projects :: String, done :: Int -> Int -> String }
  , projects ::
      { title :: String
      , lead :: String
      , leadDone :: Int -> Int -> String
      , ready :: String
      , readyNote :: String
      , done :: String
      , doneNote :: String
      , later :: Int -> String
      }
  , overview ::
      { level :: Int -> Int -> String
      , streak :: Int -> String
      , startTopic :: String -> String
      , todo :: String
      , cardsTitle :: String
      , cardsWaiting :: Int -> String
      , planTitle :: String
      , planDone :: Int -> Int -> String
      , nextTitle :: String
      , practiceTitle :: String -> String
      , practiceLine :: Int -> Int -> String
      , allDone :: String
      , toward :: String
      , daysLeft :: Int -> String
      , untilExam :: String -> String -> String
      , examToday :: String -> String
      , examTomorrow :: String -> String
      , paceDone :: String
      , paceBy :: String -> String
      , paceShort :: Int -> String
      , paceLong :: String
      , noDate :: String
      , noPlan :: String
      , setDate :: String
      , makePlan :: String
      , syllabus :: Int -> Int -> String
      , week :: String
      , weekDays :: Int -> String
      , versus :: Int -> String
      , dayLetters :: Array String
      , activity :: Int -> String
      , memory :: String
      , retention :: String
      , noRetention :: String
      , tally :: Int -> Int -> String
      , unseen :: String
      , young :: String
      , mature :: String
      , forecast :: String
      , today :: String
      , inDays :: Int -> String
      , cardsOn :: String -> Int -> String
      , questions :: String
      , hitRate :: Int -> String
      , lastMock :: String
      , essays :: String
      , focusOn :: String
      , hits :: Int -> Int -> String
      , days :: String
      , studied :: Int -> String
      , weekdays :: Array String
      , months :: Array String
      , less :: String
      , more :: String
      }
  }

words :: Words
words = pick { pt, en }

named :: Array String -> Int -> String
named names index = fromMaybe "" (Array.index names index)

pt :: Words
pt =
  { loading: "Carregando..."
  , computing: "Computação"
  , close: "Fechar"
  , outOf: \done total -> show done <> " de " <> show total
  , status: { locked: "Bloqueado", available: "Liberado", learning: "Estudando", learned: "Aprendido" }
  , errors:
      { roadmap: "A trilha não carregou. Confira a internet e recarregue a página."
      , cardGone: "Esse cartão não existe mais nas suas notas."
      , cantUndo: "Não dá mais para desfazer essa resposta."
      , noTopic: "Esse tópico não existe."
      }
  , path:
      { state: { learned: "aprendido", learning: "estudando", available: "liberado", later: "mais adiante", after: \title -> "depois de " <> title }
      , remaining: \hours -> "Faltam " <> hours <> " de aula. Estudando "
      , pace: "Horas de estudo por semana"
      , perWeek: \hours -> show hours <> " h por semana"
      , finishIn: \month -> ", você termina o curso em " <> month <> "."
      , month: \{ month, year } -> named [ "janeiro", "fevereiro", "março", "abril", "maio", "junho", "julho", "agosto", "setembro", "outubro", "novembro", "dezembro" ] month <> " de " <> show year
      , electives: \amount -> "Além do curso, há " <> show amount <> " disciplinas optativas para quando der vontade. "
      , allAreas: "Ver todas as áreas"
      , or: " ou "
      , pickProject: "escolher um projeto"
      , watch: \number title -> "Assistir a aula " <> show number <> " de " <> title
      , resume: \number title -> "Continuar a aula " <> show number <> " de " <> title
      , openSubject: "Ver a disciplina"
      , finished: \semesters -> "Você terminou os " <> show semesters <> " semestres. Agora é escolher as optativas e aprofundar."
      , current: \{ number, name, learned, total } -> "Você está no " <> show number <> "º semestre, " <> name <> ". " <> show learned <> " de " <> show total <> " disciplinas concluídas."
      , welcome: \{ subjects, semesters } -> "Um curso completo para estudar sozinho: " <> show subjects <> " disciplinas em " <> show semesters <> " semestres, cada uma com aulas inteiras de universidade, de graça. Nunca programou? Comece pela primeira."
      , continue: \title -> "Continuar " <> title
      , startWith: \title -> "Começar por " <> title
      , semester: \number -> show number <> "º semestre"
      }
  , topic:
      { notes: "Suas notas"
      , write: "Escrever"
      , addNote: "Anotar"
      , openNote: "Ver nota"
      , photo: "Foto do caderno"
      , tip: "Toque em um item para anotar nele. Vale texto, foto do caderno ou áudio."
      , hideTip: "Esconder aviso"
      , speak: "Gravar áudio"
      , project: "Projeto"
      , before: "Antes deste"
      , after: "Depois deste"
      , practice: "Questões deste tópico"
      , answer: \amount -> if amount == 1 then "Responder 1 questão de prova anterior" else "Responder " <> show amount <> " questões de provas anteriores"
      , books: "Livros"
      , reading: "Para ler"
      , amazon: "Procurar na Amazon"
      , free: "Ler grátis"
      , watch: "Assistir"
      , resume: "Continuar a aula"
      , studyAgain: "Voltar a estudar"
      , markLearned: "Marcar como aprendido"
      , restart: "Recomeçar"
      , start: "Começar a estudar"
      , known: "Já sei isso"
      }
  , trail:
      { areas: "Áreas"
      , lead: \amount -> "A computação inteira em " <> show amount <> " áreas. Os números são a ordem do curso; as optativas esperam até dar vontade."
      , learned: \learned total -> show learned <> " de " <> show total <> " aprendidos"
      , subjects: \{ total, optional } ->
          if optional == total then counted total "disciplina optativa" "disciplinas optativas"
          else if optional == 0 then counted total "disciplina" "disciplinas"
          else counted total "disciplina" "disciplinas" <> ", " <> counted optional "optativa" "optativas"
      , open: "Abrir com notas"
      , elective: "optativa"
      , easierAfter: "Fica mais fácil depois de "
      , teacher: \track -> "Professor preferido em " <> track
      , anyTeacher: "Qualquer professor"
      }
  , room:
      { prefer: \teacher -> "Preferir " <> teacher <> " nesta matéria"
      , unprefer: \teacher -> "Não preferir mais " <> teacher <> " nesta matéria"
      , notes: "Notas"
      , back: "Voltar 10 segundos (Alt+J)"
      , pause: "Pausar (Alt+K)"
      , play: "Tocar (Alt+K)"
      , stampHint: "Anotar neste minuto da aula (Alt+M)"
      , stamp: "Anotar neste minuto"
      , lectures: \title -> "Aulas de " <> title
      , next: "Próxima: "
      , finish: "Concluir "
      , blocked: "Esse vídeo não deixa assistir por aqui."
      , stuck: "O vídeo travou."
      , retry: "Tentar de novo"
      , youtube: "Abrir no YouTube"
      , lost: "Não achei essa aula"
      , subjects: "Ver as matérias"
      , course: "Ver o curso"
      }
  , lectures:
      { stoppedAt: \time -> ", parou em " <> time
      , howWas: \title -> "Como foi a aula: " <> title
      , watched: "Assisti"
      , skipped: "Não precisei"
      , unhelpful: "Não ajudou"
      , unmark: "Desmarcar"
      }
  , parts: { lectures: "Aulas", more: "Mais aulas", practice: "Na prática", fewer: "Ver só as próximas", all: \total -> "Ver todas as " <> show total <> " aulas", count: \total -> show total <> (if total == 1 then " aula" else " aulas") }
  , areas:
      { course: "Curso"
      , areas: "Áreas"
      , projects: "Projetos"
      , done: \learned total -> show learned <> " de " <> show total <> " disciplinas do curso concluídas"
      }
  , projects:
      { title: "Projetos"
      , lead: "Cada disciplina termina com algo para construir. Feitos, eles viram o seu portfólio."
      , leadDone: \done total -> show done <> " de " <> show total <> " projetos prontos para mostrar. Cada disciplina termina com algo para construir."
      , ready: "Dá para fazer agora"
      , readyNote: "As disciplinas que você está cursando ou que já estão liberadas."
      , done: "Feitos"
      , doneNote: "Cada um destes já pode ir para o seu portfólio."
      , later: \amount -> "Mais adiante (" <> show amount <> ")"
      }
  , overview:
      { level: \level left -> "Nível " <> show level <> ". Faltam " <> show left <> " XP para o próximo."
      , streak: case _ of
          0 -> "Comece hoje"
          1 -> "1 dia seguido"
          days -> show days <> " dias seguidos"
      , startTopic: \title -> "Estudar " <> title
      , todo: "Para hoje"
      , cardsTitle: "Revisar cartões"
      , cardsWaiting: \amount -> counted amount "cartão esperando" "cartões esperando"
      , planTitle: "Plano do vestibular"
      , planDone: \done total -> show done <> " de " <> show total <> " feitas"
      , nextTitle: "Próximo assunto"
      , practiceTitle: \title -> "Treinar " <> title
      , practiceLine: \right total -> "Você acertou " <> show right <> " de " <> show total
      , allDone: "Nada pendente por hoje. Bom descanso."
      , toward: "Rumo à prova"
      , daysLeft: \amount -> if amount == 1 then "dia" else "dias"
      , untilExam: \name date -> "até o " <> name <> ", em " <> date
      , examToday: \name -> "O " <> name <> " é hoje. Boa prova."
      , examTomorrow: \name -> "O " <> name <> " é amanhã."
      , paceDone: "Você já passou por todos os assuntos. Agora é revisar e treinar."
      , paceBy: \date -> "Nesse ritmo, você vê todos os assuntos até " <> date <> "."
      , paceShort: \left -> counted left "assunto ficaria" "assuntos ficariam" <> " de fora até a prova. Um pouco mais de tempo por dia resolve."
      , paceLong: "Com esse tempo por dia, o conteúdo passa de dois anos."
      , noDate: "Coloque a data da prova para ver quantos dias faltam."
      , noPlan: "Monte seu plano para ver quanto falta até a prova."
      , setDate: "Colocar a data"
      , makePlan: "Montar o plano"
      , syllabus: \done total -> show done <> " de " <> show total <> " assuntos aprendidos"
      , week: "Esta semana"
      , weekDays: \days -> show days <> " de 7 dias"
      , versus: case _ of
          0 -> "igual à semana passada"
          n | n > 0 -> show n <> " a mais que a semana passada"
          n -> show (negate n) <> " a menos que a semana passada"
      , dayLetters: [ "S", "T", "Q", "Q", "S", "S", "D" ]
      , activity: case _ of
          0 -> "sem atividade"
          1 -> "1 atividade"
          n -> show n <> " atividades"
      , memory: "Sua memória"
      , retention: "de chance de lembrar hoje"
      , noRetention: "Revise alguns cartões para ver quanto você lembra."
      , tally: \reviews lapses -> counted reviews "revisão feita" "revisões feitas" <> ", " <> counted lapses "esquecimento" "esquecimentos"
      , unseen: "Novos"
      , young: "Fixando"
      , mature: "Firmes"
      , forecast: "Próximas 2 semanas"
      , today: "hoje"
      , inDays: case _ of
          1 -> "amanhã"
          n -> "em " <> show n <> " dias"
      , cardsOn: \when amount -> when <> ": " <> counted amount "cartão" "cartões"
      , questions: "Questões"
      , hitRate: \total -> "de acerto em " <> counted total "questão" "questões"
      , lastMock: "Último simulado"
      , essays: "Média na redação"
      , focusOn: "Onde você mais erra"
      , hits: \right total -> show right <> " de " <> show total
      , days: "Seus dias de estudo"
      , studied: \days -> (if days == 1 then "1 dia estudado" else show days <> " dias estudados") <> " nos últimos 6 meses"
      , weekdays: [ "", "seg", "", "qua", "", "sex", "" ]
      , months: [ "jan", "fev", "mar", "abr", "mai", "jun", "jul", "ago", "set", "out", "nov", "dez" ]
      , less: "Menos"
      , more: "Mais"
      }
  }
  where
  counted total one many = show total <> " " <> if total == 1 then one else many

en :: Words
en =
  { loading: "Loading..."
  , computing: "Computing"
  , close: "Close"
  , outOf: \done total -> show done <> " of " <> show total
  , status: { locked: "Locked", available: "Unlocked", learning: "Studying", learned: "Learned" }
  , errors:
      { roadmap: "The course didn't load. Check your connection and reload the page."
      , cardGone: "This card isn't in your notes anymore."
      , cantUndo: "This answer can't be undone anymore."
      , noTopic: "This topic doesn't exist."
      }
  , path:
      { state: { learned: "learned", learning: "studying", available: "unlocked", later: "coming later", after: \title -> "after " <> title }
      , remaining: \hours -> "You have " <> hours <> " of lectures left. Studying "
      , pace: "Study hours per week"
      , perWeek: \hours -> show hours <> " h a week"
      , finishIn: \month -> ", you'll finish the course in " <> month <> "."
      , month: \{ month, year } -> named [ "January", "February", "March", "April", "May", "June", "July", "August", "September", "October", "November", "December" ] month <> " " <> show year
      , electives: \amount -> "Beyond the course, there " <> (if amount == 1 then "is " else "are ") <> count amount "elective" "electives" <> " for whenever you feel like it. "
      , allAreas: "See all areas"
      , or: " or "
      , pickProject: "pick a project"
      , watch: \number title -> "Watch lecture " <> show number <> " of " <> title
      , resume: \number title -> "Resume lecture " <> show number <> " of " <> title
      , openSubject: "Open the subject"
      , finished: \semesters -> "You finished all " <> show semesters <> " semesters. Now pick some electives and go deeper."
      , current: \{ number, name, learned, total } -> "You're in semester " <> show number <> ", " <> name <> ". " <> show learned <> " of " <> count total "subject" "subjects" <> " done."
      , welcome: \{ subjects, semesters } -> "A complete course to study on your own: " <> count subjects "subject" "subjects" <> " over " <> count semesters "semester" "semesters" <> ", each with full university lectures, for free. Never programmed before? Start with the first one."
      , continue: \title -> "Continue " <> title
      , startWith: \title -> "Start with " <> title
      , semester: \number -> "Semester " <> show number
      }
  , topic:
      { notes: "Your notes"
      , write: "Write"
      , addNote: "Add note"
      , openNote: "See note"
      , photo: "Notebook photo"
      , tip: "Tap an item to take notes inside it. Text, a notebook photo or audio."
      , hideTip: "Hide this tip"
      , speak: "Record audio"
      , project: "Project"
      , before: "Before this one"
      , after: "After this one"
      , practice: "Questions on this topic"
      , answer: \amount -> if amount == 1 then "Answer 1 past exam question" else "Answer " <> show amount <> " past exam questions"
      , books: "Books"
      , reading: "Further reading"
      , amazon: "Find on Amazon"
      , free: "Read for free"
      , watch: "Watch"
      , resume: "Resume lecture"
      , studyAgain: "Study again"
      , markLearned: "Mark as learned"
      , restart: "Start over"
      , start: "Start studying"
      , known: "I already know this"
      }
  , trail:
      { areas: "Areas"
      , lead: \amount -> "All of computing in " <> count amount "area" "areas" <> ". The numbers follow the course order; electives wait until you feel like it."
      , learned: \learned total -> show learned <> " of " <> show total <> " learned"
      , subjects: \{ total, optional } ->
          if optional == total then count total "elective" "electives"
          else if optional == 0 then count total "subject" "subjects"
          else count total "subject" "subjects" <> ", " <> count optional "elective" "electives"
      , open: "Open with notes"
      , elective: "elective"
      , easierAfter: "Easier after "
      , teacher: \track -> "Preferred teacher for " <> track
      , anyTeacher: "Any teacher"
      }
  , room:
      { prefer: \teacher -> "Prefer " <> teacher <> " for this subject"
      , unprefer: \teacher -> "Stop preferring " <> teacher <> " for this subject"
      , notes: "Notes"
      , back: "Back 10 seconds (Alt+J)"
      , pause: "Pause (Alt+K)"
      , play: "Play (Alt+K)"
      , stampHint: "Note this moment of the lecture (Alt+M)"
      , stamp: "Note this moment"
      , lectures: \title -> "Lectures in " <> title
      , next: "Next: "
      , finish: "Finish "
      , blocked: "This video can't be played here."
      , stuck: "The video got stuck."
      , retry: "Try again"
      , youtube: "Open on YouTube"
      , lost: "Couldn't find this lecture"
      , subjects: "See the subjects"
      , course: "See the course"
      }
  , lectures:
      { stoppedAt: \time -> ", stopped at " <> time
      , howWas: \title -> "How was this lecture: " <> title
      , watched: "Watched"
      , skipped: "Didn't need it"
      , unhelpful: "Didn't help"
      , unmark: "Unmark"
      }
  , parts: { lectures: "Lectures", more: "More lectures", practice: "In practice", fewer: "Show only the next ones", all: \total -> "Show all " <> show total <> " lectures", count: \total -> show total <> (if total == 1 then " lecture" else " lectures") }
  , areas:
      { course: "Course"
      , areas: "Areas"
      , projects: "Projects"
      , done: \learned total -> show learned <> " of " <> show total <> " course subjects done"
      }
  , projects:
      { title: "Projects"
      , lead: "Every subject ends with something to build. Once they're done, they become your portfolio."
      , leadDone: \done total -> show done <> " of " <> count total "project" "projects" <> " ready to show. Every subject ends with something to build."
      , ready: "Ready to build now"
      , readyNote: "Subjects you're taking or have already unlocked."
      , done: "Done"
      , doneNote: "Each of these is ready for your portfolio."
      , later: \amount -> "Coming later (" <> show amount <> ")"
      }
  , overview:
      { level: \level left -> "Level " <> show level <> ". " <> show left <> " XP to the next one."
      , streak: case _ of
          0 -> "Start today"
          days -> show days <> "-day streak"
      , startTopic: \title -> "Study " <> title
      , todo: "For today"
      , cardsTitle: "Review cards"
      , cardsWaiting: \amount -> count amount "card waiting" "cards waiting"
      , planTitle: "Exam plan"
      , planDone: \done total -> show done <> " of " <> show total <> " done"
      , nextTitle: "Next topic"
      , practiceTitle: \title -> "Practice " <> title
      , practiceLine: \right total -> "You got " <> show right <> " of " <> show total <> " right"
      , allDone: "Nothing left for today. Rest well."
      , toward: "Toward the exam"
      , daysLeft: \amount -> if amount == 1 then "day" else "days"
      , untilExam: \name date -> "until " <> name <> ", on " <> date
      , examToday: \name -> name <> " is today. Good luck."
      , examTomorrow: \name -> name <> " is tomorrow."
      , paceDone: "You have been through every topic. Now review and practice."
      , paceBy: \date -> "At this pace, you cover every topic by " <> date <> "."
      , paceShort: \left -> count left "topic" "topics" <> " would be left out by exam day. A little more time per day fixes it."
      , paceLong: "With this much time per day, the syllabus takes over two years."
      , noDate: "Add the exam date to see how many days are left."
      , noPlan: "Build your plan to see how far the exam is."
      , setDate: "Add the date"
      , makePlan: "Build the plan"
      , syllabus: \done total -> show done <> " of " <> show total <> " topics learned"
      , week: "This week"
      , weekDays: \days -> show days <> " of 7 days"
      , versus: case _ of
          0 -> "same as last week"
          n | n > 0 -> show n <> " more than last week"
          n -> show (negate n) <> " fewer than last week"
      , dayLetters: [ "M", "T", "W", "T", "F", "S", "S" ]
      , activity: case _ of
          0 -> "no activity"
          n -> count n "activity" "activities"
      , memory: "Your memory"
      , retention: "chance of recalling today"
      , noRetention: "Review a few cards to see how much you remember."
      , tally: \reviews lapses -> count reviews "review" "reviews" <> " done, " <> count lapses "lapse" "lapses"
      , unseen: "New"
      , young: "Settling"
      , mature: "Solid"
      , forecast: "Next 2 weeks"
      , today: "today"
      , inDays: case _ of
          1 -> "tomorrow"
          n -> "in " <> show n <> " days"
      , cardsOn: \when amount -> when <> ": " <> count amount "card" "cards"
      , questions: "Questions"
      , hitRate: \total -> "right across " <> count total "question" "questions"
      , lastMock: "Latest mock"
      , essays: "Essay average"
      , focusOn: "Where you miss most"
      , hits: \right total -> show right <> " of " <> show total
      , days: "Your study days"
      , studied: \days -> count days "day" "days" <> " studied in the last 6 months"
      , weekdays: [ "", "Mon", "", "Wed", "", "Fri", "" ]
      , months: [ "Jan", "Feb", "Mar", "Apr", "May", "Jun", "Jul", "Aug", "Sep", "Oct", "Nov", "Dec" ]
      , less: "Less"
      , more: "More"
      }
  }
