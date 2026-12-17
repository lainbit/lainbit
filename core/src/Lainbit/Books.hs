{- FOURMOLU_DISABLE -}
module Lainbit.Books
  ( booksOf
  ) where

import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map

import Lainbit.Roadmap (Book (..), Slug)

booksOf :: Slug -> [Book]
booksOf slug = Map.findWithDefault [] slug books

books :: Map Slug [Book]
books =
  Map.fromList
    [ ( "primeiro-programa"
      , [ Book "Pense em Python" "Allen B. Downey" "https://www.amazon.com.br/s?k=Pense+em+Python+Allen+B.+Downey&i=stripbooks" (Just "https://penseallen.github.io/PensePython2e/")
        , Book "Curso Intensivo de Python" "Eric Matthes" "https://www.amazon.com.br/s?k=Curso+Intensivo+de+Python+Eric+Matthes&i=stripbooks" Nothing
        , Book "Entendendo Algoritmos" "Aditya Bhargava" "https://www.amazon.com.br/s?k=Entendendo+Algoritmos+Aditya+Bhargava&i=stripbooks" Nothing
        ]
      )
    , ( "terminal-git"
      , [ Book "Pro Git" "Scott Chacon e Ben Straub" "https://www.amazon.com.br/s?k=Pro+Git+Scott+Chacon&i=stripbooks" (Just "https://git-scm.com/book/pt-br/v2")
        , Book "Linha de Comando do Linux" "William Shotts" "https://www.amazon.com.br/s?k=Linha+de+Comando+do+Linux+William+Shotts&i=stripbooks" Nothing
        ]
      )
    , ( "matematica-de-base"
      , [ Book "Fundamentos de Matemática Elementar" "Gelson Iezzi" "https://www.amazon.com.br/s?k=Fundamentos+de+Matem%C3%A1tica+Elementar+Gelson+Iezzi&i=stripbooks" Nothing
        , Book "Pré-Cálculo" "Franklin D. Demana" "https://www.amazon.com.br/s?k=Pr%C3%A9-C%C3%A1lculo+Franklin+D.+Demana&i=stripbooks" Nothing
        ]
      )
    , ( "como-computador-funciona"
      , [ Book "Sistemas Digitais: Princípios e Aplicações" "Ronald J. Tocci" "https://www.amazon.com.br/s?k=Sistemas+Digitais%3A+Princ%C3%ADpios+e+Aplica%C3%A7%C3%B5es+Ronald+J.+Tocci&i=stripbooks" Nothing
        , Book "Código: A Linguagem Oculta do Hardware e Software" "Charles Petzold" "https://www.amazon.com.br/s?k=C%C3%B3digo%3A+A+Linguagem+Oculta+do+Hardware+e+Software+Charles+Petzold&i=stripbooks" Nothing
        , Book "The Elements of Computing Systems" "Noam Nisan e Shimon Schocken" "https://www.amazon.com.br/s?k=The+Elements+of+Computing+Systems+Noam+Nisan&i=stripbooks" (Just "https://www.nand2tetris.org/book")
        ]
      )
    , ( "desenho-de-programas"
      , [ Book "Python Fluente" "Luciano Ramalho" "https://www.amazon.com.br/s?k=Python+Fluente+Luciano+Ramalho&i=stripbooks" (Just "https://pythonfluente.com/")
        , Book "Código Limpo" "Robert C. Martin" "https://www.amazon.com.br/s?k=C%C3%B3digo+Limpo+Robert+C.+Martin&i=stripbooks" Nothing
        , Book "O Programador Pragmático" "David Thomas e Andrew Hunt" "https://www.amazon.com.br/s?k=O+Programador+Pragm%C3%A1tico+David+Thomas&i=stripbooks" Nothing
        ]
      )
    , ( "matematica-discreta"
      , [ Book "Matemática Discreta e suas Aplicações" "Kenneth H. Rosen" "https://www.amazon.com.br/s?k=Matem%C3%A1tica+Discreta+e+suas+Aplica%C3%A7%C3%B5es+Kenneth+H.+Rosen&i=stripbooks" Nothing
        , Book "Fundamentos Matemáticos para a Ciência da Computação" "Judith L. Gersting" "https://www.amazon.com.br/s?k=Fundamentos+Matem%C3%A1ticos+para+a+Ci%C3%AAncia+da+Computa%C3%A7%C3%A3o+Judith+L.+Gersting&i=stripbooks" Nothing
        , Book "Mathematics for Computer Science" "Eric Lehman, F. Thomson Leighton e Albert R. Meyer" "https://www.amazon.com.br/s?k=Mathematics+for+Computer+Science+Eric+Lehman&i=stripbooks" (Just "https://courses.csail.mit.edu/6.042/spring18/mcs.pdf")
        ]
      )
    , ( "calculo"
      , [ Book "Cálculo, volume 1" "James Stewart" "https://www.amazon.com.br/s?k=C%C3%A1lculo%2C+volume+1+James+Stewart&i=stripbooks" Nothing
        , Book "Um Curso de Cálculo, volume 1" "Hamilton Luiz Guidorizzi" "https://www.amazon.com.br/s?k=Um+Curso+de+C%C3%A1lculo%2C+volume+1+Hamilton+Luiz+Guidorizzi&i=stripbooks" Nothing
        ]
      )
    , ( "paginas-web"
      , [ Book "HTML e CSS: Projete e Construa Websites" "Jon Duckett" "https://www.amazon.com.br/s?k=HTML+e+CSS%3A+Projete+e+Construa+Websites+Jon+Duckett&i=stripbooks" Nothing
        , Book "CSS: O Guia Definitivo" "Eric A. Meyer e Estelle Weyl" "https://www.amazon.com.br/s?k=CSS%3A+O+Guia+Definitivo+Eric+A.+Meyer&i=stripbooks" Nothing
        ]
      )
    , ( "estruturas-dados"
      , [ Book "Estruturas de Dados e Seus Algoritmos" "Jayme Luiz Szwarcfiter e Lilian Markenzon" "https://www.amazon.com.br/s?k=Estruturas+de+Dados+e+Seus+Algoritmos+Jayme+Luiz+Szwarcfiter&i=stripbooks" Nothing
        , Book "Algoritmos em Linguagem C" "Paulo Feofiloff" "https://www.amazon.com.br/s?k=Algoritmos+em+Linguagem+C+Paulo+Feofiloff&i=stripbooks" (Just "https://www.ime.usp.br/~pf/algoritmos/")
        , Book "Entendendo Algoritmos" "Aditya Bhargava" "https://www.amazon.com.br/s?k=Entendendo+Algoritmos+Aditya+Bhargava&i=stripbooks" Nothing
        ]
      )
    , ( "orientacao-a-objetos"
      , [ Book "Padrões de Projeto" "Erich Gamma, Richard Helm, Ralph Johnson e John Vlissides" "https://www.amazon.com.br/s?k=Padr%C3%B5es+de+Projeto+Erich+Gamma&i=stripbooks" Nothing
        , Book "Use a Cabeça! Padrões de Projetos" "Eric Freeman e Elisabeth Robson" "https://www.amazon.com.br/s?k=Use+a+Cabe%C3%A7a%21+Padr%C3%B5es+de+Projetos+Eric+Freeman&i=stripbooks" Nothing
        , Book "Java: Como Programar" "Paul Deitel e Harvey Deitel" "https://www.amazon.com.br/s?k=Java%3A+Como+Programar+Paul+Deitel&i=stripbooks" Nothing
        ]
      )
    , ( "algebra-linear"
      , [ Book "Álgebra Linear com Aplicações" "Howard Anton e Chris Rorres" "https://www.amazon.com.br/s?k=%C3%81lgebra+Linear+com+Aplica%C3%A7%C3%B5es+Howard+Anton&i=stripbooks" Nothing
        , Book "Introdução à Álgebra Linear" "Gilbert Strang" "https://www.amazon.com.br/s?k=Introdu%C3%A7%C3%A3o+%C3%A0+%C3%81lgebra+Linear+Gilbert+Strang&i=stripbooks" Nothing
        , Book "Álgebra Linear" "José Luiz Boldrini" "https://www.amazon.com.br/s?k=%C3%81lgebra+Linear+Jos%C3%A9+Luiz+Boldrini&i=stripbooks" Nothing
        ]
      )
    , ( "arquitetura-de-computadores"
      , [ Book "Organização e Projeto de Computadores" "David A. Patterson e John L. Hennessy" "https://www.amazon.com.br/s?k=Organiza%C3%A7%C3%A3o+e+Projeto+de+Computadores+David+A.+Patterson&i=stripbooks" Nothing
        , Book "Organização Estruturada de Computadores" "Andrew S. Tanenbaum" "https://www.amazon.com.br/s?k=Organiza%C3%A7%C3%A3o+Estruturada+de+Computadores+Andrew+S.+Tanenbaum&i=stripbooks" Nothing
        ]
      )
    , ( "javascript-no-navegador"
      , [ Book "JavaScript Eloquente" "Marijn Haverbeke" "https://www.amazon.com.br/s?k=JavaScript+Eloquente+Marijn+Haverbeke&i=stripbooks" (Just "https://github.com/braziljs/eloquente-javascript")
        , Book "JavaScript: O Guia Definitivo" "David Flanagan" "https://www.amazon.com.br/s?k=JavaScript%3A+O+Guia+Definitivo+David+Flanagan&i=stripbooks" Nothing
        ]
      )
    , ( "algoritmos"
      , [ Book "Algoritmos: Teoria e Prática" "Thomas H. Cormen, Charles E. Leiserson, Ronald L. Rivest e Clifford Stein" "https://www.amazon.com.br/s?k=Algoritmos%3A+Teoria+e+Pr%C3%A1tica+Thomas+H.+Cormen&i=stripbooks" Nothing
        , Book "Algorithm Design" "Jon Kleinberg e Éva Tardos" "https://www.amazon.com.br/s?k=Algorithm+Design+Jon+Kleinberg&i=stripbooks" Nothing
        , Book "Algorithms" "Jeff Erickson" "https://www.amazon.com.br/s?k=Algorithms+Jeff+Erickson&i=stripbooks" (Just "https://jeffe.cs.illinois.edu/teaching/algorithms/")
        ]
      )
    , ( "probabilidade"
      , [ Book "Estatística Básica" "Wilton O. Bussab e Pedro A. Morettin" "https://www.amazon.com.br/s?k=Estat%C3%ADstica+B%C3%A1sica+Wilton+O.+Bussab&i=stripbooks" Nothing
        , Book "Probabilidade: Um Curso Moderno com Aplicações" "Sheldon Ross" "https://www.amazon.com.br/s?k=Probabilidade%3A+Um+Curso+Moderno+com+Aplica%C3%A7%C3%B5es+Sheldon+Ross&i=stripbooks" Nothing
        ]
      )
    , ( "programar-em-c"
      , [ Book "C: A Linguagem de Programação" "Brian W. Kernighan e Dennis M. Ritchie" "https://www.amazon.com.br/s?k=C%3A+A+Linguagem+de+Programa%C3%A7%C3%A3o+Brian+W.+Kernighan&i=stripbooks" Nothing
        , Book "Linguagem C Completa e Descomplicada" "André Backes" "https://www.amazon.com.br/s?k=Linguagem+C+Completa+e+Descomplicada+Andr%C3%A9+Backes&i=stripbooks" Nothing
        , Book "C: Como Programar" "Paul Deitel e Harvey Deitel" "https://www.amazon.com.br/s?k=C%3A+Como+Programar+Paul+Deitel&i=stripbooks" Nothing
        ]
      )
    , ( "modelagem-e-sql"
      , [ Book "Sistemas de Banco de Dados" "Ramez Elmasri e Shamkant B. Navathe" "https://www.amazon.com.br/s?k=Sistemas+de+Banco+de+Dados+Ramez+Elmasri&i=stripbooks" Nothing
        , Book "Projeto de Banco de Dados" "Carlos Alberto Heuser" "https://www.amazon.com.br/s?k=Projeto+de+Banco+de+Dados+Carlos+Alberto+Heuser&i=stripbooks" Nothing
        , Book "Sistema de Banco de Dados" "Abraham Silberschatz, Henry F. Korth e S. Sudarshan" "https://www.amazon.com.br/s?k=Sistema+de+Banco+de+Dados+Abraham+Silberschatz&i=stripbooks" Nothing
        ]
      )
    , ( "engenharia-de-software"
      , [ Book "Engenharia de Software" "Ian Sommerville" "https://www.amazon.com.br/s?k=Engenharia+de+Software+Ian+Sommerville&i=stripbooks" Nothing
        , Book "Engenharia de Software Moderna" "Marco Tulio Valente" "https://www.amazon.com.br/s?k=Engenharia+de+Software+Moderna+Marco+Tulio+Valente&i=stripbooks" (Just "https://engsoftmoderna.info/")
        , Book "Refatoração" "Martin Fowler" "https://www.amazon.com.br/s?k=Refatora%C3%A7%C3%A3o+Martin+Fowler&i=stripbooks" Nothing
        ]
      )
    , ( "sistemas-operacionais"
      , [ Book "Sistemas Operacionais Modernos" "Andrew S. Tanenbaum e Herbert Bos" "https://www.amazon.com.br/s?k=Sistemas+Operacionais+Modernos+Andrew+S.+Tanenbaum&i=stripbooks" Nothing
        , Book "Fundamentos de Sistemas Operacionais" "Abraham Silberschatz, Peter B. Galvin e Greg Gagne" "https://www.amazon.com.br/s?k=Fundamentos+de+Sistemas+Operacionais+Abraham+Silberschatz&i=stripbooks" Nothing
        , Book "Operating Systems: Three Easy Pieces" "Remzi H. Arpaci-Dusseau e Andrea C. Arpaci-Dusseau" "https://www.amazon.com.br/s?k=Operating+Systems%3A+Three+Easy+Pieces+Remzi+H.+Arpaci-Dusseau&i=stripbooks" (Just "https://pages.cs.wisc.edu/~remzi/OSTEP/")
        ]
      )
    , ( "redes"
      , [ Book "Redes de Computadores e a Internet" "James F. Kurose e Keith W. Ross" "https://www.amazon.com.br/s?k=Redes+de+Computadores+e+a+Internet+James+F.+Kurose&i=stripbooks" Nothing
        , Book "Redes de Computadores" "Andrew S. Tanenbaum e David J. Wetherall" "https://www.amazon.com.br/s?k=Redes+de+Computadores+Andrew+S.+Tanenbaum&i=stripbooks" Nothing
        ]
      )
    , ( "automatos-computabilidade"
      , [ Book "Introdução à Teoria da Computação" "Michael Sipser" "https://www.amazon.com.br/s?k=Introdu%C3%A7%C3%A3o+%C3%A0+Teoria+da+Computa%C3%A7%C3%A3o+Michael+Sipser&i=stripbooks" Nothing
        , Book "Linguagens Formais e Autômatos" "Paulo Blauth Menezes" "https://www.amazon.com.br/s?k=Linguagens+Formais+e+Aut%C3%B4matos+Paulo+Blauth+Menezes&i=stripbooks" Nothing
        , Book "Introdução à Teoria de Autômatos, Linguagens e Computação" "John E. Hopcroft, Rajeev Motwani e Jeffrey D. Ullman" "https://www.amazon.com.br/s?k=Introdu%C3%A7%C3%A3o+%C3%A0+Teoria+de+Aut%C3%B4matos%2C+Linguagens+e+Computa%C3%A7%C3%A3o+John+E.+Hopcroft&i=stripbooks" Nothing
        ]
      )
    , ( "servicos-web"
      , [ Book "Padrões de Arquitetura de Aplicações Corporativas" "Martin Fowler" "https://www.amazon.com.br/s?k=Padr%C3%B5es+de+Arquitetura+de+Aplica%C3%A7%C3%B5es+Corporativas+Martin+Fowler&i=stripbooks" Nothing
        , Book "Arquitetura Limpa" "Robert C. Martin" "https://www.amazon.com.br/s?k=Arquitetura+Limpa+Robert+C.+Martin&i=stripbooks" Nothing
        , Book "Designing Data-Intensive Applications" "Martin Kleppmann" "https://www.amazon.com.br/s?k=Designing+Data-Intensive+Applications+Martin+Kleppmann&i=stripbooks" Nothing
        ]
      )
    , ( "interacao-humano-computador"
      , [ Book "Interação Humano-Computador e Experiência do Usuário" "Simone D. J. Barbosa, Bruno S. da Silva e outros" "https://www.amazon.com.br/s?k=Intera%C3%A7%C3%A3o+Humano-Computador+e+Experi%C3%AAncia+do+Usu%C3%A1rio+Simone+D.+J.+Barbosa&i=stripbooks" (Just "https://leanpub.com/ihc-ux")
        , Book "O Design do Dia a Dia" "Donald A. Norman" "https://www.amazon.com.br/s?k=O+Design+do+Dia+a+Dia+Donald+A.+Norman&i=stripbooks" Nothing
        , Book "Não Me Faça Pensar" "Steve Krug" "https://www.amazon.com.br/s?k=N%C3%A3o+Me+Fa%C3%A7a+Pensar+Steve+Krug&i=stripbooks" Nothing
        ]
      )
    , ( "paradigmas-de-programacao"
      , [ Book "Conceitos de Linguagens de Programação" "Robert W. Sebesta" "https://www.amazon.com.br/s?k=Conceitos+de+Linguagens+de+Programa%C3%A7%C3%A3o+Robert+W.+Sebesta&i=stripbooks" Nothing
        , Book "Estrutura e Interpretação de Programas de Computador" "Harold Abelson e Gerald Jay Sussman" "https://www.amazon.com.br/s?k=Estrutura+e+Interpreta%C3%A7%C3%A3o+de+Programas+de+Computador+Harold+Abelson&i=stripbooks" Nothing
        ]
      )
    , ( "compiladores"
      , [ Book "Compiladores: Princípios, Técnicas e Ferramentas" "Alfred V. Aho, Monica S. Lam, Ravi Sethi e Jeffrey D. Ullman" "https://www.amazon.com.br/s?k=Compiladores%3A+Princ%C3%ADpios%2C+T%C3%A9cnicas+e+Ferramentas+Alfred+V.+Aho&i=stripbooks" Nothing
        , Book "Crafting Interpreters" "Robert Nystrom" "https://www.amazon.com.br/s?k=Crafting+Interpreters+Robert+Nystrom&i=stripbooks" (Just "https://craftinginterpreters.com/")
        , Book "Engineering a Compiler" "Keith D. Cooper e Linda Torczon" "https://www.amazon.com.br/s?k=Engineering+a+Compiler+Keith+D.+Cooper&i=stripbooks" Nothing
        ]
      )
    , ( "seguranca"
      , [ Book "Segurança de Computadores: Princípios e Práticas" "William Stallings e Lawrie Brown" "https://www.amazon.com.br/s?k=Seguran%C3%A7a+de+Computadores%3A+Princ%C3%ADpios+e+Pr%C3%A1ticas+William+Stallings&i=stripbooks" Nothing
        , Book "Security Engineering" "Ross Anderson" "https://www.amazon.com.br/s?k=Security+Engineering+Ross+Anderson&i=stripbooks" (Just "https://www.cl.cam.ac.uk/~rja14/book.html")
        ]
      )
    , ( "inteligencia-artificial"
      , [ Book "Inteligência Artificial: Uma Abordagem Moderna" "Stuart Russell e Peter Norvig" "https://www.amazon.com.br/s?k=Intelig%C3%AAncia+Artificial%3A+Uma+Abordagem+Moderna+Stuart+Russell&i=stripbooks" Nothing
        , Book "Inteligência Artificial: Uma Abordagem de Aprendizado de Máquina" "Katti Faceli, Ana Carolina Lorena, João Gama e André C. P. L. F. de Carvalho" "https://www.amazon.com.br/s?k=Intelig%C3%AAncia+Artificial%3A+Uma+Abordagem+de+Aprendizado+de+M%C3%A1quina+Katti+Faceli&i=stripbooks" Nothing
        ]
      )
    , ( "machine-learning"
      , [ Book "Mãos à Obra: Aprendizado de Máquina com Scikit-Learn, Keras e TensorFlow" "Aurélien Géron" "https://www.amazon.com.br/s?k=M%C3%A3os+%C3%A0+Obra%3A+Aprendizado+de+M%C3%A1quina+com+Scikit-Learn%2C+Keras+e+TensorFlow+Aur%C3%A9lien+G%C3%A9ron&i=stripbooks" Nothing
        , Book "Aprendizado de Máquina: uma abordagem estatística" "Rafael Izbicki e Tiago Mendonça dos Santos" "https://www.amazon.com.br/s?k=Aprendizado+de+M%C3%A1quina%3A+uma+abordagem+estat%C3%ADstica+Rafael+Izbicki&i=stripbooks" (Just "https://rafaelizbicki.com/AME.pdf")
        , Book "An Introduction to Statistical Learning" "Gareth James, Daniela Witten, Trevor Hastie e Robert Tibshirani" "https://www.amazon.com.br/s?k=An+Introduction+to+Statistical+Learning+Gareth+James&i=stripbooks" (Just "https://www.statlearning.com/")
        ]
      )
    , ( "sistemas-distribuidos"
      , [ Book "Sistemas Distribuídos: Princípios e Paradigmas" "Andrew S. Tanenbaum e Maarten van Steen" "https://www.amazon.com.br/s?k=Sistemas+Distribu%C3%ADdos%3A+Princ%C3%ADpios+e+Paradigmas+Andrew+S.+Tanenbaum&i=stripbooks" Nothing
        , Book "Designing Data-Intensive Applications" "Martin Kleppmann" "https://www.amazon.com.br/s?k=Designing+Data-Intensive+Applications+Martin+Kleppmann&i=stripbooks" Nothing
        , Book "Sistemas Distribuídos: Conceitos e Projeto" "George Coulouris, Jean Dollimore, Tim Kindberg e Gordon Blair" "https://www.amazon.com.br/s?k=Sistemas+Distribu%C3%ADdos%3A+Conceitos+e+Projeto+George+Coulouris&i=stripbooks" Nothing
        ]
      )
    , ( "metodos-numericos"
      , [ Book "Cálculo Numérico: Aspectos Teóricos e Computacionais" "Márcia A. Gomes Ruggiero e Vera Lúcia da Rocha Lopes" "https://www.amazon.com.br/s?k=C%C3%A1lculo+Num%C3%A9rico%3A+Aspectos+Te%C3%B3ricos+e+Computacionais+M%C3%A1rcia+A.+Gomes+Ruggiero&i=stripbooks" Nothing
        , Book "Análise Numérica" "Richard L. Burden e J. Douglas Faires" "https://www.amazon.com.br/s?k=An%C3%A1lise+Num%C3%A9rica+Richard+L.+Burden&i=stripbooks" Nothing
        ]
      )
    , ( "etica-e-privacidade"
      , [ Book "Algoritmos de Destruição em Massa" "Cathy O'Neil" "https://www.amazon.com.br/s?k=Algoritmos+de+Destrui%C3%A7%C3%A3o+em+Massa+Cathy+O%27Neil&i=stripbooks" Nothing
        , Book "A Era do Capitalismo de Vigilância" "Shoshana Zuboff" "https://www.amazon.com.br/s?k=A+Era+do+Capitalismo+de+Vigil%C3%A2ncia+Shoshana+Zuboff&i=stripbooks" Nothing
        , Book "Algoritmos da Opressão" "Safiya Umoja Noble" "https://www.amazon.com.br/s?k=Algoritmos+da+Opress%C3%A3o+Safiya+Umoja+Noble&i=stripbooks" Nothing
        ]
      )
    , ( "projeto-final"
      , [ Book "Metodologia do Trabalho Científico" "Antônio Joaquim Severino" "https://www.amazon.com.br/s?k=Metodologia+do+Trabalho+Cient%C3%ADfico+Ant%C3%B4nio+Joaquim+Severino&i=stripbooks" Nothing
        , Book "Como Elaborar Projetos de Pesquisa" "Antonio Carlos Gil" "https://www.amazon.com.br/s?k=Como+Elaborar+Projetos+de+Pesquisa+Antonio+Carlos+Gil&i=stripbooks" Nothing
        , Book "A Arte da Pesquisa" "Wayne C. Booth, Gregory G. Colomb e Joseph M. Williams" "https://www.amazon.com.br/s?k=A+Arte+da+Pesquisa+Wayne+C.+Booth&i=stripbooks" Nothing
        ]
      )
    , ( "carreira-e-entrevistas"
      , [ Book "Cracking the Coding Interview" "Gayle Laakmann McDowell" "https://www.amazon.com.br/s?k=Cracking+the+Coding+Interview+Gayle+Laakmann+McDowell&i=stripbooks" Nothing
        , Book "O Programador Pragmático" "David Thomas e Andrew Hunt" "https://www.amazon.com.br/s?k=O+Programador+Pragm%C3%A1tico+David+Thomas&i=stripbooks" Nothing
        , Book "Soft Skills: The Software Developer's Life Manual" "John Sonmez" "https://www.amazon.com.br/s?k=Soft+Skills%3A+The+Software+Developer%27s+Life+Manual+John+Sonmez&i=stripbooks" Nothing
        ]
      )
    , ( "haskell-basico"
      , [ Book "Aprender Haskell Será um Grande Bem para Você" "Miran Lipovača" "https://www.amazon.com.br/s?k=Aprender+Haskell+Ser%C3%A1+um+Grande+Bem+para+Voc%C3%AA+Miran+Lipova%C4%8Da&i=stripbooks" Nothing
        , Book "Programming in Haskell" "Graham Hutton" "https://www.amazon.com.br/s?k=Programming+in+Haskell+Graham+Hutton&i=stripbooks" Nothing
        ]
      )
    , ( "redes-neurais"
      , [ Book "Deep Learning" "Ian Goodfellow, Yoshua Bengio e Aaron Courville" "https://www.amazon.com.br/s?k=Deep+Learning+Ian+Goodfellow&i=stripbooks" (Just "https://www.deeplearningbook.org/")
        , Book "Dive into Deep Learning" "Aston Zhang, Zachary C. Lipton, Mu Li e Alexander J. Smola" "https://www.amazon.com.br/s?k=Dive+into+Deep+Learning+Aston+Zhang&i=stripbooks" (Just "https://pt.d2l.ai/")
        , Book "Deep Learning com Python" "François Chollet" "https://www.amazon.com.br/s?k=Deep+Learning+com+Python+Fran%C3%A7ois+Chollet&i=stripbooks" Nothing
        ]
      )
    , ( "computacao-grafica"
      , [ Book "Fundamentals of Computer Graphics" "Steve Marschner e Peter Shirley" "https://www.amazon.com.br/s?k=Fundamentals+of+Computer+Graphics+Steve+Marschner&i=stripbooks" Nothing
        , Book "Computação Gráfica: Teoria e Prática" "Eduardo Azevedo e Aura Conci" "https://www.amazon.com.br/s?k=Computa%C3%A7%C3%A3o+Gr%C3%A1fica%3A+Teoria+e+Pr%C3%A1tica+Eduardo+Azevedo&i=stripbooks" Nothing
        ]
      )
    , ( "jogos-digitais"
      , [ Book "A Arte de Game Design" "Jesse Schell" "https://www.amazon.com.br/s?k=A+Arte+de+Game+Design+Jesse+Schell&i=stripbooks" Nothing
        , Book "Game Programming Patterns" "Robert Nystrom" "https://www.amazon.com.br/s?k=Game+Programming+Patterns+Robert+Nystrom&i=stripbooks" (Just "https://gameprogrammingpatterns.com/")
        ]
      )
    , ( "aplicacoes-front-end"
      , [ Book "Aprendendo React" "Alex Banks e Eve Porcello" "https://www.amazon.com.br/s?k=Aprendendo+React+Alex+Banks&i=stripbooks" Nothing
        , Book "JavaScript Eloquente" "Marijn Haverbeke" "https://www.amazon.com.br/s?k=JavaScript+Eloquente+Marijn+Haverbeke&i=stripbooks" (Just "https://github.com/braziljs/eloquente-javascript")
        ]
      )
    , ( "apps-para-celular"
      , [ Book "Learning React Native" "Bonnie Eisenman" "https://www.amazon.com.br/s?k=Learning+React+Native+Bonnie+Eisenman&i=stripbooks" Nothing
        , Book "Aprendendo React" "Alex Banks e Eve Porcello" "https://www.amazon.com.br/s?k=Aprendendo+React+Alex+Banks&i=stripbooks" Nothing
        ]
      )
    , ( "nuvem-e-conteineres"
      , [ Book "Descomplicando o Docker" "Jeferson Fernando Noronha Vitalino e Marcus André Nunes Castro" "https://www.amazon.com.br/s?k=Descomplicando+o+Docker+Jeferson+Fernando+Noronha+Vitalino&i=stripbooks" Nothing
        , Book "Kubernetes Up and Running" "Brendan Burns, Joe Beda e Kelsey Hightower" "https://www.amazon.com.br/s?k=Kubernetes+Up+and+Running+Brendan+Burns&i=stripbooks" Nothing
        , Book "Site Reliability Engineering" "Betsy Beyer, Chris Jones, Jennifer Petoff e Niall Murphy" "https://www.amazon.com.br/s?k=Site+Reliability+Engineering+Betsy+Beyer&i=stripbooks" (Just "https://sre.google/sre-book/table-of-contents/")
        ]
      )
    , ( "criptografia"
      , [ Book "Criptografia e Segurança de Redes" "William Stallings" "https://www.amazon.com.br/s?k=Criptografia+e+Seguran%C3%A7a+de+Redes+William+Stallings&i=stripbooks" Nothing
        , Book "Understanding Cryptography" "Christof Paar e Jan Pelzl" "https://www.amazon.com.br/s?k=Understanding+Cryptography+Christof+Paar&i=stripbooks" Nothing
        , Book "Serious Cryptography" "Jean-Philippe Aumasson" "https://www.amazon.com.br/s?k=Serious+Cryptography+Jean-Philippe+Aumasson&i=stripbooks" Nothing
        ]
      )
    , ( "calculo-varias-variaveis"
      , [ Book "Cálculo, volume 2" "James Stewart" "https://www.amazon.com.br/s?k=C%C3%A1lculo%2C+volume+2+James+Stewart&i=stripbooks" Nothing
        , Book "Um Curso de Cálculo, volume 3" "Hamilton Luiz Guidorizzi" "https://www.amazon.com.br/s?k=Um+Curso+de+C%C3%A1lculo%2C+volume+3+Hamilton+Luiz+Guidorizzi&i=stripbooks" Nothing
        ]
      )
    , ( "ciencia-de-dados"
      , [ Book "Python para Análise de Dados" "Wes McKinney" "https://www.amazon.com.br/s?k=Python+para+An%C3%A1lise+de+Dados+Wes+McKinney&i=stripbooks" (Just "https://wesmckinney.com/book/")
        , Book "Data Science do Zero" "Joel Grus" "https://www.amazon.com.br/s?k=Data+Science+do+Zero+Joel+Grus&i=stripbooks" Nothing
        , Book "Estatística Prática para Cientistas de Dados" "Peter Bruce, Andrew Bruce e Peter Gedeck" "https://www.amazon.com.br/s?k=Estat%C3%ADstica+Pr%C3%A1tica+para+Cientistas+de+Dados+Peter+Bruce&i=stripbooks" Nothing
        ]
      )
    ]
