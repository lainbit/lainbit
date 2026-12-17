{- FOURMOLU_DISABLE -}
module Lainbit.English.Books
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
    [ ( "intro-programming"
      , [ Book "Introduction to Computation and Programming Using Python" "John Guttag" "https://www.amazon.com/s?k=Introduction+to+Computation+and+Programming+Using+Python+John+Guttag&i=stripbooks" Nothing
        , Book "Think Python" "Allen B. Downey" "https://www.amazon.com/s?k=Think+Python+Allen+B.+Downey&i=stripbooks" (Just "https://greenteapress.com/wp/think-python-2e/")
        ]
      )
    , ( "developer-tools"
      , [ Book "The Linux Command Line" "William Shotts" "https://www.amazon.com/s?k=The+Linux+Command+Line+William+Shotts&i=stripbooks" (Just "https://linuxcommand.org/tlcl.php")
        , Book "Pro Git" "Scott Chacon and Ben Straub" "https://www.amazon.com/s?k=Pro+Git+Scott+Chacon+and+Ben+Straub&i=stripbooks" (Just "https://git-scm.com/book/en/v2")
        ]
      )
    , ( "calculus"
      , [ Book "Calculus" "Gilbert Strang" "https://www.amazon.com/s?k=Calculus+Gilbert+Strang&i=stripbooks" (Just "https://ocw.mit.edu/courses/res-18-001-calculus-fall-2023/")
        , Book "Calculus" "Michael Spivak" "https://www.amazon.com/s?k=Calculus+Michael+Spivak&i=stripbooks" Nothing
        , Book "Calculus: Early Transcendentals" "James Stewart" "https://www.amazon.com/s?k=Calculus+Early+Transcendentals+James+Stewart&i=stripbooks" Nothing
        ]
      )
    , ( "how-computers-work"
      , [ Book "Code: The Hidden Language of Computer Hardware and Software" "Charles Petzold" "https://www.amazon.com/s?k=Code+The+Hidden+Language+of+Computer+Hardware+and+Software+Charles+Petzold&i=stripbooks" Nothing
        , Book "The Elements of Computing Systems" "Noam Nisan and Shimon Schocken" "https://www.amazon.com/s?k=The+Elements+of+Computing+Systems+Noam+Nisan+and+Shimon+Schocken&i=stripbooks" Nothing
        , Book "Digital Design and Computer Architecture" "David Harris and Sarah Harris" "https://www.amazon.com/s?k=Digital+Design+and+Computer+Architecture+David+Harris+and+Sarah+Harris&i=stripbooks" Nothing
        ]
      )
    , ( "program-design"
      , [ Book "Structure and Interpretation of Computer Programs" "Harold Abelson and Gerald Jay Sussman" "https://www.amazon.com/s?k=Structure+and+Interpretation+of+Computer+Programs+Harold+Abelson+and+Gerald+Jay+Sussman&i=stripbooks" (Just "https://mitp-content-server.mit.edu/books/content/sectbyfn/books_pres_0/6515/sicp.zip/index.html")
        , Book "How to Design Programs" "Matthias Felleisen, Robert Bruce Findler, Matthew Flatt and Shriram Krishnamurthi" "https://www.amazon.com/s?k=How+to+Design+Programs+Matthias+Felleisen+Robert+Bruce+Findler+Matthew+Flatt+and+Shriram+Krishnamurthi&i=stripbooks" (Just "https://htdp.org/")
        ]
      )
    , ( "discrete-math"
      , [ Book "Mathematics for Computer Science" "Eric Lehman, F. Thomson Leighton and Albert R. Meyer" "https://www.amazon.com/s?k=Mathematics+for+Computer+Science+Eric+Lehman+F.+Thomson+Leighton+and+Albert+R.+Meyer&i=stripbooks" (Just "https://courses.csail.mit.edu/6.042/spring18/mcs.pdf")
        , Book "Concrete Mathematics" "Ronald Graham, Donald Knuth and Oren Patashnik" "https://www.amazon.com/s?k=Concrete+Mathematics+Ronald+Graham+Donald+Knuth+and+Oren+Patashnik&i=stripbooks" Nothing
        , Book "Discrete Mathematics and Its Applications" "Kenneth Rosen" "https://www.amazon.com/s?k=Discrete+Mathematics+and+Its+Applications+Kenneth+Rosen&i=stripbooks" Nothing
        ]
      )
    , ( "web-programming"
      , [ Book "Eloquent JavaScript" "Marijn Haverbeke" "https://www.amazon.com/s?k=Eloquent+JavaScript+Marijn+Haverbeke&i=stripbooks" (Just "https://eloquentjavascript.net/")
        , Book "Flask Web Development" "Miguel Grinberg" "https://www.amazon.com/s?k=Flask+Web+Development+Miguel+Grinberg&i=stripbooks" Nothing
        ]
      )
    , ( "data-structures"
      , [ Book "Algorithms" "Robert Sedgewick Kevin Wayne" "https://www.amazon.com/s?k=Algorithms+Robert+Sedgewick+Kevin+Wayne&i=stripbooks" (Just "https://algs4.cs.princeton.edu/home/")
        , Book "Data Structures and Algorithms in Java" "Michael Goodrich Roberto Tamassia" "https://www.amazon.com/s?k=Data+Structures+and+Algorithms+in+Java+Michael+Goodrich+Roberto+Tamassia&i=stripbooks" Nothing
        , Book "Head First Java" "Kathy Sierra Bert Bates" "https://www.amazon.com/s?k=Head+First+Java+Kathy+Sierra+Bert+Bates&i=stripbooks" Nothing
        ]
      )
    , ( "linear-algebra"
      , [ Book "Introduction to Linear Algebra" "Gilbert Strang" "https://www.amazon.com/s?k=Introduction+to+Linear+Algebra+Gilbert+Strang&i=stripbooks" Nothing
        , Book "Linear Algebra Done Right" "Sheldon Axler" "https://www.amazon.com/s?k=Linear+Algebra+Done+Right+Sheldon+Axler&i=stripbooks" (Just "https://linear.axler.net/")
        , Book "Linear Algebra and Its Applications" "David Lay" "https://www.amazon.com/s?k=Linear+Algebra+and+Its+Applications+David+Lay&i=stripbooks" Nothing
        ]
      )
    , ( "computer-architecture"
      , [ Book "Digital Design and Computer Architecture" "David Harris Sarah Harris" "https://www.amazon.com/s?k=Digital+Design+and+Computer+Architecture+David+Harris+Sarah+Harris&i=stripbooks" Nothing
        , Book "Computer Organization and Design" "David Patterson John Hennessy" "https://www.amazon.com/s?k=Computer+Organization+and+Design+David+Patterson+John+Hennessy&i=stripbooks" Nothing
        , Book "Computer Architecture: A Quantitative Approach" "John Hennessy David Patterson" "https://www.amazon.com/s?k=Computer+Architecture+A+Quantitative+Approach+John+Hennessy+David+Patterson&i=stripbooks" Nothing
        ]
      )
    , ( "algorithms"
      , [ Book "Introduction to Algorithms" "Thomas Cormen Charles Leiserson Ronald Rivest Clifford Stein" "https://www.amazon.com/s?k=Introduction+to+Algorithms+Thomas+Cormen+Charles+Leiserson+Ronald+Rivest+Clifford+Stein&i=stripbooks" Nothing
        , Book "Algorithms" "Jeff Erickson" "https://www.amazon.com/s?k=Algorithms+Jeff+Erickson&i=stripbooks" (Just "https://jeffe.cs.illinois.edu/teaching/algorithms/")
        , Book "The Algorithm Design Manual" "Steven Skiena" "https://www.amazon.com/s?k=The+Algorithm+Design+Manual+Steven+Skiena&i=stripbooks" Nothing
        ]
      )
    , ( "probability"
      , [ Book "Introduction to Probability" "Joseph Blitzstein Jessica Hwang" "https://www.amazon.com/s?k=Introduction+to+Probability+Joseph+Blitzstein+Jessica+Hwang&i=stripbooks" (Just "http://probabilitybook.net/")
        , Book "Introduction to Probability" "Dimitri Bertsekas John Tsitsiklis" "https://www.amazon.com/s?k=Introduction+to+Probability+Dimitri+Bertsekas+John+Tsitsiklis&i=stripbooks" Nothing
        , Book "A First Course in Probability" "Sheldon Ross" "https://www.amazon.com/s?k=A+First+Course+in+Probability+Sheldon+Ross&i=stripbooks" Nothing
        ]
      )
    , ( "computer-systems"
      , [ Book "Computer Systems: A Programmer's Perspective" "Randal Bryant David O'Hallaron" "https://www.amazon.com/s?k=Computer+Systems+A+Programmers+Perspective+Randal+Bryant+David+OHallaron&i=stripbooks" Nothing
        , Book "The C Programming Language" "Brian Kernighan Dennis Ritchie" "https://www.amazon.com/s?k=The+C+Programming+Language+Brian+Kernighan+Dennis+Ritchie&i=stripbooks" Nothing
        , Book "Operating Systems: Three Easy Pieces" "Remzi Arpaci-Dusseau Andrea Arpaci-Dusseau" "https://www.amazon.com/s?k=Operating+Systems+Three+Easy+Pieces+Remzi+Arpaci-Dusseau+Andrea+Arpaci-Dusseau&i=stripbooks" (Just "https://pages.cs.wisc.edu/~remzi/OSTEP/")
        ]
      )
    , ( "databases"
      , [ Book "Database System Concepts" "Abraham Silberschatz Henry Korth S. Sudarshan" "https://www.amazon.com/s?k=Database+System+Concepts+Abraham+Silberschatz+Henry+Korth+S.+Sudarshan&i=stripbooks" Nothing
        , Book "Database Internals" "Alex Petrov" "https://www.amazon.com/s?k=Database+Internals+Alex+Petrov&i=stripbooks" Nothing
        , Book "Designing Data-Intensive Applications" "Martin Kleppmann" "https://www.amazon.com/s?k=Designing+Data-Intensive+Applications+Martin+Kleppmann&i=stripbooks" Nothing
        ]
      )
    , ( "operating-systems"
      , [ Book "Operating Systems: Three Easy Pieces" "Remzi Arpaci-Dusseau, Andrea Arpaci-Dusseau" "https://www.amazon.com/s?k=Operating+Systems+Three+Easy+Pieces+Remzi+Arpaci-Dusseau+Andrea+Arpaci-Dusseau&i=stripbooks" (Just "https://pages.cs.wisc.edu/~remzi/OSTEP/")
        , Book "Modern Operating Systems" "Andrew S. Tanenbaum" "https://www.amazon.com/s?k=Modern+Operating+Systems+Andrew+S.+Tanenbaum&i=stripbooks" Nothing
        , Book "Operating System Concepts" "Abraham Silberschatz" "https://www.amazon.com/s?k=Operating+System+Concepts+Abraham+Silberschatz&i=stripbooks" Nothing
        ]
      )
    , ( "computer-networks"
      , [ Book "Computer Networking: a Top-Down Approach" "James Kurose, Keith Ross" "https://www.amazon.com/s?k=Computer+Networking+a+Top-Down+Approach+James+Kurose+Keith+Ross&i=stripbooks" Nothing
        , Book "Computer Networks: a Systems Approach" "Larry Peterson, Bruce Davie" "https://www.amazon.com/s?k=Computer+Networks+a+Systems+Approach+Larry+Peterson+Bruce+Davie&i=stripbooks" (Just "https://book.systemsapproach.org/")
        , Book "Computer Networks" "Andrew S. Tanenbaum" "https://www.amazon.com/s?k=Computer+Networks+Andrew+S.+Tanenbaum&i=stripbooks" Nothing
        ]
      )
    , ( "theory-of-computation"
      , [ Book "Introduction to the Theory of Computation" "Michael Sipser" "https://www.amazon.com/s?k=Introduction+to+the+Theory+of+Computation+Michael+Sipser&i=stripbooks" Nothing
        , Book "Introduction to Automata Theory, Languages, and Computation" "John Hopcroft, Rajeev Motwani, Jeffrey Ullman" "https://www.amazon.com/s?k=Introduction+to+Automata+Theory+Languages+and+Computation+John+Hopcroft+Rajeev+Motwani+Jeffrey+Ullman&i=stripbooks" Nothing
        , Book "Computational Complexity: a Modern Approach" "Sanjeev Arora, Boaz Barak" "https://www.amazon.com/s?k=Computational+Complexity+a+Modern+Approach+Sanjeev+Arora+Boaz+Barak&i=stripbooks" (Just "https://theory.cs.princeton.edu/complexity/book.pdf")
        ]
      )
    , ( "software-engineering"
      , [ Book "Software Engineering" "Ian Sommerville" "https://www.amazon.com/s?k=Software+Engineering+Ian+Sommerville&i=stripbooks" Nothing
        , Book "Design Patterns: Elements of Reusable Object-Oriented Software" "Erich Gamma, Richard Helm, Ralph Johnson, John Vlissides" "https://www.amazon.com/s?k=Design+Patterns+Elements+of+Reusable+Object-Oriented+Software+Erich+Gamma+Richard+Helm+Ralph+Johnson+John+Vlissides&i=stripbooks" Nothing
        , Book "The Pragmatic Programmer" "David Thomas, Andrew Hunt" "https://www.amazon.com/s?k=The+Pragmatic+Programmer+David+Thomas+Andrew+Hunt&i=stripbooks" Nothing
        ]
      )
    , ( "programming-languages"
      , [ Book "Structure and Interpretation of Computer Programs" "Harold Abelson, Gerald Jay Sussman" "https://www.amazon.com/s?k=Structure+and+Interpretation+of+Computer+Programs+Harold+Abelson+Gerald+Jay+Sussman&i=stripbooks" (Just "https://mitp-content-server.mit.edu/books/content/sectbyfn/books_pres_0/6515/sicp.zip/index.html")
        , Book "Programming Language Pragmatics" "Michael L. Scott" "https://www.amazon.com/s?k=Programming+Language+Pragmatics+Michael+L.+Scott&i=stripbooks" Nothing
        , Book "The C Programming Language" "Brian Kernighan, Dennis Ritchie" "https://www.amazon.com/s?k=The+C+Programming+Language+Brian+Kernighan+Dennis+Ritchie&i=stripbooks" Nothing
        ]
      )
    , ( "computer-security"
      , [ Book "Security Engineering" "Ross Anderson" "https://www.amazon.com/s?k=Security+Engineering+Ross+Anderson&i=stripbooks" (Just "https://www.cl.cam.ac.uk/~rja14/book.html")
        , Book "Hacking: The Art of Exploitation" "Jon Erickson" "https://www.amazon.com/s?k=Hacking+The+Art+of+Exploitation+Jon+Erickson&i=stripbooks" Nothing
        , Book "Computer Security: Principles and Practice" "William Stallings, Lawrie Brown" "https://www.amazon.com/s?k=Computer+Security+Principles+and+Practice+William+Stallings+Lawrie+Brown&i=stripbooks" Nothing
        ]
      )
    , ( "artificial-intelligence"
      , [ Book "Artificial Intelligence: A Modern Approach" "Stuart Russell Peter Norvig" "https://www.amazon.com/s?k=Artificial+Intelligence%3A+A+Modern+Approach+Stuart+Russell+Peter+Norvig&i=stripbooks" Nothing
        , Book "Artificial Intelligence: Foundations of Computational Agents" "David Poole Alan Mackworth" "https://www.amazon.com/s?k=Artificial+Intelligence%3A+Foundations+of+Computational+Agents+David+Poole+Alan+Mackworth&i=stripbooks" (Just "https://artint.info/")
        , Book "Artificial Intelligence" "Patrick Henry Winston" "https://www.amazon.com/s?k=Artificial+Intelligence+Patrick+Henry+Winston&i=stripbooks" Nothing
        ]
      )
    , ( "machine-learning"
      , [ Book "The Elements of Statistical Learning" "Trevor Hastie Robert Tibshirani Jerome Friedman" "https://www.amazon.com/s?k=The+Elements+of+Statistical+Learning+Trevor+Hastie+Robert+Tibshirani+Jerome+Friedman&i=stripbooks" (Just "https://hastie.su.domains/ElemStatLearn/")
        , Book "Probabilistic Machine Learning: An Introduction" "Kevin Murphy" "https://www.amazon.com/s?k=Probabilistic+Machine+Learning%3A+An+Introduction+Kevin+Murphy&i=stripbooks" (Just "https://probml.github.io/pml-book/book1.html")
        , Book "Pattern Recognition and Machine Learning" "Christopher Bishop" "https://www.amazon.com/s?k=Pattern+Recognition+and+Machine+Learning+Christopher+Bishop&i=stripbooks" Nothing
        ]
      )
    , ( "distributed-systems"
      , [ Book "Designing Data-Intensive Applications" "Martin Kleppmann" "https://www.amazon.com/s?k=Designing+Data-Intensive+Applications+Martin+Kleppmann&i=stripbooks" Nothing
        , Book "Distributed Systems" "Maarten van Steen Andrew Tanenbaum" "https://www.amazon.com/s?k=Distributed+Systems+Maarten+van+Steen+Andrew+Tanenbaum&i=stripbooks" (Just "https://www.distributed-systems.net/index.php/books/ds4/")
        , Book "Distributed Algorithms" "Nancy Lynch" "https://www.amazon.com/s?k=Distributed+Algorithms+Nancy+Lynch&i=stripbooks" Nothing
        ]
      )
    , ( "compilers"
      , [ Book "Engineering a Compiler" "Keith Cooper, Linda Torczon" "https://www.amazon.com/s?k=Engineering+a+Compiler+Keith+Cooper+Linda+Torczon&i=stripbooks" Nothing
        , Book "Compilers: Principles, Techniques, and Tools" "Alfred Aho, Monica Lam, Ravi Sethi, Jeffrey Ullman" "https://www.amazon.com/s?k=Compilers+Principles+Techniques+and+Tools+Alfred+Aho+Monica+Lam+Ravi+Sethi+Jeffrey+Ullman&i=stripbooks" Nothing
        , Book "Crafting Interpreters" "Robert Nystrom" "https://www.amazon.com/s?k=Crafting+Interpreters+Robert+Nystrom&i=stripbooks" (Just "https://craftinginterpreters.com/")
        ]
      )
    , ( "numerical-methods"
      , [ Book "Numerical Analysis" "Richard Burden Douglas Faires" "https://www.amazon.com/s?k=Numerical+Analysis+Richard+Burden+Douglas+Faires&i=stripbooks" Nothing
        , Book "Numerical Linear Algebra" "Lloyd Trefethen David Bau" "https://www.amazon.com/s?k=Numerical+Linear+Algebra+Lloyd+Trefethen+David+Bau&i=stripbooks" Nothing
        , Book "Numerical Algorithms" "Justin Solomon" "https://www.amazon.com/s?k=Numerical+Algorithms+Justin+Solomon&i=stripbooks" (Just "https://people.csail.mit.edu/jsolomon/share/book/numerical_book.pdf")
        ]
      )
    , ( "performance-engineering"
      , [ Book "Computer Systems: A Programmer's Perspective" "Randal Bryant David O'Hallaron" "https://www.amazon.com/s?k=Computer+Systems%3A+A+Programmer%27s+Perspective+Randal+Bryant+David+O%27Hallaron&i=stripbooks" Nothing
        , Book "Computer Architecture: A Quantitative Approach" "John Hennessy David Patterson" "https://www.amazon.com/s?k=Computer+Architecture%3A+A+Quantitative+Approach+John+Hennessy+David+Patterson&i=stripbooks" Nothing
        , Book "Programming Pearls" "Jon Bentley" "https://www.amazon.com/s?k=Programming+Pearls+Jon+Bentley&i=stripbooks" Nothing
        ]
      )
    , ( "advanced-algorithms"
      , [ Book "Introduction to Algorithms" "Thomas Cormen Charles Leiserson Ronald Rivest Clifford Stein" "https://www.amazon.com/s?k=Introduction+to+Algorithms+Thomas+Cormen+Charles+Leiserson+Ronald+Rivest+Clifford+Stein&i=stripbooks" Nothing
        , Book "Algorithm Design" "Jon Kleinberg Eva Tardos" "https://www.amazon.com/s?k=Algorithm+Design+Jon+Kleinberg+Eva+Tardos&i=stripbooks" Nothing
        , Book "Randomized Algorithms" "Rajeev Motwani Prabhakar Raghavan" "https://www.amazon.com/s?k=Randomized+Algorithms+Rajeev+Motwani+Prabhakar+Raghavan&i=stripbooks" Nothing
        ]
      )
    , ( "multivariable-calculus"
      , [ Book "Calculus" "Gilbert Strang" "https://www.amazon.com/s?k=Calculus+Gilbert+Strang&i=stripbooks" (Just "https://ocw.mit.edu/courses/res-18-001-calculus-fall-2023/")
        , Book "Div, Grad, Curl, and All That" "H. M. Schey" "https://www.amazon.com/s?k=Div+Grad+Curl+and+All+That+H.+M.+Schey&i=stripbooks" Nothing
        , Book "Calculus, Volume II" "Tom M. Apostol" "https://www.amazon.com/s?k=Calculus+Volume+II+Tom+M.+Apostol&i=stripbooks" Nothing
        ]
      )
    , ( "data-science"
      , [ Book "Introduction to Computation and Programming Using Python" "John Guttag" "https://www.amazon.com/s?k=Introduction+to+Computation+and+Programming+Using+Python+John+Guttag&i=stripbooks" Nothing
        , Book "Think Stats" "Allen B. Downey" "https://www.amazon.com/s?k=Think+Stats+Allen+B.+Downey&i=stripbooks" (Just "https://greenteapress.com/wp/think-stats-2e/")
        , Book "An Introduction to Statistical Learning" "Gareth James, Daniela Witten, Trevor Hastie and Robert Tibshirani" "https://www.amazon.com/s?k=An+Introduction+to+Statistical+Learning+Gareth+James+Daniela+Witten+Trevor+Hastie+and+Robert+Tibshirani&i=stripbooks" (Just "https://www.statlearning.com/")
        ]
      )
    , ( "cryptography"
      , [ Book "Understanding Cryptography" "Christof Paar, Jan Pelzl" "https://www.amazon.com/s?k=Understanding+Cryptography+Christof+Paar+Jan+Pelzl&i=stripbooks" Nothing
        , Book "Serious Cryptography" "Jean-Philippe Aumasson" "https://www.amazon.com/s?k=Serious+Cryptography+Jean-Philippe+Aumasson&i=stripbooks" Nothing
        , Book "Handbook of Applied Cryptography" "Alfred Menezes, Paul van Oorschot, Scott Vanstone" "https://www.amazon.com/s?k=Handbook+of+Applied+Cryptography+Alfred+Menezes+Paul+van+Oorschot+Scott+Vanstone&i=stripbooks" (Just "https://cacr.uwaterloo.ca/hac/")
        ]
      )
    , ( "functional-programming"
      , [ Book "Programming in Haskell" "Graham Hutton" "https://www.amazon.com/s?k=Programming+in+Haskell+Graham+Hutton&i=stripbooks" Nothing
        , Book "Learn You a Haskell for Great Good!" "Miran Lipovaca" "https://www.amazon.com/s?k=Learn+You+a+Haskell+for+Great+Good!+Miran+Lipovaca&i=stripbooks" (Just "https://learnyouahaskell.github.io/")
        , Book "Haskell Programming from First Principles" "Christopher Allen, Julie Moronuki" "https://www.amazon.com/s?k=Haskell+Programming+from+First+Principles+Christopher+Allen+Julie+Moronuki&i=stripbooks" Nothing
        ]
      )
    , ( "deep-learning"
      , [ Book "Deep Learning" "Ian Goodfellow Yoshua Bengio Aaron Courville" "https://www.amazon.com/s?k=Deep+Learning+Ian+Goodfellow+Yoshua+Bengio+Aaron+Courville&i=stripbooks" (Just "https://www.deeplearningbook.org/")
        , Book "Understanding Deep Learning" "Simon Prince" "https://www.amazon.com/s?k=Understanding+Deep+Learning+Simon+Prince&i=stripbooks" (Just "https://udlbook.github.io/udlbook/")
        , Book "Dive into Deep Learning" "Aston Zhang Zachary Lipton Mu Li Alexander Smola" "https://www.amazon.com/s?k=Dive+into+Deep+Learning+Aston+Zhang+Zachary+Lipton+Mu+Li+Alexander+Smola&i=stripbooks" (Just "https://d2l.ai/")
        ]
      )
    , ( "computer-graphics"
      , [ Book "Fundamentals of Computer Graphics" "Steve Marschner Peter Shirley" "https://www.amazon.com/s?k=Fundamentals+of+Computer+Graphics+Steve+Marschner+Peter+Shirley&i=stripbooks" Nothing
        , Book "Physically Based Rendering: From Theory to Implementation" "Matt Pharr Wenzel Jakob Greg Humphreys" "https://www.amazon.com/s?k=Physically+Based+Rendering%3A+From+Theory+to+Implementation+Matt+Pharr+Wenzel+Jakob+Greg+Humphreys&i=stripbooks" (Just "https://pbr-book.org/")
        , Book "Real-Time Rendering" "Tomas Akenine-Moller Eric Haines Naty Hoffman" "https://www.amazon.com/s?k=Real-Time+Rendering+Tomas+Akenine-Moller+Eric+Haines+Naty+Hoffman&i=stripbooks" Nothing
        ]
      )
    , ( "game-development"
      , [ Book "Game Programming Patterns" "Robert Nystrom" "https://www.amazon.com/s?k=Game+Programming+Patterns+Robert+Nystrom&i=stripbooks" (Just "https://gameprogrammingpatterns.com/")
        , Book "The Art of Game Design: A Book of Lenses" "Jesse Schell" "https://www.amazon.com/s?k=The+Art+of+Game+Design%3A+A+Book+of+Lenses+Jesse+Schell&i=stripbooks" Nothing
        , Book "Game Engine Architecture" "Jason Gregory" "https://www.amazon.com/s?k=Game+Engine+Architecture+Jason+Gregory&i=stripbooks" Nothing
        ]
      )
    , ( "mobile-apps"
      , [ Book "The Swift Programming Language" "Apple" "https://www.amazon.com/s?k=The+Swift+Programming+Language+Apple&i=stripbooks" (Just "https://docs.swift.org/swift-book/")
        , Book "Swift Programming: The Big Nerd Ranch Guide" "Mikey Ward" "https://www.amazon.com/s?k=Swift+Programming%3A+The+Big+Nerd+Ranch+Guide+Mikey+Ward&i=stripbooks" Nothing
        , Book "Thinking in SwiftUI" "Chris Eidhof Florian Kugler" "https://www.amazon.com/s?k=Thinking+in+SwiftUI+Chris+Eidhof+Florian+Kugler&i=stripbooks" Nothing
        ]
      )
    ]
