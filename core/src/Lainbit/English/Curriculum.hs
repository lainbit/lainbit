module Lainbit.English.Curriculum
  ( curriculum
  , stages
  , trackName
  ) where

import Data.Text (Text)

import Lainbit.English.Parts qualified as Parts
import Lainbit.Parts qualified as Base (Part (..))
import Lainbit.Roadmap (Resource (..), Stage (..), Topic (..), Track (..))

curriculum :: [Topic]
curriculum = map detailed topics

detailed :: Topic -> Topic
detailed topic = topic {goals = concatMap (.goals) (Parts.partsOf topic.slug) <> topic.goals}

trackName :: Track -> Text
trackName = \case
  Foundations -> "Programming"
  Mathematics -> "Mathematics"
  Algorithms -> "Algorithms"
  Systems -> "Computers and systems"
  Networks -> "Networks and security"
  Databases -> "Data"
  Intelligence -> "Artificial intelligence"
  Software -> "Software engineering"
  Interfaces -> "Web, apps and games"
  Languages -> "Languages and compilers"
  Theory -> "Theory of computation"
  Functional -> "Functional programming"
  _ -> ""

stages :: [Stage]
stages =
  [ Stage
      { name = "Start programming"
      , summary =
          "Python from zero, the tools every programmer uses, calculus and the circuits a computer is made of."
      , slugs =
          [ "intro-programming"
          , "developer-tools"
          , "calculus"
          , "how-computers-work"
          ]
      }
  , Stage
      { name = "Programs with method"
      , summary =
          "Bigger programs built from clean abstractions, the mathematics of proofs and your first web apps."
      , slugs =
          [ "program-design"
          , "discrete-math"
          , "web-programming"
          ]
      }
  , Stage
      { name = "Structures and machines"
      , summary = "How to store data well, vectors and matrices, and how a processor runs your code."
      , slugs =
          [ "data-structures"
          , "linear-algebra"
          , "computer-architecture"
          ]
      }
  , Stage
      { name = "Algorithms and data"
      , summary =
          "Solving problems at a known cost, reasoning about chance, the machine under C and how databases work inside."
      , slugs =
          [ "algorithms"
          , "probability"
          , "computer-systems"
          , "databases"
          ]
      }
  , Stage
      { name = "Systems and theory"
      , summary =
          "Operating systems, the internet, what can be computed at all and building software with a team."
      , slugs =
          [ "operating-systems"
          , "computer-networks"
          , "theory-of-computation"
          , "software-engineering"
          ]
      }
  , Stage
      { name = "Languages and intelligence"
      , summary = "How languages are designed, how systems are attacked and defended, and classic AI."
      , slugs =
          [ "programming-languages"
          , "computer-security"
          , "artificial-intelligence"
          ]
      }
  , Stage
      { name = "Scale and translation"
      , summary =
          "Machines that learn from data, systems that span many computers, compilers and the numbers behind science."
      , slugs =
          [ "machine-learning"
          , "distributed-systems"
          , "compilers"
          , "numerical-methods"
          ]
      }
  , Stage
      { name = "Graduation"
      , summary = "Making software fast and going deeper into algorithms before you head out on your own."
      , slugs =
          [ "performance-engineering"
          , "advanced-algorithms"
          ]
      }
  ]

topics :: [Topic]
topics =
  [ Topic
      { slug = "intro-programming"
      , title = "Introduction to Programming"
      , track = Foundations
      , prereqs = []
      , summary =
          "A first course in programming with Python, from variables and loops to recursion, objects and the cost of algorithms."
      , goals =
          [ "Write, run and debug complete Python programs that use branching, loops and functions."
          , "Break a problem into small functions and choose lists, tuples or dictionaries to hold its data."
          , "Model a problem with classes and inheritance and reason about how objects share state."
          , "Estimate how the running time of a program grows and pick a better algorithm when it matters."
          ]
      , resources =
          [ Resource
              "Full course on YouTube: MIT 6.100L Introduction to CS and Programming using Python (MIT)"
              "https://www.youtube.com/playlist?list=PLUl4u3cNGP62A-ynp6v6-LGBCzeH3VAQB"
          , Resource
              "Course page with slides, code and problem sets (MIT OpenCourseWare)"
              "https://ocw.mit.edu/courses/6-100l-introduction-to-cs-and-programming-using-python-fall-2022/"
          , Resource
              "Think Python, free online book"
              "https://greenteapress.com/wp/think-python-2e/"
          ]
      , project =
          "Write a text adventure or a personal budget tracker in Python that stores its state in dictionaries and classes, with tests for its core functions."
      }
  , Topic
      { slug = "developer-tools"
      , title = "Developer Tools"
      , track = Foundations
      , prereqs = []
      , summary =
          "The everyday tools of a programmer: the shell, scripting, an editor, git, debugging, automation and basic security."
      , goals =
          [ "Move around a Unix system and combine small command-line tools into useful pipelines."
          , "Write shell scripts that automate repetitive tasks and edit text quickly with Vim."
          , "Track, branch and merge work with git and understand its data model."
          , "Debug, profile and build projects with the right tools and protect keys and passwords."
          ]
      , resources =
          [ Resource
              "Full course on YouTube: MIT The Missing Semester of Your CS Education (MIT)"
              "https://www.youtube.com/playlist?list=PLyzOVJj3bHQuloKGG59rS43e29ro7I57J"
          , Resource
              "Course site with notes and exercises"
              "https://missing.csail.mit.edu/2020/"
          , Resource
              "Pro Git, free online book"
              "https://git-scm.com/book/en/v2"
          ]
      , project =
          "Build your own dotfiles repository with shell aliases, an editor configuration and a setup script, versioned with git and published online."
      }
  , Topic
      { slug = "calculus"
      , title = "Calculus"
      , track = Mathematics
      , prereqs = []
      , summary =
          "Single variable calculus: limits, derivatives and their uses, integrals and their uses, techniques of integration and infinite series."
      , goals =
          [ "Compute derivatives of algebraic, trigonometric, exponential and logarithmic functions."
          , "Use derivatives to sketch curves, solve optimization problems and approximate values."
          , "Evaluate integrals with substitution, parts and partial fractions and apply them to areas, volumes and work."
          , "Decide when an infinite series converges and approximate functions with Taylor series."
          ]
      , resources =
          [ Resource
              "Full course on YouTube: MIT 18.01 Single Variable Calculus (MIT)"
              "https://www.youtube.com/playlist?list=PL590CCC2BC5AF3BC1"
          , Resource
              "Course page with notes, exams and solutions (MIT OpenCourseWare)"
              "https://ocw.mit.edu/courses/18-01-single-variable-calculus-fall-2006/"
          , Resource
              "Calculus Volume 1, free textbook (OpenStax)"
              "https://openstax.org/details/books/calculus-volume-1"
          ]
      , project =
          "Write a small program that differentiates and integrates functions numerically, then compare its answers with exact results for a few curves from the course."
      }
  , Topic
      { slug = "how-computers-work"
      , title = "How Computers Work"
      , track = Systems
      , prereqs = []
      , summary =
          "Build a working 8-bit computer on breadboards from simple logic chips, one module at a time, and see how a CPU really runs a program."
      , goals =
          [ "Explain how clocks, latches and flip-flops store and move bits through a computer."
          , "Design registers, an ALU and RAM from logic gates and connect them through a shared bus."
          , "Describe how a program counter, control logic and microcode fetch and execute instructions."
          , "Trace a machine language program through the CPU, including conditional jumps and flags."
          ]
      , resources =
          [ Resource
              "Full course on YouTube: Building an 8-bit breadboard computer (Ben Eater)"
              "https://www.youtube.com/playlist?list=PLowKtXNTBypGqImE405J2565dvjafglHU"
          , Resource
              "Ben Eater's 8-bit computer page with schematics and kits"
              "https://eater.net/8bit"
          , Resource
              "Nand2Tetris, free course on building a computer from NAND gates"
              "https://www.nand2tetris.org/"
          ]
      , project =
          "Simulate the 8-bit computer in software or a logic simulator, then write and run a machine language program that multiplies two numbers."
      }
  , Topic
      { slug = "program-design"
      , title = "Structure and Interpretation of Programs"
      , track = Foundations
      , prereqs = ["intro-programming"]
      , summary =
          "The classic MIT course on building programs from abstractions, in Scheme, from higher-order procedures to interpreters, compilers and garbage collection."
      , goals =
          [ "Build programs from procedures and data abstractions and reason about the processes they generate."
          , "Use higher-order procedures, generic operations and streams to keep large programs modular."
          , "Explain how assignment and state change the meaning of a program compared with pure functions."
          , "Write a small interpreter for a Lisp and describe how register machines, compilers and garbage collectors run it."
          ]
      , resources =
          [ Resource
              "Full course on YouTube: MIT 6.001 Structure and Interpretation of Computer Programs (1986) (MIT)"
              "https://www.youtube.com/playlist?list=PLE18841CABEA24090"
          , Resource
              "Course page with notes and readings (MIT OpenCourseWare)"
              "https://ocw.mit.edu/courses/6-001-structure-and-interpretation-of-computer-programs-spring-2005/"
          , Resource
              "Composing Programs, the same ideas in Python"
              "https://www.composingprograms.com/"
          ]
      , project =
          "Write a metacircular evaluator for a small Scheme in the language of your choice and use it to run recursive and higher-order programs."
      }
  , Topic
      { slug = "discrete-math"
      , title = "Mathematics for Computer Science"
      , track = Mathematics
      , prereqs = []
      , summary =
          "The discrete mathematics behind computing: proofs, number theory, graphs, sums and recurrences, counting and probability."
      , goals =
          [ "Write clear proofs by induction, contradiction and invariants."
          , "Use modular arithmetic and graph theory to model and solve computing problems."
          , "Solve sums and recurrences to analyze the cost of algorithms."
          , "Count combinatorial structures and compute probabilities and expectations of random events."
          ]
      , resources =
          [ Resource
              "Full course on YouTube: MIT 6.042J Mathematics for Computer Science (MIT)"
              "https://www.youtube.com/playlist?list=PLB7540DEDD482705B"
          , Resource
              "Course page with notes, problem sets and exams (MIT OpenCourseWare)"
              "https://ocw.mit.edu/courses/6-042j-mathematics-for-computer-science-fall-2010/"
          , Resource
              "Mathematics for Computer Science, free textbook (PDF)"
              "https://courses.csail.mit.edu/6.042/spring18/mcs.pdf"
          ]
      , project =
          "Implement RSA encryption from scratch using your own modular exponentiation and extended Euclid, and prove why decryption recovers the message."
      }
  , Topic
      { slug = "web-programming"
      , title = "Web Programming"
      , track = Interfaces
      , prereqs = ["intro-programming", "developer-tools"]
      , summary =
          "How to design, build and ship web applications with HTML, CSS, Python, SQL and JavaScript, from first page to secure, scalable deployment."
      , goals =
          [ "Build web pages with HTML and CSS and version them with git."
          , "Write server-side applications in Flask and Django backed by a SQL database."
          , "Add interactivity in the browser with JavaScript and talk to servers through APIs."
          , "Test, deploy, scale and secure a web application."
          ]
      , resources =
          [ Resource
              "Full course on YouTube: CS50's Web Programming with Python and JavaScript (2018) (Harvard)"
              "https://www.youtube.com/playlist?list=PLhQjrBD2T382hIW-IsOVuXP1uMzEvmcE5"
          , Resource
              "Course site with notes, source code and projects"
              "https://cs50.harvard.edu/web/2018/"
          , Resource
              "MDN Learn web development"
              "https://developer.mozilla.org/en-US/docs/Learn"
          ]
      , project =
          "Build and deploy a book review site with user accounts, a SQL database, a JSON API and a JavaScript front end."
      }
  , Topic
      { slug = "data-structures"
      , title = "Data Structures"
      , track = Algorithms
      , prereqs = ["program-design"]
      , summary =
          "How to organize data in Java so programs stay fast: lists, trees, hash tables, heaps, graphs and the sorting algorithms that work on them."
      , goals =
          [ "You can implement linked lists, resizing arrays, search trees, hash tables and heaps from scratch in Java."
          , "You can analyze the running time of code with asymptotic notation and pick the right structure for a problem."
          , "You can model problems as graphs and solve them with traversals, shortest paths and minimum spanning trees."
          , "You can design, test and build a larger Java program with interfaces, inheritance and iterators."
          ]
      , resources =
          [ Resource
              "Full course on YouTube: UC Berkeley CS 61B Data Structures, Spring 2026 (UC Berkeley)"
              "https://www.youtube.com/playlist?list=PL8FaHk7qbOD44fDmItR1wrkor8XdfUXC6"
          , Resource
              "CS 61B Spring 2026 course site with slides, homework and projects"
              "https://sp26.datastructur.es/"
          , Resource
              "CS 61B free online textbook"
              "https://cs61b-2.gitbook.io/cs61b-textbook"
          , Resource
              "Algorithms, 4th edition, free book site with Java code (Princeton)"
              "https://algs4.cs.princeton.edu/home/"
          ]
      , project =
          "Build a tile-based world generator and explorer in Java that saves and loads its state, like the 61B BYOW project, using your own hash map and graph code."
      }
  , Topic
      { slug = "linear-algebra"
      , title = "Linear Algebra"
      , track = Mathematics
      , prereqs = ["calculus"]
      , summary =
          "Gilbert Strang's classic course on vectors, matrices, the four subspaces, eigenvalues and the SVD, with the geometry behind every computation."
      , goals =
          [ "You can solve linear systems by elimination and factor a matrix as A = LU."
          , "You can find bases for the four fundamental subspaces and explain how rank connects them."
          , "You can compute projections, least squares fits and orthonormal bases with Gram-Schmidt."
          , "You can use eigenvalues, diagonalization and the singular value decomposition to analyze matrices in applications."
          ]
      , resources =
          [ Resource
              "Full course on YouTube: MIT 18.06 Linear Algebra, Spring 2005 (MIT)"
              "https://www.youtube.com/playlist?list=PLE7DDD91010BC51F8"
          , Resource
              "MIT OpenCourseWare 18.06 course page with notes, problem sets and exams"
              "https://ocw.mit.edu/courses/18-06-linear-algebra-spring-2010/"
          , Resource
              "Introduction to Linear Algebra, book site by Gilbert Strang"
              "https://math.mit.edu/~gs/linearalgebra/"
          , Resource
              "Essence of Linear Algebra, visual series (3Blue1Brown)"
              "https://www.3blue1brown.com/topics/linear-algebra"
          ]
      , project =
          "Write a small matrix library that does LU factorization, least squares and power-iteration eigenvalues, then use its SVD to compress a grayscale image at several ranks."
      }
  , Topic
      { slug = "computer-architecture"
      , title = "Computer Architecture"
      , track = Systems
      , prereqs = ["how-computers-work", "intro-programming"]
      , summary =
          "From logic gates to modern processors: combinational and sequential logic, instruction sets, pipelining, out-of-order execution, GPUs, caches and virtual memory."
      , goals =
          [ "You can design combinational and sequential circuits and describe them in a hardware description language."
          , "You can read and write assembly code and explain how an instruction set architecture shapes a processor."
          , "You can trace instructions through single-cycle, multi-cycle, pipelined and out-of-order microarchitectures."
          , "You can reason about caches, prefetching and virtual memory and estimate how they affect program performance."
          ]
      , resources =
          [ Resource
              "Full course on YouTube: ETH Zurich Digital Design and Computer Architecture, Spring 2023 (ETH Zurich)"
              "https://www.youtube.com/playlist?list=PL5Q2soXY2Zi-EImKxYYY1SZuGiOAOBKaf"
          , Resource
              "Digital Design and Computer Architecture, Spring 2023 course site with slides and labs (ETH Zurich)"
              "https://safari.ethz.ch/digitaltechnik/spring2023/"
          , Resource
              "CS 61C Great Ideas in Computer Architecture, course site (UC Berkeley)"
              "https://cs61c.org/"
          , Resource
              "Nand2Tetris, build a computer from first principles"
              "https://www.nand2tetris.org/"
          ]
      , project =
          "Build a pipelined RISC-V or MIPS processor in Verilog that runs a small assembly program, then add a branch predictor and a direct-mapped cache and measure the speedup."
      }
  , Topic
      { slug = "algorithms"
      , title = "Algorithms"
      , track = Algorithms
      , prereqs = ["data-structures", "discrete-math"]
      , summary =
          "The core toolkit of algorithms: sorting, hashing, balanced trees, graph search, shortest paths and dynamic programming, with proofs of correctness and running time."
      , goals =
          [ "You can prove an algorithm correct and bound its running time with asymptotic analysis."
          , "You can choose and justify data structures such as hash tables, AVL trees and binary heaps for a given set of operations."
          , "You can solve graph problems with breadth-first search, depth-first search, Bellman-Ford and Dijkstra."
          , "You can design dynamic programming solutions by defining subproblems, relations and the order to solve them."
          ]
      , resources =
          [ Resource
              "Full course on YouTube: MIT 6.006 Introduction to Algorithms, Spring 2020 (MIT)"
              "https://www.youtube.com/playlist?list=PLUl4u3cNGP63EdVPNLG3ToM6LaEUuStEY"
          , Resource
              "MIT OpenCourseWare 6.006 course page with notes, problem sets and exams"
              "https://ocw.mit.edu/courses/6-006-introduction-to-algorithms-spring-2020/"
          , Resource
              "Algorithms by Jeff Erickson, free book (University of Illinois)"
              "https://jeffe.cs.illinois.edu/teaching/algorithms/"
          , Resource
              "Algorithms, 4th edition, book site with code and visualizations (Princeton)"
              "https://algs4.cs.princeton.edu/home/"
          ]
      , project =
          "Build a route planner over a real road network extract that answers shortest-path queries with Dijkstra and compares it against Bellman-Ford and breadth-first search on timing."
      }
  , Topic
      { slug = "probability"
      , title = "Probability"
      , track = Mathematics
      , prereqs = ["calculus", "discrete-math"]
      , summary =
          "Joe Blitzstein's Stat 110: counting, conditional probability, random variables, the major distributions, expectation, limit theorems and Markov chains, told through stories."
      , goals =
          [ "You can solve counting and probability problems with story proofs, symmetry and conditioning."
          , "You can work with discrete and continuous random variables and recognize the named distributions and how they connect."
          , "You can compute expectations, variances and covariances using linearity, indicators and conditional expectation."
          , "You can apply the law of large numbers, the central limit theorem and Markov chains to model random processes."
          ]
      , resources =
          [ Resource
              "Full course on YouTube: Harvard Statistics 110: Probability (Harvard)"
              "https://www.youtube.com/playlist?list=PL2SOU6wwxB0uwwH80KTQ6ht66KWxbzTIo"
          , Resource
              "Stat 110 course site with handouts and strategic practice problems (Harvard)"
              "https://stat110.hsites.harvard.edu/"
          , Resource
              "Introduction to Probability by Blitzstein and Hwang, free PDF from the authors"
              "http://probabilitybook.net/"
          , Resource
              "MIT 6.041 Probabilistic Systems Analysis and Applied Probability, OpenCourseWare course page"
              "https://ocw.mit.edu/courses/6-041-probabilistic-systems-analysis-and-applied-probability-fall-2010/"
          ]
      , project =
          "Write a simulator that estimates answers to classic Stat 110 problems (birthday, Monty Hall, coupon collector, gambler's ruin) by Monte Carlo and compares them with the exact formulas."
      }
  , Topic
      { slug = "computer-systems"
      , title = "Computer Systems"
      , track = Systems
      , prereqs = ["computer-architecture"]
      , summary =
          "How programs really run: data representation, x86-64 assembly, caches, linking, processes and signals, virtual memory, memory allocation, networking and concurrency."
      , goals =
          [ "You can explain how integers and floating point numbers are stored and predict overflow and rounding behavior in C."
          , "You can read x86-64 assembly generated from C and use it to debug programs and understand security exploits."
          , "You can write C code that is cache friendly and reason about the memory hierarchy and virtual memory."
          , "You can build programs that manage processes, signals, files, sockets and threads correctly."
          ]
      , resources =
          [ Resource
              "Full course on YouTube: CMU 15-213 Introduction to Computer Systems, Fall 2015 (Carnegie Mellon University)"
              "https://www.youtube.com/playlist?list=PLbY-cFJNzq7z_tQGq-rxtq_n2QQDf5vnM"
          , Resource
              "15-213 Fall 2015 course site with slides, labs and schedule (CMU)"
              "https://www.cs.cmu.edu/afs/cs/academic/class/15213-f15/www/index.html"
          , Resource
              "Computer Systems: A Programmer's Perspective, book site with the student lab assignments"
              "http://csapp.cs.cmu.edu/"
          , Resource
              "Operating Systems: Three Easy Pieces, free book"
              "https://pages.cs.wisc.edu/~remzi/OSTEP/"
          ]
      , project =
          "Do the CS:APP labs in order: defuse the binary bomb with a debugger, write your own malloc, then build a Unix shell with job control and a concurrent caching web proxy."
      }
  , Topic
      { slug = "databases"
      , title = "Databases"
      , track = Databases
      , prereqs = ["data-structures"]
      , summary =
          "How a database system works inside: the relational model and SQL, storage, buffer pools, indexes, query execution and optimization, transactions, recovery and distribution."
      , goals =
          [ "You can write and reason about relational algebra and modern SQL queries."
          , "You can explain how a database stores tuples on pages and manages memory with a buffer pool."
          , "You can implement and compare B+tree and hash indexes and the join, sort and aggregation algorithms that use them."
          , "You can explain how concurrency control and write-ahead logging give transactions their ACID guarantees, on one machine and across many."
          ]
      , resources =
          [ Resource
              "Full course on YouTube: CMU 15-445/645 Intro to Database Systems, Fall 2025 (Carnegie Mellon University)"
              "https://www.youtube.com/playlist?list=PLSE8ODhjZXjYMAgsGH-GtY5rJYZ6zjsd5"
          , Resource
              "15-445/645 Fall 2025 course site with slides, notes and projects (CMU)"
              "https://15445.courses.cs.cmu.edu/fall2025/"
          , Resource
              "Database System Concepts, book site with slides and chapters"
              "https://db-book.com/"
          , Resource
              "Let's Build a Simple Database, a step-by-step SQLite clone in C"
              "https://cstack.github.io/db_tutorial/"
          ]
      , project =
          "Build the core of a storage engine: a buffer pool manager with LRU-K eviction and a concurrent B+tree index on top of it, as in the CMU BusTub projects."
      }
  , Topic
      { slug = "operating-systems"
      , title = "Operating Systems"
      , track = Systems
      , prereqs = ["computer-systems"]
      , summary =
          "How an operating system kernel really works, studied by reading and extending xv6, a small Unix that runs on RISC-V."
      , goals =
          [ "Explain how system calls, traps and interrupts move control between user programs and the kernel."
          , "Implement virtual memory features such as lazy allocation and copy-on-write using page tables and page faults."
          , "Reason about locks, thread switching and sleep and wakeup on a multiprocessor without introducing races or deadlocks."
          , "Describe how a file system lays out data on disk and survives crashes with logging."
          ]
      , resources =
          [ Resource
              "Full course on YouTube: MIT 6.S081 Operating System Engineering (MIT)"
              "https://www.youtube.com/playlist?list=PLTsf9UeqkReZHXWY9yJvTwLJWYYPcKEqK"
          , Resource
              "MIT 6.S081 Fall 2020 course page with schedule and labs"
              "https://pdos.csail.mit.edu/6.S081/2020/"
          , Resource
              "xv6: a simple, Unix-like teaching operating system (book)"
              "https://pdos.csail.mit.edu/6.S081/2020/xv6/book-riscv-rev1.pdf"
          ]
      , project =
          "Work through the 6.S081 labs on xv6: add a new system call, implement copy-on-write fork and a lazy page allocator, then make the buffer cache scale with finer-grained locks."
      }
  , Topic
      { slug = "computer-networks"
      , title = "Computer Networks"
      , track = Networks
      , prereqs = ["computer-systems"]
      , summary =
          "How the Internet works layer by layer, from web applications down through TCP, IP routing and the link layer, taught by the author of the classic textbook."
      , goals =
          [ "Explain how HTTP, DNS and email work and write simple client and server programs with sockets."
          , "Describe how TCP provides reliable delivery, flow control and congestion control on top of an unreliable network."
          , "Explain how routers forward IP packets and how link-state, distance-vector and BGP routing build their tables."
          , "Measure delay, loss and throughput and inspect real traffic to diagnose what a network is doing."
          ]
      , resources =
          [ Resource
              "Full course on YouTube: Computer Networking: a Top-Down Approach (UMass Amherst)"
              "https://www.youtube.com/playlist?list=PL1ya5dD_M8uX-BLUF1FEvUNsYWQL5_l0O"
          , Resource
              "Official video lectures page by the authors"
              "https://gaia.cs.umass.edu/kurose_ross/online_lectures.htm"
          , Resource
              "Wireshark labs from the textbook"
              "https://gaia.cs.umass.edu/kurose_ross/wireshark.php"
          , Resource
              "Beej's Guide to Network Programming"
              "https://beej.us/guide/bgnet/"
          ]
      , project =
          "Write a small HTTP server and a reliable transfer protocol on top of UDP, then capture both with Wireshark and explain every header you see."
      }
  , Topic
      { slug = "theory-of-computation"
      , title = "Theory of Computation"
      , track = Theory
      , prereqs = ["discrete-math"]
      , summary =
          "What computers can and cannot do in principle, from finite automata and grammars to undecidability, P versus NP and space complexity."
      , goals =
          [ "Design finite automata, regular expressions and context-free grammars and prove when a language is not regular or not context-free."
          , "Build and reason about Turing machines and prove problems undecidable by reduction."
          , "Classify problems into complexity classes such as P, NP and PSPACE and prove NP-completeness by reduction."
          , "Explain the ideas behind hierarchy theorems, probabilistic computation and interactive proofs."
          ]
      , resources =
          [ Resource
              "Full course on YouTube: MIT 18.404J Theory of Computation (MIT)"
              "https://www.youtube.com/playlist?list=PLUl4u3cNGP60_JNv2MmK3wkOt9syvfQWY"
          , Resource
              "MIT OpenCourseWare 18.404J page with notes and problem sets"
              "https://ocw.mit.edu/courses/18-404j-theory-of-computation-fall-2020/"
          , Resource
              "Computational Complexity: a Modern Approach (draft)"
              "https://theory.cs.princeton.edu/complexity/book.pdf"
          ]
      , project =
          "Write a small simulator that runs DFAs, NFAs and Turing machines from a text description, then use it to test the machines you design for the problem sets."
      }
  , Topic
      { slug = "software-engineering"
      , title = "Software Engineering"
      , track = Software
      , prereqs = ["data-structures", "web-programming"]
      , summary =
          "How to build software with other people that keeps working: version control, processes and agile methods, design patterns, code quality, debugging, testing and requirements."
      , goals =
          [ "Work on a shared codebase with git, branches and code review."
          , "Choose and run a development process, from classic models to agile methods such as Scrum."
          , "Apply common design patterns and code quality practices to keep a codebase easy to change."
          , "Set up automated builds, tests and continuous integration and debug failures methodically."
          ]
      , resources =
          [ Resource
              "Full course on YouTube: Software Engineering (Bauhaus-Universität Weimar)"
              "https://www.youtube.com/playlist?list=PLjEglKdMOevU2STTGq79duxTXDFuO-k1H"
          , Resource
              "Lecture slides for the course (CC BY-NC-SA)"
              "https://github.com/floe/software-engineering"
          , Resource
              "The Missing Semester of Your CS Education (MIT)"
              "https://missing.csail.mit.edu/"
          , Resource
              "Software Engineering at Google, free online book"
              "https://abseil.io/resources/swe-book"
          ]
      , project =
          "With one or two friends, build a small web app in short iterations: write user stories, keep it in git with pull requests, and add unit tests and a continuous integration pipeline that runs on every push."
      }
  , Topic
      { slug = "programming-languages"
      , title = "Programming Languages"
      , track = Languages
      , prereqs = ["program-design"]
      , summary =
          "How different languages model memory, computation and concurrency, comparing the imperative, object-oriented and functional paradigms in C, C++, Scheme, Python and Haskell."
      , goals =
          [ "Explain how C and C++ lay out data, pointers and function calls in memory and on the stack."
          , "Write generic code in C with void pointers and function pointers and manage memory ownership correctly."
          , "Write concurrent programs with threads and semaphores that avoid races and deadlock."
          , "Solve problems in a functional style in Scheme and compare the trade-offs of each paradigm."
          ]
      , resources =
          [ Resource
              "Full course on YouTube: Stanford CS107 Programming Paradigms (Stanford)"
              "https://www.youtube.com/playlist?list=PL9D558D49CA734A02"
          , Resource
              "Stanford Engineering Everywhere CS107 page with handouts and topics"
              "https://see.stanford.edu/Course/CS107"
          , Resource
              "Programming Languages Part A (Dan Grossman, University of Washington)"
              "https://www.coursera.org/learn/programming-languages"
          , Resource
              "Programming Languages: Application and Interpretation"
              "https://www.plai.org/"
          ]
      , project =
          "Implement the same small program, a random sentence generator from a grammar file, in C with generic containers, in Scheme and in Python, and write a short comparison of the three."
      }
  , Topic
      { slug = "computer-security"
      , title = "Computer Security"
      , track = Networks
      , prereqs = ["operating-systems", "computer-networks"]
      , summary =
          "How real systems get attacked and defended, from buffer overflows and sandboxing to web security, TLS, side channels and privacy."
      , goals =
          [ "Write a threat model for a system and spot where its security assumptions can break."
          , "Exploit and defend against memory-safety bugs such as buffer overflows in C programs."
          , "Design systems using privilege separation, capabilities and sandboxing to limit what an attacker can reach."
          , "Explain how web, network and TLS attacks work and which defenses stop them."
          ]
      , resources =
          [ Resource
              "Full course on YouTube: MIT 6.858 Computer Systems Security (MIT)"
              "https://www.youtube.com/playlist?list=PLUl4u3cNGP62K2DjQLRxDNRi0z2IRWnNh"
          , Resource
              "MIT OpenCourseWare 6.858 page with lecture notes"
              "https://ocw.mit.edu/courses/6-858-computer-systems-security-fall-2014/"
          , Resource
              "6.858 Fall 2014 course site with papers and labs"
              "https://css.csail.mit.edu/6.858/2014/"
          , Resource
              "pwn.college, free hands-on security practice"
              "https://pwn.college/"
          ]
      , project =
          "Do the 6.858 labs: exploit buffer overflows in a small web server, then harden it with privilege separation and fix its web vulnerabilities."
      }
  , Topic
      { slug = "artificial-intelligence"
      , title = "Artificial Intelligence"
      , track = Intelligence
      , prereqs = ["algorithms", "probability"]
      , summary =
          "A classic tour of how machines reason, search, satisfy constraints and learn, told through vivid examples by one of the founders of the field."
      , goals =
          [ "You can model a problem as a search space and solve it with depth-first, best-first, branch and bound or A* search."
          , "You can build game-playing programs with minimax and alpha-beta pruning, and solve constraint problems with domain reduction."
          , "You can explain and apply core learning methods such as nearest neighbors, identification trees, neural nets, support vector machines and boosting."
          , "You can reason with uncertainty using probabilistic inference and compare the big architectures proposed for intelligent systems."
          ]
      , resources =
          [ Resource
              "Full course on YouTube: MIT 6.034 Artificial Intelligence (Fall 2010) (MIT)"
              "https://www.youtube.com/playlist?list=PLUl4u3cNGP63gFHB6xb-kVBiQHYe_4hSi"
          , Resource
              "MIT OpenCourseWare page for 6.034 with notes, quizzes and recitations"
              "https://ocw.mit.edu/courses/6-034-artificial-intelligence-fall-2010/"
          , Resource
              "Artificial Intelligence: A Modern Approach, official site with code and exercises"
              "https://aima.cs.berkeley.edu/"
          ]
      , project =
          "Write a program that plays Connect Four with minimax and alpha-beta pruning, then compare how deep it can search with and without move ordering."
      }
  , Topic
      { slug = "machine-learning"
      , title = "Machine Learning"
      , track = Intelligence
      , prereqs = ["linear-algebra", "probability"]
      , summary =
          "A rigorous introduction to machine learning that derives the classic algorithms for supervised, unsupervised and reinforcement learning from the math up."
      , goals =
          [ "You can derive and implement linear regression, logistic regression and generalized linear models trained with gradient descent."
          , "You can use generative models, support vector machines, kernels, decision trees and neural networks, and choose between them for a task."
          , "You can split data, diagnose bias and variance, and run error analysis to decide how to improve a model."
          , "You can apply clustering, EM, PCA and ICA to unlabeled data and solve Markov decision processes with value and policy iteration."
          ]
      , resources =
          [ Resource
              "Full course on YouTube: Stanford CS229 Machine Learning (Autumn 2018) (Stanford)"
              "https://www.youtube.com/playlist?list=PLoROMvodv4rMiGQp3WXShtMGgzqpfVfbU"
          , Resource
              "CS229 official course page with problem sets and notes"
              "https://cs229.stanford.edu/"
          , Resource
              "CS229 main lecture notes (PDF)"
              "https://cs229.stanford.edu/main_notes.pdf"
          ]
      , project =
          "Implement logistic regression, a small neural network and k-means from scratch with NumPy, then compare them on a real dataset using a proper train, validation and test split."
      }
  , Topic
      { slug = "distributed-systems"
      , title = "Distributed Systems"
      , track = Systems
      , prereqs = ["operating-systems", "computer-networks"]
      , summary =
          "How to build systems that keep working across many machines, from RPC and replication to Raft, transactions and real designs like GFS, Spanner and Spark."
      , goals =
          [ "You can explain the core problems of distributed systems: partial failure, concurrency, consistency and performance at scale."
          , "You can implement a replicated state machine with the Raft consensus algorithm and reason about its correctness."
          , "You can compare consistency models and transaction protocols such as two-phase commit, optimistic concurrency control and Spanner's TrueTime."
          , "You can read and critique real system papers like GFS, ZooKeeper, Aurora, Spark and Memcache at Facebook."
          ]
      , resources =
          [ Resource
              "Full course on YouTube: MIT 6.824 Distributed Systems (Spring 2020) (MIT)"
              "https://www.youtube.com/playlist?list=PLrw6a1wE39_tb2fErI4-WkMbsvGQk9_UB"
          , Resource
              "6.824 course page with labs, papers and lecture notes"
              "https://pdos.csail.mit.edu/6.824/"
          , Resource
              "The Raft consensus algorithm, paper and visualizations"
              "https://raft.github.io/"
          ]
      , project =
          "Build a fault-tolerant key-value store on top of your own Raft implementation and test that it survives crashes and network partitions."
      }
  , Topic
      { slug = "compilers"
      , title = "Compilers"
      , track = Languages
      , prereqs = ["programming-languages", "theory-of-computation"]
      , summary =
          "How a compiler turns source code into fast machine code: scanning, parsing, translation, code generation, register allocation, scheduling and optimization."
      , goals =
          [ "Build a scanner from regular expressions by way of NFAs and DFAs."
          , "Write LL(1), recursive descent and LR(1) parsers and use syntax-directed translation to build an intermediate representation."
          , "Generate code for expressions, conditionals and loops and allocate registers locally and globally."
          , "Explain and apply instruction scheduling and classic intermediate-level optimizations."
          ]
      , resources =
          [ Resource
              "Full course on YouTube: Compilers (California State University, Sacramento)"
              "https://www.youtube.com/playlist?list=PL6KMWPQP_DM97Hh0PYNgJord-sANFTI3i"
          , Resource
              "Crafting Interpreters, free online book"
              "https://craftinginterpreters.com/"
          , Resource
              "Stanford Compilers by Alex Aiken on edX"
              "https://www.edx.org/learn/computer-science/stanford-university-compilers"
          , Resource
              "Stanford CS143 Compilers course site"
              "https://web.stanford.edu/class/cs143/"
          ]
      , project =
          "Write a compiler for a small C-like language: a hand-written scanner and recursive descent parser, then code generation to assembly with a simple register allocator."
      }
  , Topic
      { slug = "numerical-methods"
      , title = "Numerical Methods"
      , track = Mathematics
      , prereqs = ["linear-algebra", "calculus"]
      , summary =
          "How computers do continuous math: floating point, root finding, linear systems, quadrature, interpolation, and solving ordinary and partial differential equations, with MATLAB projects."
      , goals =
          [ "You can explain floating point representation and how rounding error and convergence order affect results."
          , "You can find roots of equations and solve linear and nonlinear systems with Newton, Gaussian elimination and LU."
          , "You can integrate and interpolate data numerically with quadrature rules and cubic splines."
          , "You can solve ordinary and partial differential equations with Runge-Kutta, finite differences and iterative methods, and check their stability."
          ]
      , resources =
          [ Resource
              "Full course on YouTube: HKUST Numerical Methods for Engineers (Hong Kong University of Science and Technology)"
              "https://www.youtube.com/playlist?list=PLkZjai-2Jcxn35XnijUtqqEg0Wi5Sn8ab"
          , Resource
              "Numerical Methods for Engineers, free lecture notes by Jeffrey Chasnov (PDF)"
              "https://www.math.hkust.edu.hk/~machas/numerical-methods-for-engineers.pdf"
          , Resource
              "Numerical Methods for Engineers on Coursera, with quizzes and MATLAB assignments"
              "https://www.coursera.org/learn/numerical-methods-engineers"
          , Resource
              "Numerical Algorithms by Justin Solomon, free PDF (MIT)"
              "https://people.csail.mit.edu/jsolomon/share/book/numerical_book.pdf"
          ]
      , project =
          "Simulate heat spreading on a 2D plate with explicit and Crank-Nicolson schemes, show where the explicit scheme becomes unstable, and plot the results as an animation."
      }
  , Topic
      { slug = "performance-engineering"
      , title = "Performance Engineering"
      , track = Software
      , prereqs = ["algorithms", "computer-systems"]
      , summary =
          "How to make software fast on real hardware: work optimization, bit tricks, assembly, multicore parallelism, caches and careful measurement."
      , goals =
          [ "You can measure and profile programs reliably and find where the time really goes."
          , "You can apply work-reducing optimizations, bit hacks and an understanding of the generated assembly to speed up code."
          , "You can write and analyze parallel programs with fork-join parallelism, spot races and reason about work and span."
          , "You can design cache-efficient and cache-oblivious algorithms and choose good memory allocation strategies."
          ]
      , resources =
          [ Resource
              "Full course on YouTube: MIT 6.172 Performance Engineering of Software Systems (Fall 2018) (MIT)"
              "https://www.youtube.com/playlist?list=PLUl4u3cNGP63VIBQVWguXxZZi0566y7Wf"
          , Resource
              "MIT OpenCourseWare page for 6.172 with slides, projects and exams"
              "https://ocw.mit.edu/courses/6-172-performance-engineering-of-software-systems-fall-2018/"
          , Resource
              "Algorithms for Modern Hardware, a free online book on low-level performance"
              "https://en.algorithmica.org/hpc/"
          ]
      , project =
          "Take a naive matrix multiplication in C and make it hundreds of times faster step by step with loop order, tiling, vectorization and parallel loops, measuring each change."
      }
  , Topic
      { slug = "advanced-algorithms"
      , title = "Design and Analysis of Algorithms"
      , track = Algorithms
      , prereqs = ["algorithms", "probability"]
      , summary =
          "Advanced algorithm design: divide and conquer, amortization, randomization, dynamic programming, greedy methods, network flow, linear programming, NP-completeness, approximation and cryptography."
      , goals =
          [ "You can design divide and conquer algorithms such as FFT and analyze them with recurrences."
          , "You can use amortized and randomized analysis to bound the cost of data structures like skip lists and hash tables."
          , "You can model problems as network flows, matchings or linear programs and solve them."
          , "You can prove problems NP-complete and design approximation or fixed-parameter algorithms for them."
          ]
      , resources =
          [ Resource
              "Full course on YouTube: MIT 6.046J Design and Analysis of Algorithms, Spring 2015 (MIT)"
              "https://www.youtube.com/playlist?list=PLUl4u3cNGP6317WaSNfmCvGym2ucw3oGp"
          , Resource
              "MIT OpenCourseWare 6.046J course page with notes, problem sets and exams"
              "https://ocw.mit.edu/courses/6-046j-design-and-analysis-of-algorithms-spring-2015/"
          , Resource
              "Algorithms by Jeff Erickson, free book (University of Illinois)"
              "https://jeffe.cs.illinois.edu/teaching/algorithms/"
          , Resource
              "Algorithms by Jeff Erickson, full PDF"
              "https://jeffe.cs.illinois.edu/teaching/algorithms/book/Algorithms-JeffE.pdf"
          ]
      , project =
          "Implement Edmonds-Karp max flow and use it to solve bipartite matching for a course scheduling problem, then compare it with a linear programming formulation solved by your own simplex."
      }
  , Topic
      { slug = "multivariable-calculus"
      , title = "Multivariable Calculus"
      , track = Mathematics
      , prereqs = ["calculus"]
      , summary =
          "Calculus in several dimensions: vectors and matrices, partial derivatives, multiple integrals and the theorems of Green, Gauss and Stokes."
      , goals =
          [ "Work with vectors, dot and cross products, matrices and equations of lines and planes."
          , "Compute partial derivatives and gradients and solve optimization problems with constraints."
          , "Set up and evaluate double and triple integrals in rectangular, polar, cylindrical and spherical coordinates."
          , "Compute line and surface integrals and apply Green's, the divergence and Stokes' theorems."
          ]
      , resources =
          [ Resource
              "Full course on YouTube: MIT 18.02 Multivariable Calculus (MIT)"
              "https://www.youtube.com/playlist?list=PL4C4C8A7D06566F38"
          , Resource
              "Course page with notes, exams and solutions (MIT OpenCourseWare)"
              "https://ocw.mit.edu/courses/18-02-multivariable-calculus-fall-2007/"
          , Resource
              "Calculus Volume 3, free textbook (OpenStax)"
              "https://openstax.org/details/books/calculus-volume-3"
          ]
      , project =
          "Write a program that plots a 2D vector field, computes line integrals along chosen paths numerically and checks Green's theorem on them."
      }
  , Topic
      { slug = "data-science"
      , title = "Computational Thinking and Data Science"
      , track = Intelligence
      , prereqs = ["intro-programming"]
      , summary =
          "Using Python to solve real problems with optimization, graphs, simulation, statistics and an introduction to machine learning."
      , goals =
          [ "Model problems as optimization or graph search and solve them with Python."
          , "Use random walks and Monte Carlo simulation to answer questions that have no closed form."
          , "Fit models to experimental data and judge results with confidence intervals and standard error."
          , "Apply clustering and classification and recognize common statistical mistakes."
          ]
      , resources =
          [ Resource
              "Full course on YouTube: MIT 6.0002 Introduction to Computational Thinking and Data Science (MIT)"
              "https://www.youtube.com/playlist?list=PLUl4u3cNGP619EG1wp0kT-7rDE_Az5TNd"
          , Resource
              "Course page with slides, code and problem sets (MIT OpenCourseWare)"
              "https://ocw.mit.edu/courses/6-0002-introduction-to-computational-thinking-and-data-science-fall-2016/"
          , Resource
              "Python Data Science Handbook, free online"
              "https://jakevdp.github.io/PythonDataScienceHandbook/"
          ]
      , project =
          "Pick a public dataset, simulate or fit a model to it in Python, report confidence intervals, and train a simple classifier with an honest evaluation."
      }
  , Topic
      { slug = "cryptography"
      , title = "Cryptography"
      , track = Networks
      , prereqs = ["discrete-math", "probability"]
      , summary =
          "Modern applied cryptography from the ground up: stream and block ciphers, RSA, Diffie-Hellman, elliptic curves, hashes, signatures and key management."
      , goals =
          [ "Explain how stream ciphers, DES and AES work and choose a safe mode of operation for a block cipher."
          , "Carry out the number theory behind RSA, Diffie-Hellman and Elgamal and explain why they are hard to break."
          , "Use hash functions, MACs and digital signatures to provide integrity and authentication."
          , "Describe how keys are established and certified in practice, from Kerberos to public-key infrastructure."
          ]
      , resources =
          [ Resource
              "Full course on YouTube: Introduction to Cryptography (Ruhr University Bochum)"
              "https://www.youtube.com/playlist?list=PL3boZvi-wmN6r4HUGUpRSk5uhEcTNfjSS"
          , Resource
              "Understanding Cryptography companion site with slides"
              "https://www.crypto-textbook.com/"
          , Resource
              "The Cryptopals crypto challenges"
              "https://cryptopals.com/"
          , Resource
              "A Graduate Course in Applied Cryptography (Boneh, Shoup)"
              "https://toc.cryptobook.us/"
          ]
      , project =
          "Implement textbook RSA and Diffie-Hellman with your own modular exponentiation, then solve the first two sets of the Cryptopals challenges to break weak constructions."
      }
  , Topic
      { slug = "functional-programming"
      , title = "Functional Programming in Haskell"
      , track = Functional
      , prereqs = ["program-design"]
      , summary =
          "Functional programming in Haskell from first steps to functors, monads and reasoning about programs, in the two Nottingham courses by the author of Programming in Haskell."
      , goals =
          [ "Write Haskell programs with recursion, list comprehensions and higher-order functions."
          , "Declare your own types and type classes and use them to model a problem precisely."
          , "Structure effectful code with functors, applicatives and monads, including interactive and stateful programs."
          , "Prove properties of programs by equational reasoning and induction, and use them to make programs faster."
          ]
      , resources =
          [ Resource
              "Full course on YouTube: Functional Programming in Haskell (University of Nottingham)"
              "https://www.youtube.com/playlist?list=PLF1Z-APd9zK7usPMx3LGMZEHrECUGodd3"
          , Resource
              "Second half on YouTube: Advanced Functional Programming in Haskell (University of Nottingham)"
              "https://www.youtube.com/playlist?list=PLF1Z-APd9zK5uFc8FKr_di9bfsYv8-lbc"
          , Resource
              "Course page with slides and exercises"
              "https://people.cs.nott.ac.uk/pszgmh/pgp.html"
          , Resource
              "Advanced course page with slides and exercises"
              "https://people.cs.nott.ac.uk/pszgmh/afp.html"
          ]
      , project =
          "Write a Sudoku solver and then a small expression parser and evaluator in Haskell, using a State monad for the evaluator and proving one optimisation correct by induction."
      }
  , Topic
      { slug = "deep-learning"
      , title = "Deep Learning"
      , track = Intelligence
      , prereqs = ["machine-learning"]
      , summary =
          "Build neural networks from scratch in code, from a tiny autograd engine to your own GPT, and understand every line of how modern deep learning works."
      , goals =
          [ "You can implement backpropagation from scratch and explain how automatic differentiation computes gradients."
          , "You can build and train character-level language models with MLPs, convolution-like hierarchies and transformers in PyTorch."
          , "You can diagnose training problems by inspecting activations and gradients and fix them with good initialization and normalization."
          , "You can write a GPT model and its tokenizer from scratch and reproduce the training of a small GPT-2."
          ]
      , resources =
          [ Resource
              "Full course on YouTube: Neural Networks: Zero to Hero (Independent)"
              "https://www.youtube.com/playlist?list=PLAqhIrjkxbuWI23v9cThsA9GvCAUhRvKZ"
          , Resource
              "Neural Networks: Zero to Hero course page"
              "https://karpathy.ai/zero-to-hero.html"
          , Resource
              "Lecture notebooks and exercises on GitHub"
              "https://github.com/karpathy/nn-zero-to-hero"
          ]
      , project =
          "Train a small character-level GPT on a text corpus you like, such as song lyrics or source code, and sample new text from it."
      }
  , Topic
      { slug = "computer-graphics"
      , title = "Computer Graphics"
      , track = Interfaces
      , prereqs = ["linear-algebra", "data-structures"]
      , summary =
          "The math and algorithms behind images on a screen: rasterization, transformations, geometry, physically based rendering and animation."
      , goals =
          [ "You can draw triangles with rasterization, handle sampling and antialiasing, and apply 2D and 3D transformations with matrices and quaternions."
          , "You can represent and process surfaces as meshes and accelerate geometric queries with spatial data structures."
          , "You can explain color, radiometry and the rendering equation, and write a Monte Carlo path tracer with variance reduction."
          , "You can animate objects with splines, time integration and simple physics simulation."
          ]
      , resources =
          [ Resource
              "Full course on YouTube: CMU 15-462/662 Computer Graphics (Fall 2020) (CMU)"
              "https://www.youtube.com/playlist?list=PL9_jI1bdZmz2emSh0UQ5iOdT2xRHFHL7E"
          , Resource
              "15-462/662 Fall 2020 course page with slides and assignments"
              "http://15462.courses.cs.cmu.edu/fall2020/"
          , Resource
              "Scotty3D, the course's open source modeling, rendering and animation project"
              "https://github.com/CMU-Graphics/Scotty3D"
          ]
      , project =
          "Write a small path tracer that renders a Cornell box with diffuse and mirror surfaces, soft shadows and importance sampling."
      }
  , Topic
      { slug = "game-development"
      , title = "Game Development"
      , track = Interfaces
      , prereqs = ["intro-programming"]
      , summary =
          "Learn how games are made by rebuilding classics like Pong, Super Mario Bros., Zelda, Pokemon and Portal, first in Lua with LOVE and then in Unity."
      , goals =
          [ "You can structure a game around a game loop, state machines and frame-independent movement."
          , "You can build 2D games with sprites, tile maps, collision detection, physics and procedural generation in Lua with LOVE."
          , "You can design game systems such as entities, AI behaviors, turn-based battles and menus that scale beyond a single screen."
          , "You can build simple 3D games in Unity with C#, including first-person movement, lighting and level design."
          ]
      , resources =
          [ Resource
              "Full course on YouTube: CS50's Introduction to Game Development (2018) (Harvard)"
              "https://www.youtube.com/playlist?list=PLhQjrBD2T383Vx9-4vJYFsJbvZ_D17Qzh"
          , Resource
              "CS50 Games 2018 course page with source code and projects"
              "https://cs50.harvard.edu/games/2018/"
          , Resource
              "LOVE, the free 2D game framework for Lua used in the course"
              "https://love2d.org/"
          ]
      , project =
          "Design and build a small original 2D platformer in LOVE with at least three levels, enemies with simple AI and a title and game over screen."
      }
  , Topic
      { slug = "mobile-apps"
      , title = "Mobile Apps"
      , track = Interfaces
      , prereqs = ["web-programming"]
      , summary =
          "Build native iPhone and iPad apps with Swift and SwiftUI, from your first view to animation, complex layouts, persistence and concurrency."
      , goals =
          [ "You can write idiomatic Swift using value types, protocols, generics and closures."
          , "You can build SwiftUI interfaces with a clean separation between model and views and correct data flow."
          , "You can add animation, gestures and custom shapes, and adapt apps to iPhone, iPad and Mac."
          , "You can persist data with SwiftData and keep apps responsive with Swift concurrency."
          ]
      , resources =
          [ Resource
              "Full course on YouTube: Stanford CS193p iOS Development with SwiftUI (Spring 2025) (Stanford)"
              "https://www.youtube.com/playlist?list=PLoROMvodv4rPHblRXKsJCQs8TLGpiCTrG"
          , Resource
              "CS193p course page with slides, demos and assignments"
              "https://cs193p.stanford.edu/"
          , Resource
              "Apple's official SwiftUI tutorials"
              "https://developer.apple.com/tutorials/swiftui"
          ]
      , project =
          "Build a habit tracker app in SwiftUI that stores habits with SwiftData, shows streaks with a custom animated progress ring and works on both iPhone and iPad."
      }
  ]
