{- FOURMOLU_DISABLE -}
module Lainbit.English.Lessons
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
    [ ( "intro-programming"
      , [ Lesson "Ana Bell (MIT)" "Introduction to computer science and programming with Python" "https://www.youtube.com/watch?v=xAcTmDO6NTI" 64
        , Lesson "Ana Bell (MIT)" "Strings, input/output and branching" "https://www.youtube.com/watch?v=UdEX0E9lIQM" 79
        , Lesson "Ana Bell (MIT)" "Iteration" "https://www.youtube.com/watch?v=lzYrMcI92kw" 47
        , Lesson "Ana Bell (MIT)" "Loops over strings, guess-and-check and binary" "https://www.youtube.com/watch?v=fWNZAw5Bmco" 73
        , Lesson "Ana Bell (MIT)" "Floats and approximation methods" "https://www.youtube.com/watch?v=OF2sr5e7PrY" 47
        , Lesson "Ana Bell (MIT)" "Bisection search" "https://www.youtube.com/watch?v=PJ_5VNvJGtA" 74
        , Lesson "Ana Bell (MIT)" "Decomposition, abstraction and functions" "https://www.youtube.com/watch?v=Qf6OVR8MLnU" 46
        , Lesson "Ana Bell (MIT)" "Functions as objects" "https://www.youtube.com/watch?v=0fEJFRKJN4U" 78
        , Lesson "Ana Bell (MIT)" "Lambda functions, tuples and lists" "https://www.youtube.com/watch?v=h5abkZ_Ch6c" 45
        , Lesson "Ana Bell (MIT)" "Lists and mutability" "https://www.youtube.com/watch?v=Z4bm7xzYpKM" 75
        , Lesson "Ana Bell (MIT)" "Aliasing and cloning" "https://www.youtube.com/watch?v=hpsp-LQurco" 46
        , Lesson "Ana Bell (MIT)" "List comprehension, testing and debugging" "https://www.youtube.com/watch?v=AZBxs3OvFrY" 76
        , Lesson "Ana Bell (MIT)" "Exceptions and assertions" "https://www.youtube.com/watch?v=qT3_7FMuv-U" 43
        , Lesson "Ana Bell (MIT)" "Dictionaries" "https://www.youtube.com/watch?v=lTgLOuaQsvk" 78
        , Lesson "Ana Bell (MIT)" "Recursion" "https://www.youtube.com/watch?v=Bbyp4VRbmyY" 45
        , Lesson "Ana Bell (MIT)" "Recursion on non-numerics" "https://www.youtube.com/watch?v=2XxGplWqXVQ" 78
        , Lesson "Ana Bell (MIT)" "Python classes" "https://www.youtube.com/watch?v=tsMrUdynbQQ" 48
        , Lesson "Ana Bell (MIT)" "More class methods" "https://www.youtube.com/watch?v=gLnCmUkgUQk" 77
        , Lesson "Ana Bell (MIT)" "Inheritance" "https://www.youtube.com/watch?v=rgM7Z9BNm1s" 77
        , Lesson "Ana Bell (MIT)" "Fitness tracker, an object-oriented example" "https://www.youtube.com/watch?v=-wyc5FwzkcM" 79
        , Lesson "Ana Bell (MIT)" "Timing programs and counting operations" "https://www.youtube.com/watch?v=lvp4NfED6K4" 32
        , Lesson "Ana Bell (MIT)" "Big O and Theta" "https://www.youtube.com/watch?v=RJhoT5PEf_0" 81
        , Lesson "Ana Bell (MIT)" "Complexity classes examples" "https://www.youtube.com/watch?v=loX34ct0hxs" 81
        , Lesson "Ana Bell (MIT)" "Sorting algorithms" "https://www.youtube.com/watch?v=R8Rw9mIa7JQ" 48
        , Lesson "Ana Bell (MIT)" "Plotting" "https://www.youtube.com/watch?v=Jov7G7IpuLo" 78
        , Lesson "Ana Bell (MIT)" "List access, hashing, simulations and wrap-up" "https://www.youtube.com/watch?v=4H0GXzQ41t0" 73
        ]
      )
    , ( "developer-tools"
      , [ Lesson "Anish Athalye, Jon Gjengset and Jose Javier Gonzalez Ortiz (MIT)" "Course overview and the shell" "https://www.youtube.com/watch?v=Z56Jmr9Z34Q" 48
        , Lesson "Anish Athalye, Jon Gjengset and Jose Javier Gonzalez Ortiz (MIT)" "Shell tools and scripting" "https://www.youtube.com/watch?v=kgII-YWo3Zw" 49
        , Lesson "Anish Athalye, Jon Gjengset and Jose Javier Gonzalez Ortiz (MIT)" "Editors (Vim)" "https://www.youtube.com/watch?v=a6Q8Na575qc" 48
        , Lesson "Anish Athalye, Jon Gjengset and Jose Javier Gonzalez Ortiz (MIT)" "Data wrangling" "https://www.youtube.com/watch?v=sz_dsktIjt4" 50
        , Lesson "Anish Athalye, Jon Gjengset and Jose Javier Gonzalez Ortiz (MIT)" "Command-line environment" "https://www.youtube.com/watch?v=e8BO_dYxk5c" 56
        , Lesson "Anish Athalye, Jon Gjengset and Jose Javier Gonzalez Ortiz (MIT)" "Version control (git)" "https://www.youtube.com/watch?v=2sjqTHE0zok" 85
        , Lesson "Anish Athalye, Jon Gjengset and Jose Javier Gonzalez Ortiz (MIT)" "Debugging and profiling" "https://www.youtube.com/watch?v=l812pUnKxME" 54
        , Lesson "Anish Athalye, Jon Gjengset and Jose Javier Gonzalez Ortiz (MIT)" "Metaprogramming" "https://www.youtube.com/watch?v=_Ms1Z4xfqv4" 50
        , Lesson "Anish Athalye, Jon Gjengset and Jose Javier Gonzalez Ortiz (MIT)" "Security and cryptography" "https://www.youtube.com/watch?v=tjwobAmnKTo" 61
        , Lesson "Anish Athalye, Jon Gjengset and Jose Javier Gonzalez Ortiz (MIT)" "Potpourri" "https://www.youtube.com/watch?v=JZDt-PRq0uo" 58
        , Lesson "Anish Athalye, Jon Gjengset and Jose Javier Gonzalez Ortiz (MIT)" "Questions and answers" "https://www.youtube.com/watch?v=Wz50FvGG6xU" 54
        ]
      )
    , ( "calculus"
      , [ Lesson "David Jerison (MIT)" "Rate of change" "https://www.youtube.com/watch?v=7K1sB05pE0A" 52
        , Lesson "David Jerison (MIT)" "Limits" "https://www.youtube.com/watch?v=ryLdyDrBfvI" 53
        , Lesson "David Jerison (MIT)" "Derivatives" "https://www.youtube.com/watch?v=kCPVBl953eY" 50
        , Lesson "David Jerison (MIT)" "Chain rule" "https://www.youtube.com/watch?v=4sTKcvYMNxk" 46
        , Lesson "David Jerison (MIT)" "Implicit differentiation" "https://www.youtube.com/watch?v=5q_3FDOkVRQ" 49
        , Lesson "David Jerison (MIT)" "Exponential and log" "https://www.youtube.com/watch?v=9v25gg2qJYE" 48
        , Lesson "David Jerison (MIT)" "Exam 1 review" "https://www.youtube.com/watch?v=eHJuAByQf5A" 51
        , Lesson "David Jerison (MIT)" "Linear and quadratic approximations" "https://www.youtube.com/watch?v=BSAA0akmPEU" 47
        , Lesson "David Jerison (MIT)" "Curve sketching" "https://www.youtube.com/watch?v=eRCN3daFCmU" 52
        , Lesson "David Jerison (MIT)" "Max-min problems" "https://www.youtube.com/watch?v=twzGBqPeW0M" 50
        , Lesson "David Jerison (MIT)" "Related rates" "https://www.youtube.com/watch?v=YN7k_bXXggY" 50
        , Lesson "David Jerison (MIT)" "Newton's method" "https://www.youtube.com/watch?v=sRIDVAcoG5A" 53
        , Lesson "David Jerison (MIT)" "Mean value theorem" "https://www.youtube.com/watch?v=4Q37iOyBq44" 50
        , Lesson "David Jerison (MIT)" "Antiderivatives" "https://www.youtube.com/watch?v=-MI0b4h3rS0" 49
        , Lesson "David Jerison (MIT)" "Differential equations" "https://www.youtube.com/watch?v=60VGKnYBpbg" 45
        , Lesson "David Jerison (MIT)" "Definite integrals" "https://www.youtube.com/watch?v=hjZhPczMkL4" 47
        , Lesson "David Jerison (MIT)" "First fundamental theorem" "https://www.youtube.com/watch?v=1RLctDS2hUQ" 48
        , Lesson "David Jerison (MIT)" "Second fundamental theorem" "https://www.youtube.com/watch?v=Pd2xP5zDsRw" 50
        , Lesson "David Jerison (MIT)" "Applications to logarithms" "https://www.youtube.com/watch?v=_JXPe2J069c" 50
        , Lesson "David Jerison (MIT)" "Volumes" "https://www.youtube.com/watch?v=ShGBRUx2ub8" 50
        , Lesson "David Jerison (MIT)" "Work and probability" "https://www.youtube.com/watch?v=R9a_NHXrBcg" 49
        , Lesson "David Jerison (MIT)" "Numerical integration" "https://www.youtube.com/watch?v=jBkXbAgMj6s" 50
        , Lesson "David Jerison (MIT)" "Exam 3 review" "https://www.youtube.com/watch?v=zUEuKrxgHws" 49
        , Lesson "David Jerison (MIT)" "Trigonometric integrals" "https://www.youtube.com/watch?v=Bv9kVDcj7yo" 47
        , Lesson "David Jerison (MIT)" "Inverse substitution" "https://www.youtube.com/watch?v=CXKoCMVqM9s" 48
        , Lesson "David Jerison (MIT)" "Partial fractions" "https://www.youtube.com/watch?v=HgEqXhsIq_g" 49
        , Lesson "David Jerison (MIT)" "Integration by parts" "https://www.youtube.com/watch?v=aeXp1zC6Hls" 51
        , Lesson "David Jerison (MIT)" "Parametric equations" "https://www.youtube.com/watch?v=TpWQlKHPyJ4" 45
        , Lesson "David Jerison (MIT)" "Polar coordinates" "https://www.youtube.com/watch?v=XRkgBWbWvg4" 49
        , Lesson "David Jerison (MIT)" "Exam 4 review" "https://www.youtube.com/watch?v=BGE3wb7H2PA" 49
        , Lesson "David Jerison (MIT)" "Indeterminate forms" "https://www.youtube.com/watch?v=PNTnmH6jsRI" 49
        , Lesson "David Jerison (MIT)" "Improper integrals" "https://www.youtube.com/watch?v=KhwQKE_tld0" 49
        , Lesson "David Jerison (MIT)" "Infinite series" "https://www.youtube.com/watch?v=MK_0QHbUnIA" 50
        , Lesson "David Jerison (MIT)" "Taylor series" "https://www.youtube.com/watch?v=wOHrNt9ScYs" 48
        , Lesson "David Jerison (MIT)" "Final review" "https://www.youtube.com/watch?v=--lPz7VFnKI" 39
        ]
      )
    , ( "how-computers-work"
      , [ Lesson "Ben Eater" "Overview of the 8-bit computer" "https://www.youtube.com/watch?v=HyznrdDSSGM" 7
        , Lesson "Ben Eater" "Astable 555 timer clock" "https://www.youtube.com/watch?v=kRlSFm519Bo" 28
        , Lesson "Ben Eater" "Monostable 555 timer" "https://www.youtube.com/watch?v=81BgFhm2vz8" 13
        , Lesson "Ben Eater" "Bistable 555 timer" "https://www.youtube.com/watch?v=WCwJNnx36Rk" 11
        , Lesson "Ben Eater" "Clock logic" "https://www.youtube.com/watch?v=SmQ5K7UQPMM" 11
        , Lesson "Ben Eater" "SR latch" "https://www.youtube.com/watch?v=KM0DdEaY5sY" 13
        , Lesson "Ben Eater" "D latch" "https://www.youtube.com/watch?v=peCh_859q7Q" 9
        , Lesson "Ben Eater" "D flip-flop" "https://www.youtube.com/watch?v=YW-_GkUguMM" 16
        , Lesson "Ben Eater" "Bus architecture and register transfers" "https://www.youtube.com/watch?v=QzWW-CBugZo" 10
        , Lesson "Ben Eater" "Tri-state logic" "https://www.youtube.com/watch?v=faAjse109Q8" 9
        , Lesson "Ben Eater" "Designing and building a 1-bit register" "https://www.youtube.com/watch?v=-arYx_oVIj8" 20
        , Lesson "Ben Eater" "Building an 8-bit register" "https://www.youtube.com/watch?v=CiMaWbz_6E8" 10
        , Lesson "Ben Eater" "Testing the registers" "https://www.youtube.com/watch?v=9WE3Obdjtv0" 11
        , Lesson "Ben Eater" "Two's complement negative numbers" "https://www.youtube.com/watch?v=4qH4unVtJkE" 14
        , Lesson "Ben Eater" "ALU design" "https://www.youtube.com/watch?v=mOVOS9AjgFs" 15
        , Lesson "Ben Eater" "Building the ALU" "https://www.youtube.com/watch?v=S-3fXU3FZQc" 16
        , Lesson "Ben Eater" "Troubleshooting the ALU" "https://www.youtube.com/watch?v=U7Q8-2YZTUU" 15
        , Lesson "Ben Eater" "Testing the ALU" "https://www.youtube.com/watch?v=4nCMDvnR2Fg" 6
        , Lesson "Ben Eater" "RAM intro" "https://www.youtube.com/watch?v=FnxPIZR1ybs" 14
        , Lesson "Ben Eater" "RAM module build, part 1" "https://www.youtube.com/watch?v=uYXwCBo40iA" 14
        , Lesson "Ben Eater" "RAM module build, part 2" "https://www.youtube.com/watch?v=KNve2LCcSRc" 21
        , Lesson "Ben Eater" "RAM module build, part 3" "https://www.youtube.com/watch?v=5rl1tEFXKt0" 14
        , Lesson "Ben Eater" "RAM module testing and troubleshooting" "https://www.youtube.com/watch?v=Vw3uDOUJRGw" 17
        , Lesson "Ben Eater" "JK flip-flop" "https://www.youtube.com/watch?v=F1OC5e7Tn_o" 10
        , Lesson "Ben Eater" "JK flip-flop racing" "https://www.youtube.com/watch?v=st3mUEub99E" 12
        , Lesson "Ben Eater" "Master-slave JK flip-flop" "https://www.youtube.com/watch?v=rXHSB5w7CyE" 13
        , Lesson "Ben Eater" "Binary counter" "https://www.youtube.com/watch?v=exGEmA67dNc" 5
        , Lesson "Ben Eater" "Program counter design" "https://www.youtube.com/watch?v=g_1HyxBzjl0" 9
        , Lesson "Ben Eater" "Program counter build" "https://www.youtube.com/watch?v=tNwU7pK_3tk" 8
        , Lesson "Ben Eater" "Designing a 7-segment hex decoder" "https://www.youtube.com/watch?v=7zffjsXqATg" 16
        , Lesson "Ben Eater" "Using an EEPROM to replace combinational logic" "https://www.youtube.com/watch?v=BA12Z7gQ4P0" 25
        , Lesson "Ben Eater" "Building an Arduino EEPROM programmer" "https://www.youtube.com/watch?v=K88pgWhEb1M" 58
        , Lesson "Ben Eater" "Building a decimal display" "https://www.youtube.com/watch?v=dLh1n2dErzE" 33
        , Lesson "Ben Eater" "Connecting the bus" "https://www.youtube.com/watch?v=-6JAgFWCL9w" 19
        , Lesson "Ben Eater" "CPU control signal overview" "https://www.youtube.com/watch?v=AwUirxi9eBg" 13
        , Lesson "Ben Eater" "CPU control logic, part 1" "https://www.youtube.com/watch?v=dXdoim96v5A" 28
        , Lesson "Ben Eater" "CPU control logic, part 2" "https://www.youtube.com/watch?v=X7rCxs1ppyY" 18
        , Lesson "Ben Eater" "CPU control logic, part 3" "https://www.youtube.com/watch?v=dHWFpkGsxOs" 44
        , Lesson "Ben Eater" "Reset circuit and power supply tips" "https://www.youtube.com/watch?v=HtFro0UKqkk" 18
        , Lesson "Ben Eater" "Reprogramming CPU microcode with an Arduino" "https://www.youtube.com/watch?v=JUVt_KYAp-I" 31
        , Lesson "Ben Eater" "Adding more machine language instructions" "https://www.youtube.com/watch?v=FCscQGBIL-Y" 19
        , Lesson "Ben Eater" "Making a computer Turing complete" "https://www.youtube.com/watch?v=AqNDk_UJW4k" 18
        , Lesson "Ben Eater" "CPU flags register" "https://www.youtube.com/watch?v=ObnosznZvHY" 29
        , Lesson "Ben Eater" "Conditional jump instructions" "https://www.youtube.com/watch?v=Zg1NdPKoosU" 43
        ]
      )
    , ( "program-design"
      , [ Lesson "Hal Abelson and Gerald Jay Sussman (MIT)" "Overview and introduction to Lisp" "https://www.youtube.com/watch?v=-J_xL4IGhJA" 73
        , Lesson "Hal Abelson and Gerald Jay Sussman (MIT)" "Procedures and processes, the substitution model" "https://www.youtube.com/watch?v=V_7mmwpgJHU" 58
        , Lesson "Hal Abelson and Gerald Jay Sussman (MIT)" "Higher-order procedures" "https://www.youtube.com/watch?v=eJeMOEiHv8c" 61
        , Lesson "Hal Abelson and Gerald Jay Sussman (MIT)" "Compound data" "https://www.youtube.com/watch?v=DrFkf-T-6Co" 77
        , Lesson "Hal Abelson and Gerald Jay Sussman (MIT)" "Henderson Escher example" "https://www.youtube.com/watch?v=PEwZL3H2oKg" 75
        , Lesson "Hal Abelson and Gerald Jay Sussman (MIT)" "Symbolic differentiation, quotation" "https://www.youtube.com/watch?v=bV87UzKMRtE" 44
        , Lesson "Hal Abelson and Gerald Jay Sussman (MIT)" "Pattern matching and rule-based substitution" "https://www.youtube.com/watch?v=_fXQ1SwKjDg" 63
        , Lesson "Hal Abelson and Gerald Jay Sussman (MIT)" "Generic operators" "https://www.youtube.com/watch?v=OscT4N2qq7o" 84
        , Lesson "Hal Abelson and Gerald Jay Sussman (MIT)" "Assignment, state and side effects" "https://www.youtube.com/watch?v=dO1aqPBJCPg" 75
        , Lesson "Hal Abelson and Gerald Jay Sussman (MIT)" "Computational objects" "https://www.youtube.com/watch?v=yedzRWhi-9E" 65
        , Lesson "Hal Abelson and Gerald Jay Sussman (MIT)" "Streams, part 1" "https://www.youtube.com/watch?v=JkGKLILLy0I" 67
        , Lesson "Hal Abelson and Gerald Jay Sussman (MIT)" "Streams, part 2" "https://www.youtube.com/watch?v=qp05AtXbOP0" 63
        , Lesson "Hal Abelson and Gerald Jay Sussman (MIT)" "Metacircular evaluator, part 1" "https://www.youtube.com/watch?v=aAlR3cezPJg" 85
        , Lesson "Hal Abelson and Gerald Jay Sussman (MIT)" "Metacircular evaluator, part 2" "https://www.youtube.com/watch?v=QVEOq5k6Xi0" 60
        , Lesson "Hal Abelson and Gerald Jay Sussman (MIT)" "Logic programming, part 1" "https://www.youtube.com/watch?v=rCqMiPk1BJE" 42
        , Lesson "Hal Abelson and Gerald Jay Sussman (MIT)" "Logic programming, part 2" "https://www.youtube.com/watch?v=GReBwkGFZcs" 69
        , Lesson "Hal Abelson and Gerald Jay Sussman (MIT)" "Register machines" "https://www.youtube.com/watch?v=cIc8ZBMcqAc" 72
        , Lesson "Hal Abelson and Gerald Jay Sussman (MIT)" "Explicit-control evaluator" "https://www.youtube.com/watch?v=Z8-qWEEwTCk" 71
        , Lesson "Hal Abelson and Gerald Jay Sussman (MIT)" "Compilation" "https://www.youtube.com/watch?v=TqO6V3qR9Ws" 46
        , Lesson "Hal Abelson and Gerald Jay Sussman (MIT)" "Storage allocation and garbage collection" "https://www.youtube.com/watch?v=AbK4bZhUk48" 59
        ]
      )
    , ( "discrete-math"
      , [ Lesson "Tom Leighton and Marten van Dijk (MIT)" "Introduction and proofs" "https://www.youtube.com/watch?v=L3LMbpZIKhQ" 44
        , Lesson "Tom Leighton and Marten van Dijk (MIT)" "Induction" "https://www.youtube.com/watch?v=z8HKWUWS-lA" 79
        , Lesson "Tom Leighton and Marten van Dijk (MIT)" "Strong induction" "https://www.youtube.com/watch?v=NuGDkmwEObM" 82
        , Lesson "Tom Leighton and Marten van Dijk (MIT)" "Number theory, part 1" "https://www.youtube.com/watch?v=NuY7szYSXSw" 80
        , Lesson "Tom Leighton and Marten van Dijk (MIT)" "Number theory, part 2" "https://www.youtube.com/watch?v=XX7ePR21Ook" 79
        , Lesson "Tom Leighton and Marten van Dijk (MIT)" "Graph theory and coloring" "https://www.youtube.com/watch?v=h9wxtqoa1jY" 83
        , Lesson "Tom Leighton and Marten van Dijk (MIT)" "Matching problems" "https://www.youtube.com/watch?v=5RSMLgy06Ew" 83
        , Lesson "Tom Leighton and Marten van Dijk (MIT)" "Minimum spanning trees" "https://www.youtube.com/watch?v=GJpt_3ie4WU" 83
        , Lesson "Tom Leighton and Marten van Dijk (MIT)" "Communication networks" "https://www.youtube.com/watch?v=bTyxpoi2dmM" 83
        , Lesson "Tom Leighton and Marten van Dijk (MIT)" "Graph theory, part 3" "https://www.youtube.com/watch?v=DOIp5D7VMS4" 83
        , Lesson "Tom Leighton and Marten van Dijk (MIT)" "Relations, partial orders and scheduling" "https://www.youtube.com/watch?v=1nScXLQAQ9A" 64
        , Lesson "Tom Leighton and Marten van Dijk (MIT)" "Sums" "https://www.youtube.com/watch?v=fAeShezAGLE" 78
        , Lesson "Tom Leighton and Marten van Dijk (MIT)" "Sums and asymptotics" "https://www.youtube.com/watch?v=X9eErxRjQEI" 84
        , Lesson "Tom Leighton and Marten van Dijk (MIT)" "Divide and conquer recurrences" "https://www.youtube.com/watch?v=Kqf0uO0oV6s" 83
        , Lesson "Tom Leighton and Marten van Dijk (MIT)" "Linear recurrences" "https://www.youtube.com/watch?v=TWBB-JlmYUc" 78
        , Lesson "Tom Leighton and Marten van Dijk (MIT)" "Counting rules, part 1" "https://www.youtube.com/watch?v=pNt5Ll6hGqo" 80
        , Lesson "Tom Leighton and Marten van Dijk (MIT)" "Counting rules, part 2" "https://www.youtube.com/watch?v=09yIb3VHhMI" 85
        , Lesson "Tom Leighton and Marten van Dijk (MIT)" "Introduction to probability" "https://www.youtube.com/watch?v=SmFwFdESMHI" 84
        , Lesson "Tom Leighton and Marten van Dijk (MIT)" "Conditional probability" "https://www.youtube.com/watch?v=E6FbvM-FGZ8" 82
        , Lesson "Tom Leighton and Marten van Dijk (MIT)" "Independence" "https://www.youtube.com/watch?v=l1BCv3qqW4A" 82
        , Lesson "Tom Leighton and Marten van Dijk (MIT)" "Random variables" "https://www.youtube.com/watch?v=MOfhhFaQdjw" 83
        , Lesson "Tom Leighton and Marten van Dijk (MIT)" "Expectation, part 1" "https://www.youtube.com/watch?v=gGlMSe7uEkA" 84
        , Lesson "Tom Leighton and Marten van Dijk (MIT)" "Expectation, part 2" "https://www.youtube.com/watch?v=oI9fMUqgfxY" 84
        , Lesson "Tom Leighton and Marten van Dijk (MIT)" "Large deviations" "https://www.youtube.com/watch?v=q4mwO2qS2z4" 83
        , Lesson "Tom Leighton and Marten van Dijk (MIT)" "Random walks" "https://www.youtube.com/watch?v=56iFMY8QW2k" 78
        ]
      )
    , ( "web-programming"
      , [ Lesson "Brian Yu (Harvard)" "Git" "https://www.youtube.com/watch?v=1u2qu-EmIRc" 104
        , Lesson "Brian Yu (Harvard)" "HTML and CSS" "https://www.youtube.com/watch?v=XQs5KcUj-Do" 103
        , Lesson "Brian Yu (Harvard)" "Flask" "https://www.youtube.com/watch?v=j5wysXqaIV8" 106
        , Lesson "Brian Yu (Harvard)" "SQL" "https://www.youtube.com/watch?v=Eda-NmcE5mQ" 107
        , Lesson "Brian Yu (Harvard)" "ORMs and APIs" "https://www.youtube.com/watch?v=24Kf3v7kZyE" 104
        , Lesson "Brian Yu (Harvard)" "JavaScript" "https://www.youtube.com/watch?v=xMs4ER1rcLg" 107
        , Lesson "Brian Yu (Harvard)" "Front ends" "https://www.youtube.com/watch?v=ZRV7JCXAFTs" 107
        , Lesson "Brian Yu (Harvard)" "Django" "https://www.youtube.com/watch?v=ZjAMRnCu-84" 101
        , Lesson "Brian Yu (Harvard)" "Testing and CI/CD" "https://www.youtube.com/watch?v=alMRNeRJKUE" 101
        , Lesson "Brian Yu (Harvard)" "GitHub and Travis CI" "https://www.youtube.com/watch?v=2A7nVdAoqqk" 81
        , Lesson "Brian Yu (Harvard)" "Scalability" "https://www.youtube.com/watch?v=QkEBn8lEERU" 77
        , Lesson "Brian Yu (Harvard)" "Security" "https://www.youtube.com/watch?v=9dLTFp-1w_A" 85
        ]
      )
    , ( "data-structures"
      , [ Lesson "Josh Hug and Kay Ousterhout (UC Berkeley)" "Welcome to 61B, intro to Java" "https://www.youtube.com/watch?v=x5ZT_oSxXUw" 54
        , Lesson "Josh Hug and Kay Ousterhout (UC Berkeley)" "Defining and using classes, lists" "https://www.youtube.com/watch?v=3XGB1dsg62E" 54
        , Lesson "Josh Hug and Kay Ousterhout (UC Berkeley)" "Lists, arrays, maps and references" "https://www.youtube.com/watch?v=ZumKK42NHbc" 54
        , Lesson "Josh Hug and Kay Ousterhout (UC Berkeley)" "Testing" "https://www.youtube.com/watch?v=ZXDTUagGPRY" 54
        , Lesson "Josh Hug and Kay Ousterhout (UC Berkeley)" "Packages, recursion and IntLists" "https://www.youtube.com/watch?v=4Buta_Cw9fY" 51
        , Lesson "Josh Hug and Kay Ousterhout (UC Berkeley)" "Doubly linked lists and basic array lists" "https://www.youtube.com/watch?v=lSgta6_emBc" 54
        , Lesson "Josh Hug and Kay Ousterhout (UC Berkeley)" "Resizing and circular arrays" "https://www.youtube.com/watch?v=OghHfO5snmQ" 54
        , Lesson "Josh Hug and Kay Ousterhout (UC Berkeley)" "Interface and implementation inheritance" "https://www.youtube.com/watch?v=KNxSuvW_OCA" 54
        , Lesson "Josh Hug and Kay Ousterhout (UC Berkeley)" "Iterators, iterables and equals" "https://www.youtube.com/watch?v=pQe6kHPRL0U" 54
        , Lesson "Josh Hug and Kay Ousterhout (UC Berkeley)" "Subtype polymorphism, comparables and comparators" "https://www.youtube.com/watch?v=GBHnvXfNfU0" 54
        , Lesson "Josh Hug and Kay Ousterhout (UC Berkeley)" "Asymptotics, part 1" "https://www.youtube.com/watch?v=81w_vPohulg" 54
        , Lesson "Josh Hug and Kay Ousterhout (UC Berkeley)" "Disjoint sets" "https://www.youtube.com/watch?v=PFAdowX3K6s" 54
        , Lesson "Josh Hug and Kay Ousterhout (UC Berkeley)" "Asymptotics, part 2" "https://www.youtube.com/watch?v=o5dQz4ylVP4" 54
        , Lesson "Josh Hug and Kay Ousterhout (UC Berkeley)" "Asymptotics, part 3" "https://www.youtube.com/watch?v=VSPMkSMQUqQ" 54
        , Lesson "Josh Hug and Kay Ousterhout (UC Berkeley)" "Sets, extends and binary search trees" "https://www.youtube.com/watch?v=a-a1Jer5oJw" 54
        , Lesson "Josh Hug and Kay Ousterhout (UC Berkeley)" "B-trees" "https://www.youtube.com/watch?v=z1q1imA6coI" 54
        , Lesson "Josh Hug and Kay Ousterhout (UC Berkeley)" "Red-black trees" "https://www.youtube.com/watch?v=KdhsP3ReBLI" 54
        , Lesson "Josh Hug and Kay Ousterhout (UC Berkeley)" "Heaps, priority queues and tree representations" "https://www.youtube.com/watch?v=O88fDtgdWSs" 54
        , Lesson "Josh Hug and Kay Ousterhout (UC Berkeley)" "Tree and graph traversals" "https://www.youtube.com/watch?v=tSKAavhugls" 54
        , Lesson "Josh Hug and Kay Ousterhout (UC Berkeley)" "Graph traversals and implementations" "https://www.youtube.com/watch?v=w3VRoZ6fmBg" 54
        , Lesson "Josh Hug and Kay Ousterhout (UC Berkeley)" "Shortest paths" "https://www.youtube.com/watch?v=A6VcwvmBENM" 54
        , Lesson "Josh Hug and Kay Ousterhout (UC Berkeley)" "Minimum spanning trees" "https://www.youtube.com/watch?v=1IG_ny5CORQ" 54
        , Lesson "Josh Hug and Kay Ousterhout (UC Berkeley)" "Directed acyclic graphs" "https://www.youtube.com/watch?v=Hwbg6-R37ac" 54
        , Lesson "Josh Hug and Kay Ousterhout (UC Berkeley)" "Hashing, part 1" "https://www.youtube.com/watch?v=CbzDbGwrQRQ" 54
        , Lesson "Josh Hug and Kay Ousterhout (UC Berkeley)" "Hashing, part 2" "https://www.youtube.com/watch?v=KjbQH6myVmw" 54
        , Lesson "Josh Hug and Kay Ousterhout (UC Berkeley)" "Tries" "https://www.youtube.com/watch?v=peqlzvOSf_Q" 54
        , Lesson "Josh Hug and Kay Ousterhout (UC Berkeley)" "Software engineering, part 1" "https://www.youtube.com/watch?v=76M2z87CxXY" 54
        , Lesson "Josh Hug and Kay Ousterhout (UC Berkeley)" "Software engineering, part 2" "https://www.youtube.com/watch?v=BRsuHSQ800U" 74
        , Lesson "Josh Hug and Kay Ousterhout (UC Berkeley)" "Basic sorts" "https://www.youtube.com/watch?v=lzag844x4mc" 54
        , Lesson "Josh Hug and Kay Ousterhout (UC Berkeley)" "Insertion sort and intro to quicksort" "https://www.youtube.com/watch?v=ON1mvnN8V5Y" 54
        , Lesson "Josh Hug and Kay Ousterhout (UC Berkeley)" "Quicksort" "https://www.youtube.com/watch?v=8EydCt2HCHg" 54
        , Lesson "Josh Hug and Kay Ousterhout (UC Berkeley)" "Sorting and algorithmic bounds" "https://www.youtube.com/watch?v=h4Gq078qXRM" 54
        , Lesson "Josh Hug and Kay Ousterhout (UC Berkeley)" "Radix sorts" "https://www.youtube.com/watch?v=ytNQpHoE_8s" 54
        , Lesson "Josh Hug and Kay Ousterhout (UC Berkeley)" "The social implications of computing" "https://www.youtube.com/watch?v=xZ1s02wVFGA" 54
        , Lesson "Josh Hug and Kay Ousterhout (UC Berkeley)" "Software engineering, part 3: AI in software engineering" "https://www.youtube.com/watch?v=FMgG5u3-wlo" 54
        , Lesson "Josh Hug and Kay Ousterhout (UC Berkeley)" "Compression" "https://www.youtube.com/watch?v=y1yWwn1HNpM" 54
        , Lesson "Josh Hug and Kay Ousterhout (UC Berkeley)" "Summary and what comes next" "https://www.youtube.com/watch?v=VUL93byf1FI" 39
        ]
      )
    , ( "linear-algebra"
      , [ Lesson "Gilbert Strang (MIT)" "The geometry of linear equations" "https://www.youtube.com/watch?v=J7DzL2_Na80" 40
        , Lesson "Gilbert Strang (MIT)" "Elimination with matrices" "https://www.youtube.com/watch?v=QVKj3LADCnA" 48
        , Lesson "Gilbert Strang (MIT)" "Multiplication and inverse matrices" "https://www.youtube.com/watch?v=FX4C-JpTFgY" 47
        , Lesson "Gilbert Strang (MIT)" "Factorization into A = LU" "https://www.youtube.com/watch?v=MsIvs_6vC38" 48
        , Lesson "Gilbert Strang (MIT)" "Transposes, permutations, spaces R^n" "https://www.youtube.com/watch?v=JibVXBElKL0" 48
        , Lesson "Gilbert Strang (MIT)" "Column space and nullspace" "https://www.youtube.com/watch?v=8o5Cmfpeo6g" 46
        , Lesson "Gilbert Strang (MIT)" "Solving Ax = 0: pivot variables, special solutions" "https://www.youtube.com/watch?v=VqP2tREMvt0" 43
        , Lesson "Gilbert Strang (MIT)" "Solving Ax = b: row reduced form R" "https://www.youtube.com/watch?v=9Q1q7s1jTzU" 47
        , Lesson "Gilbert Strang (MIT)" "Independence, basis and dimension" "https://www.youtube.com/watch?v=yjBerM5jWsc" 50
        , Lesson "Gilbert Strang (MIT)" "The four fundamental subspaces" "https://www.youtube.com/watch?v=nHlE7EgJFds" 49
        , Lesson "Gilbert Strang (MIT)" "Matrix spaces, rank 1, small world graphs" "https://www.youtube.com/watch?v=2IdtqGM6KWU" 46
        , Lesson "Gilbert Strang (MIT)" "Graphs, networks, incidence matrices" "https://www.youtube.com/watch?v=6-wh6yvk6uc" 48
        , Lesson "Gilbert Strang (MIT)" "Orthogonal vectors and subspaces" "https://www.youtube.com/watch?v=YzZUIYRCE38" 50
        , Lesson "Gilbert Strang (MIT)" "Projections onto subspaces" "https://www.youtube.com/watch?v=Y_Ac6KiQ1t0" 49
        , Lesson "Gilbert Strang (MIT)" "Projection matrices and least squares" "https://www.youtube.com/watch?v=osh80YCg_GM" 48
        , Lesson "Gilbert Strang (MIT)" "Orthogonal matrices and Gram-Schmidt" "https://www.youtube.com/watch?v=0MtwqhIwdrI" 49
        , Lesson "Gilbert Strang (MIT)" "Properties of determinants" "https://www.youtube.com/watch?v=srxexLishgY" 49
        , Lesson "Gilbert Strang (MIT)" "Determinant formulas and cofactors" "https://www.youtube.com/watch?v=23LLB9mNJvc" 53
        , Lesson "Gilbert Strang (MIT)" "Cramer's rule, inverse matrix and volume" "https://www.youtube.com/watch?v=QNpj-gOXW9M" 51
        , Lesson "Gilbert Strang (MIT)" "Eigenvalues and eigenvectors" "https://www.youtube.com/watch?v=cdZnhQjJu4I" 51
        , Lesson "Gilbert Strang (MIT)" "Diagonalization and powers of A" "https://www.youtube.com/watch?v=13r9QY6cmjc" 52
        , Lesson "Gilbert Strang (MIT)" "Differential equations and exp(At)" "https://www.youtube.com/watch?v=IZqwi0wJovM" 51
        , Lesson "Gilbert Strang (MIT)" "Markov matrices, Fourier series" "https://www.youtube.com/watch?v=lGGDIGizcQ0" 51
        , Lesson "Gilbert Strang (MIT)" "Symmetric matrices and positive definiteness" "https://www.youtube.com/watch?v=UCc9q_cAhho" 44
        , Lesson "Gilbert Strang (MIT)" "Complex matrices, fast Fourier transform" "https://www.youtube.com/watch?v=M0Sa8fLOajA" 48
        , Lesson "Gilbert Strang (MIT)" "Positive definite matrices and minima" "https://www.youtube.com/watch?v=vF7eyJ2g3kU" 51
        , Lesson "Gilbert Strang (MIT)" "Similar matrices and Jordan form" "https://www.youtube.com/watch?v=TSdXJw83kyA" 46
        , Lesson "Gilbert Strang (MIT)" "Singular value decomposition" "https://www.youtube.com/watch?v=TX_vooSnhm8" 40
        , Lesson "Gilbert Strang (MIT)" "Linear transformations and their matrices" "https://www.youtube.com/watch?v=Ts3o2I8_Mxc" 49
        , Lesson "Gilbert Strang (MIT)" "Change of basis, image compression" "https://www.youtube.com/watch?v=0h43aV4aH7I" 50
        , Lesson "Gilbert Strang (MIT)" "Left and right inverses, pseudoinverse" "https://www.youtube.com/watch?v=Go2aLo7ZOlU" 42
        ]
      )
    , ( "computer-architecture"
      , [ Lesson "Onur Mutlu (ETH Zurich)" "Introduction and basics" "https://www.youtube.com/watch?v=VcKjvwD930o" 106
        , Lesson "Onur Mutlu (ETH Zurich)" "Tradeoffs, metrics and combinational logic, part 1" "https://www.youtube.com/watch?v=pRLFHaG6hK8" 108
        , Lesson "Onur Mutlu (ETH Zurich)" "Combinational logic, part 2" "https://www.youtube.com/watch?v=M-8KpveWi5M" 106
        , Lesson "Onur Mutlu (ETH Zurich)" "Sequential logic design" "https://www.youtube.com/watch?v=ZOOiSTLxrpY" 108
        , Lesson "Onur Mutlu (ETH Zurich)" "Sequential logic design, part 2, and hardware description languages" "https://www.youtube.com/watch?v=AFK2nL8aaZk" 106
        , Lesson "Onur Mutlu (ETH Zurich)" "Timing and verification" "https://www.youtube.com/watch?v=EZ6DFDuSBrM" 102
        , Lesson "Onur Mutlu (ETH Zurich)" "Verification and testing" "https://www.youtube.com/watch?v=qGO5w9KZiHQ" 31
        , Lesson "Onur Mutlu (ETH Zurich)" "Von Neumann model and instruction set architectures" "https://www.youtube.com/watch?v=QXhTd5LP8pM" 107
        , Lesson "Onur Mutlu (ETH Zurich)" "Instruction set architectures, part 2" "https://www.youtube.com/watch?v=l5ckuOkVtBY" 106
        , Lesson "Onur Mutlu (ETH Zurich)" "ISA and microarchitecture tradeoffs" "https://www.youtube.com/watch?v=0RcenL_XpPs" 107
        , Lesson "Onur Mutlu (ETH Zurich)" "Assembly programming" "https://www.youtube.com/watch?v=oYaxD1j6MOU" 40
        , Lesson "Onur Mutlu (ETH Zurich)" "Microarchitecture fundamentals and design" "https://www.youtube.com/watch?v=SX2xMDV2lAA" 107
        , Lesson "Onur Mutlu (ETH Zurich)" "Multi-cycle microarchitecture design" "https://www.youtube.com/watch?v=49zRKmEXAcE" 111
        , Lesson "Onur Mutlu (ETH Zurich)" "Pipelining" "https://www.youtube.com/watch?v=jBcFKHG1hBU" 110
        , Lesson "Onur Mutlu (ETH Zurich)" "Pipelined processor design: data and control dependence handling" "https://www.youtube.com/watch?v=523JOL6jck0" 107
        , Lesson "Onur Mutlu (ETH Zurich)" "Precise exceptions and register renaming" "https://www.youtube.com/watch?v=nkWVrZqW584" 107
        , Lesson "Onur Mutlu (ETH Zurich)" "Out-of-order execution" "https://www.youtube.com/watch?v=AhtIrJNSQws" 110
        , Lesson "Onur Mutlu (ETH Zurich)" "Load-store handling in out-of-order execution" "https://www.youtube.com/watch?v=UZAjQXUwzT4" 24
        , Lesson "Onur Mutlu (ETH Zurich)" "Superscalar execution and branch prediction" "https://www.youtube.com/watch?v=PWGKttldt_M" 106
        , Lesson "Onur Mutlu (ETH Zurich)" "Advanced branch prediction" "https://www.youtube.com/watch?v=g9H_79ITdbM" 111
        , Lesson "Onur Mutlu (ETH Zurich)" "VLIW and systolic array architectures" "https://www.youtube.com/watch?v=Ayo8uVPvjyw" 109
        , Lesson "Onur Mutlu (ETH Zurich)" "SIMD architectures: vector and array processors" "https://www.youtube.com/watch?v=gkMaO3yJMz0" 113
        , Lesson "Onur Mutlu (ETH Zurich)" "Decoupled access-execute" "https://www.youtube.com/watch?v=6gh7tWf3xgM" 12
        , Lesson "Onur Mutlu (ETH Zurich)" "GPU architectures" "https://www.youtube.com/watch?v=UFD8K-lprbQ" 110
        , Lesson "Onur Mutlu (ETH Zurich)" "Memory organization and technology" "https://www.youtube.com/watch?v=CDOOxhRBMIY" 111
        , Lesson "Onur Mutlu (ETH Zurich)" "Memory hierarchy and caches" "https://www.youtube.com/watch?v=1zXDoDDkICQ" 111
        , Lesson "Onur Mutlu (ETH Zurich)" "Cache design and management" "https://www.youtube.com/watch?v=b7y3rN-NX5E" 110
        , Lesson "Onur Mutlu (ETH Zurich)" "Prefetching" "https://www.youtube.com/watch?v=cLTCEOrB428" 107
        , Lesson "Onur Mutlu (ETH Zurich)" "Advanced prefetching and virtual memory" "https://www.youtube.com/watch?v=NoujNpqvPmk" 108
        , Lesson "Onur Mutlu (ETH Zurich)" "Virtual memory and future computing architectures" "https://www.youtube.com/watch?v=UaS0oqgWiIk" 110
        , Lesson "Onur Mutlu (ETH Zurich)" "Virtual memory: issues and examples" "https://www.youtube.com/watch?v=XqAiRrZiEdY" 28
        ]
      )
    , ( "algorithms"
      , [ Lesson "Erik Demaine, Jason Ku and Justin Solomon (MIT)" "Algorithms and computation" "https://www.youtube.com/watch?v=ZA-tUyM_y7s" 46
        , Lesson "Erik Demaine, Jason Ku and Justin Solomon (MIT)" "Data structures and dynamic arrays" "https://www.youtube.com/watch?v=CHhwJjR0mZA" 50
        , Lesson "Erik Demaine, Jason Ku and Justin Solomon (MIT)" "Sets and sorting" "https://www.youtube.com/watch?v=oS9aPzUNG-s" 53
        , Lesson "Erik Demaine, Jason Ku and Justin Solomon (MIT)" "Hashing" "https://www.youtube.com/watch?v=Nu8YGneFCWE" 53
        , Lesson "Erik Demaine, Jason Ku and Justin Solomon (MIT)" "Linear sorting" "https://www.youtube.com/watch?v=yndgIDO0zQQ" 52
        , Lesson "Erik Demaine, Jason Ku and Justin Solomon (MIT)" "Binary trees, part 1" "https://www.youtube.com/watch?v=76dhtgZt38A" 51
        , Lesson "Erik Demaine, Jason Ku and Justin Solomon (MIT)" "Binary trees, part 2: AVL" "https://www.youtube.com/watch?v=U1JYwHcFfso" 54
        , Lesson "Erik Demaine, Jason Ku and Justin Solomon (MIT)" "Binary heaps" "https://www.youtube.com/watch?v=Xnpo1atN-Iw" 51
        , Lesson "Erik Demaine, Jason Ku and Justin Solomon (MIT)" "Breadth-first search" "https://www.youtube.com/watch?v=oFVYVzlvk9c" 53
        , Lesson "Erik Demaine, Jason Ku and Justin Solomon (MIT)" "Depth-first search" "https://www.youtube.com/watch?v=IBfWDYSffUU" 52
        , Lesson "Erik Demaine, Jason Ku and Justin Solomon (MIT)" "Weighted shortest paths" "https://www.youtube.com/watch?v=5cF5Bgv59Sc" 58
        , Lesson "Erik Demaine, Jason Ku and Justin Solomon (MIT)" "Bellman-Ford" "https://www.youtube.com/watch?v=f9cVS_URPc0" 58
        , Lesson "Erik Demaine, Jason Ku and Justin Solomon (MIT)" "Dijkstra" "https://www.youtube.com/watch?v=NSHizBK9JD8" 57
        , Lesson "Erik Demaine, Jason Ku and Justin Solomon (MIT)" "All-pairs shortest paths and Johnson" "https://www.youtube.com/watch?v=EmSmaW-ud6A" 57
        , Lesson "Erik Demaine, Jason Ku and Justin Solomon (MIT)" "Dynamic programming, part 1: SRTBOT, Fibonacci, DAGs, bowling" "https://www.youtube.com/watch?v=r4-cftqTcdI" 57
        , Lesson "Erik Demaine, Jason Ku and Justin Solomon (MIT)" "Dynamic programming, part 2: LCS, LIS, coins" "https://www.youtube.com/watch?v=KLBCUx1is2c" 59
        , Lesson "Erik Demaine, Jason Ku and Justin Solomon (MIT)" "Dynamic programming, part 3: APSP, parentheses, piano" "https://www.youtube.com/watch?v=TDo3r5M1LNo" 64
        , Lesson "Erik Demaine, Jason Ku and Justin Solomon (MIT)" "Dynamic programming, part 4: rods, subset sum, pseudopolynomial" "https://www.youtube.com/watch?v=i9OAOk0CUQE" 64
        , Lesson "Erik Demaine, Jason Ku and Justin Solomon (MIT)" "Complexity" "https://www.youtube.com/watch?v=JbafQJx1CIA" 59
        , Lesson "Erik Demaine, Jason Ku and Justin Solomon (MIT)" "Algorithms, next steps" "https://www.youtube.com/watch?v=4nXw-f6NJ9s" 59
        ]
      )
    , ( "probability"
      , [ Lesson "Joe Blitzstein (Harvard)" "Probability and counting" "https://www.youtube.com/watch?v=KbB0FjPg0mw" 46
        , Lesson "Joe Blitzstein (Harvard)" "Story proofs, axioms of probability" "https://www.youtube.com/watch?v=FJd_1H3rZGg" 46
        , Lesson "Joe Blitzstein (Harvard)" "Birthday problem, properties of probability" "https://www.youtube.com/watch?v=LZ5Wergp_PA" 49
        , Lesson "Joe Blitzstein (Harvard)" "Conditional probability" "https://www.youtube.com/watch?v=P7NE4WF8j-Q" 50
        , Lesson "Joe Blitzstein (Harvard)" "Conditioning continued, law of total probability" "https://www.youtube.com/watch?v=JzDvVgNDxo8" 50
        , Lesson "Joe Blitzstein (Harvard)" "Monty Hall, Simpson's paradox" "https://www.youtube.com/watch?v=fDcjhAKuhqQ" 49
        , Lesson "Joe Blitzstein (Harvard)" "Gambler's ruin and random variables" "https://www.youtube.com/watch?v=PNrqCdslGi4" 52
        , Lesson "Joe Blitzstein (Harvard)" "Random variables and their distributions" "https://www.youtube.com/watch?v=k2BB0p8byGA" 50
        , Lesson "Joe Blitzstein (Harvard)" "Expectation, indicator random variables, linearity" "https://www.youtube.com/watch?v=LX2q356N2rU" 50
        , Lesson "Joe Blitzstein (Harvard)" "Expectation continued" "https://www.youtube.com/watch?v=P1fSFvhPf7Q" 50
        , Lesson "Joe Blitzstein (Harvard)" "The Poisson distribution" "https://www.youtube.com/watch?v=TD1N4hxqMzY" 43
        , Lesson "Joe Blitzstein (Harvard)" "Discrete vs. continuous, the uniform" "https://www.youtube.com/watch?v=Tci---bVs60" 50
        , Lesson "Joe Blitzstein (Harvard)" "Normal distribution" "https://www.youtube.com/watch?v=72QjzHnYvL0" 51
        , Lesson "Joe Blitzstein (Harvard)" "Location, scale and LOTUS" "https://www.youtube.com/watch?v=9vp1Ll2NpRw" 49
        , Lesson "Joe Blitzstein (Harvard)" "Exponential distribution" "https://www.youtube.com/watch?v=bM6nFDjvEns" 18
        , Lesson "Joe Blitzstein (Harvard)" "Moment generating functions" "https://www.youtube.com/watch?v=N8O6zd6vTZ8" 51
        , Lesson "Joe Blitzstein (Harvard)" "Moment generating functions, continued" "https://www.youtube.com/watch?v=tVDdx6xUOcs" 50
        , Lesson "Joe Blitzstein (Harvard)" "Joint, conditional and marginal distributions" "https://www.youtube.com/watch?v=J70dP_AECzQ" 50
        , Lesson "Joe Blitzstein (Harvard)" "Multinomial and Cauchy" "https://www.youtube.com/watch?v=xiVWNkQUqKk" 49
        , Lesson "Joe Blitzstein (Harvard)" "Covariance and correlation" "https://www.youtube.com/watch?v=IujCYxtpszU" 49
        , Lesson "Joe Blitzstein (Harvard)" "Transformations and convolutions" "https://www.youtube.com/watch?v=yXwPUAIvFyg" 48
        , Lesson "Joe Blitzstein (Harvard)" "Beta distribution" "https://www.youtube.com/watch?v=UZjlBQbV1KU" 50
        , Lesson "Joe Blitzstein (Harvard)" "Gamma distribution and Poisson process" "https://www.youtube.com/watch?v=Qjeswpm0cWY" 49
        , Lesson "Joe Blitzstein (Harvard)" "Order statistics and conditional expectation" "https://www.youtube.com/watch?v=2LR5JYbhyjg" 48
        , Lesson "Joe Blitzstein (Harvard)" "Conditional expectation continued" "https://www.youtube.com/watch?v=PgawcWisb0I" 50
        , Lesson "Joe Blitzstein (Harvard)" "Conditional expectation given a random variable" "https://www.youtube.com/watch?v=gjBvCiRt8QA" 51
        , Lesson "Joe Blitzstein (Harvard)" "Inequalities" "https://www.youtube.com/watch?v=UtXK_EQ3Pow" 47
        , Lesson "Joe Blitzstein (Harvard)" "Law of large numbers and central limit theorem" "https://www.youtube.com/watch?v=OprNqnHsVIA" 50
        , Lesson "Joe Blitzstein (Harvard)" "Chi-square, Student-t, multivariate normal" "https://www.youtube.com/watch?v=MF-XSJOsGqw" 47
        , Lesson "Joe Blitzstein (Harvard)" "Markov chains" "https://www.youtube.com/watch?v=8AJPs3gvNlY" 47
        , Lesson "Joe Blitzstein (Harvard)" "Markov chains, continued" "https://www.youtube.com/watch?v=aBGOyZv2pZE" 48
        , Lesson "Joe Blitzstein (Harvard)" "Markov chains, continued further" "https://www.youtube.com/watch?v=Q-pCzTpwPBU" 47
        , Lesson "Joe Blitzstein (Harvard)" "A look ahead" "https://www.youtube.com/watch?v=ChS3K2O-h7o" 37
        ]
      )
    , ( "computer-systems"
      , [ Lesson "Randal Bryant and David O'Hallaron (Carnegie Mellon University)" "Course overview" "https://www.youtube.com/watch?v=4CpHpFu_KYM" 75
        , Lesson "Randal Bryant and David O'Hallaron (Carnegie Mellon University)" "Bits, bytes and integers, part 1" "https://www.youtube.com/watch?v=SIHjTvIM1EQ" 71
        , Lesson "Randal Bryant and David O'Hallaron (Carnegie Mellon University)" "Bits, bytes and integers, part 2" "https://www.youtube.com/watch?v=hs3wRnQUh0o" 76
        , Lesson "Randal Bryant and David O'Hallaron (Carnegie Mellon University)" "Floating point" "https://www.youtube.com/watch?v=E8_ymtFfZvA" 71
        , Lesson "Randal Bryant and David O'Hallaron (Carnegie Mellon University)" "Machine-level programming: basics" "https://www.youtube.com/watch?v=-UbRr4gDnyE" 73
        , Lesson "Randal Bryant and David O'Hallaron (Carnegie Mellon University)" "Machine-level programming: control" "https://www.youtube.com/watch?v=Q9DHaqlS3ZM" 74
        , Lesson "Randal Bryant and David O'Hallaron (Carnegie Mellon University)" "Machine-level programming: procedures" "https://www.youtube.com/watch?v=lthX7JQjlgI" 40
        , Lesson "Randal Bryant and David O'Hallaron (Carnegie Mellon University)" "Machine-level programming: data" "https://www.youtube.com/watch?v=hZHmIW6ru3I" 80
        , Lesson "Randal Bryant and David O'Hallaron (Carnegie Mellon University)" "Machine-level programming: advanced topics" "https://www.youtube.com/watch?v=8vcm7kpTDow" 79
        , Lesson "Randal Bryant and David O'Hallaron (Carnegie Mellon University)" "Program optimization" "https://www.youtube.com/watch?v=rH91tGltTiw" 73
        , Lesson "Randal Bryant and David O'Hallaron (Carnegie Mellon University)" "The memory hierarchy" "https://www.youtube.com/watch?v=zDJxqQ3J8r0" 76
        , Lesson "Randal Bryant and David O'Hallaron (Carnegie Mellon University)" "Cache memories" "https://www.youtube.com/watch?v=bdn4QuJOVSc" 79
        , Lesson "Randal Bryant and David O'Hallaron (Carnegie Mellon University)" "Linking" "https://www.youtube.com/watch?v=ZbKImUe3mQs" 81
        , Lesson "Randal Bryant and David O'Hallaron (Carnegie Mellon University)" "Exceptional control flow: exceptions and processes" "https://www.youtube.com/watch?v=H8PpoEAnB6k" 65
        , Lesson "Randal Bryant and David O'Hallaron (Carnegie Mellon University)" "Exceptional control flow: signals and nonlocal jumps" "https://www.youtube.com/watch?v=rznU-XtrLhA" 79
        , Lesson "Randal Bryant and David O'Hallaron (Carnegie Mellon University)" "System-level I/O" "https://www.youtube.com/watch?v=G4z6h_DcV4c" 71
        , Lesson "Randal Bryant and David O'Hallaron (Carnegie Mellon University)" "Virtual memory: concepts" "https://www.youtube.com/watch?v=I9Qxm2zYZv8" 71
        , Lesson "Randal Bryant and David O'Hallaron (Carnegie Mellon University)" "Virtual memory: systems" "https://www.youtube.com/watch?v=PCOkUPC65Jk" 51
        , Lesson "Randal Bryant and David O'Hallaron (Carnegie Mellon University)" "Dynamic memory allocation: basic concepts" "https://www.youtube.com/watch?v=TmykAwKQo6g" 66
        , Lesson "Randal Bryant and David O'Hallaron (Carnegie Mellon University)" "Dynamic memory allocation: advanced concepts" "https://www.youtube.com/watch?v=ru_2lvPNeQM" 83
        , Lesson "Randal Bryant and David O'Hallaron (Carnegie Mellon University)" "Network programming, part 1" "https://www.youtube.com/watch?v=LPxALdezA8Y" 77
        , Lesson "Randal Bryant and David O'Hallaron (Carnegie Mellon University)" "Network programming, part 2" "https://www.youtube.com/watch?v=f-KltQKLwd0" 78
        , Lesson "Randal Bryant and David O'Hallaron (Carnegie Mellon University)" "Concurrent programming" "https://www.youtube.com/watch?v=_sQZ3ouLFZ4" 71
        , Lesson "Randal Bryant and David O'Hallaron (Carnegie Mellon University)" "Synchronization: basics" "https://www.youtube.com/watch?v=k2AtE2ks454" 56
        , Lesson "Randal Bryant and David O'Hallaron (Carnegie Mellon University)" "Synchronization: advanced" "https://www.youtube.com/watch?v=JW-letxOAgM" 81
        , Lesson "Randal Bryant and David O'Hallaron (Carnegie Mellon University)" "Thread-level parallelism" "https://www.youtube.com/watch?v=-uv8xsvhfp4" 65
        , Lesson "Randal Bryant and David O'Hallaron (Carnegie Mellon University)" "The future of computing" "https://www.youtube.com/watch?v=eeKMluYiDgI" 69
        ]
      )
    , ( "databases"
      , [ Lesson "Andy Pavlo (Carnegie Mellon University)" "Relational model and algebra" "https://www.youtube.com/watch?v=7NPIENPr-zk" 75
        , Lesson "Andy Pavlo (Carnegie Mellon University)" "Modern SQL" "https://www.youtube.com/watch?v=O5gU9NQjCAs" 78
        , Lesson "Andy Pavlo (Carnegie Mellon University)" "Database storage: files, pages and tuples" "https://www.youtube.com/watch?v=PRLXdIMJhOg" 77
        , Lesson "Andy Pavlo (Carnegie Mellon University)" "Memory management and buffer pools" "https://www.youtube.com/watch?v=8-2yv4z0VZc" 80
        , Lesson "Andy Pavlo (Carnegie Mellon University)" "Log-structured database storage" "https://www.youtube.com/watch?v=2_sTdS4h-bY" 79
        , Lesson "Andy Pavlo (Carnegie Mellon University)" "Column-store databases" "https://www.youtube.com/watch?v=yWnToWrskXE" 81
        , Lesson "Andy Pavlo (Carnegie Mellon University)" "Hash tables" "https://www.youtube.com/watch?v=nuNW8IfgPNU" 81
        , Lesson "Andy Pavlo (Carnegie Mellon University)" "B+trees" "https://www.youtube.com/watch?v=u7ii_Lvm9rM" 85
        , Lesson "Andy Pavlo (Carnegie Mellon University)" "Vector indexes, inverted indexes, skip lists and bloom filters" "https://www.youtube.com/watch?v=PjST2n7abAY" 83
        , Lesson "Andy Pavlo (Carnegie Mellon University)" "Latching in data structures" "https://www.youtube.com/watch?v=YgOvfXl6pss" 82
        , Lesson "Andy Pavlo (Carnegie Mellon University)" "Sorting and aggregation algorithms" "https://www.youtube.com/watch?v=LzyKTpeIgts" 80
        , Lesson "Andy Pavlo (Carnegie Mellon University)" "Join algorithms: hash, sort-merge and nested loop" "https://www.youtube.com/watch?v=YIdIaPopfpk" 79
        , Lesson "Andy Pavlo (Carnegie Mellon University)" "Query execution" "https://www.youtube.com/watch?v=E-UUd6cB57w" 80
        , Lesson "Andy Pavlo (Carnegie Mellon University)" "Parallel query engine architectures" "https://www.youtube.com/watch?v=Kzf1hGjtZOU" 79
        , Lesson "Andy Pavlo (Carnegie Mellon University)" "Query optimization, part 1" "https://www.youtube.com/watch?v=b53huOGcsZ8" 80
        , Lesson "Andy Pavlo (Carnegie Mellon University)" "Query optimization, part 2" "https://www.youtube.com/watch?v=azTHRpzl10o" 81
        , Lesson "Andy Pavlo (Carnegie Mellon University)" "Concurrency control theory" "https://www.youtube.com/watch?v=tMFAgvDViAI" 81
        , Lesson "Andy Pavlo (Carnegie Mellon University)" "Two-phase locking" "https://www.youtube.com/watch?v=drStlhNbfHI" 83
        , Lesson "Andy Pavlo (Carnegie Mellon University)" "Timestamp ordering concurrency control" "https://www.youtube.com/watch?v=risHwKeWbBM" 85
        , Lesson "Andy Pavlo (Carnegie Mellon University)" "Multi-version concurrency control" "https://www.youtube.com/watch?v=tUFha9-DuSk" 83
        , Lesson "Andy Pavlo (Carnegie Mellon University)" "Write-ahead logging and shadow paging" "https://www.youtube.com/watch?v=CedEy54pe3g" 82
        , Lesson "Andy Pavlo (Carnegie Mellon University)" "Crash recovery" "https://www.youtube.com/watch?v=X2jc4qalNy0" 78
        , Lesson "Andy Pavlo (Carnegie Mellon University)" "Distributed databases, part 1" "https://www.youtube.com/watch?v=IFLQBWY6dlE" 85
        , Lesson "Andy Pavlo (Carnegie Mellon University)" "Distributed databases, part 2" "https://www.youtube.com/watch?v=pQh5fka3FC0" 79
        , Lesson "Andy Pavlo (Carnegie Mellon University)" "Modern analytical systems: Databricks, Yellowbrick and ClickHouse" "https://www.youtube.com/watch?v=qiVUf9X6ItM" 86
        ]
      )
    , ( "operating-systems"
      , [ Lesson "Frans Kaashoek and Robert Morris (MIT)" "Introduction and examples" "https://www.youtube.com/watch?v=J3LCzufEYt0" 80
        , Lesson "Frans Kaashoek and Robert Morris (MIT)" "OS organization and system calls" "https://www.youtube.com/watch?v=bKfeeIRWrbQ" 81
        , Lesson "Frans Kaashoek and Robert Morris (MIT)" "Page tables" "https://www.youtube.com/watch?v=NUf1ST0Yrr0" 93
        , Lesson "Frans Kaashoek and Robert Morris (MIT)" "RISC-V calling convention and stack frames" "https://www.youtube.com/watch?v=_lsMqF9nJLo" 75
        , Lesson "Frans Kaashoek and Robert Morris (MIT)" "Isolation and system call entry and exit" "https://www.youtube.com/watch?v=TwdtCvKB8RE" 88
        , Lesson "Frans Kaashoek and Robert Morris (MIT)" "Q&A for the labs" "https://www.youtube.com/watch?v=B04t8Y9c8pM" 87
        , Lesson "Frans Kaashoek and Robert Morris (MIT)" "Page faults" "https://www.youtube.com/watch?v=o4_L-BJmQt8" 82
        , Lesson "Frans Kaashoek and Robert Morris (MIT)" "Interrupts" "https://www.youtube.com/watch?v=OZP_Yp0gZ2k" 97
        , Lesson "Frans Kaashoek and Robert Morris (MIT)" "Multiprocessors and locks" "https://www.youtube.com/watch?v=dPiKBDgsicQ" 93
        , Lesson "Frans Kaashoek and Robert Morris (MIT)" "Thread switching" "https://www.youtube.com/watch?v=x5kwu29Ejng" 91
        , Lesson "Frans Kaashoek and Robert Morris (MIT)" "Sleep and wakeup" "https://www.youtube.com/watch?v=VdL-mP1RoZc" 85
        , Lesson "Frans Kaashoek and Robert Morris (MIT)" "File systems" "https://www.youtube.com/watch?v=-PXQ7rX9LKA" 86
        , Lesson "Frans Kaashoek and Robert Morris (MIT)" "Crash recovery" "https://www.youtube.com/watch?v=zroYc7rHahQ" 90
        , Lesson "Frans Kaashoek and Robert Morris (MIT)" "File system performance and fast crash recovery" "https://www.youtube.com/watch?v=8NCvK6p9xd4" 99
        , Lesson "Frans Kaashoek and Robert Morris (MIT)" "Virtual memory for applications" "https://www.youtube.com/watch?v=XNiaUaS6vpI" 83
        , Lesson "Frans Kaashoek and Robert Morris (MIT)" "OS organization and microkernels" "https://www.youtube.com/watch?v=LIk9hqZYov0" 94
        , Lesson "Frans Kaashoek and Robert Morris (MIT)" "Virtual machines" "https://www.youtube.com/watch?v=VvQQf2C80Zs" 97
        , Lesson "Frans Kaashoek and Robert Morris (MIT)" "Kernels and high-level languages" "https://www.youtube.com/watch?v=f-STQ3IWOWg" 94
        , Lesson "Frans Kaashoek and Robert Morris (MIT)" "Networking" "https://www.youtube.com/watch?v=efyL9i4GyfY" 93
        , Lesson "Frans Kaashoek and Robert Morris (MIT)" "Meltdown" "https://www.youtube.com/watch?v=HG6TncfI2ok" 91
        , Lesson "Frans Kaashoek and Robert Morris (MIT)" "Read-copy update (RCU)" "https://www.youtube.com/watch?v=8oWIa_45Xxg" 88
        ]
      )
    , ( "computer-networks"
      , [ Lesson "Jim Kurose (UMass Amherst)" "What is the Internet" "https://www.youtube.com/watch?v=74sEFYBBRAY" 14
        , Lesson "Jim Kurose (UMass Amherst)" "The network edge" "https://www.youtube.com/watch?v=k8NmM-hImBU" 16
        , Lesson "Jim Kurose (UMass Amherst)" "The network core" "https://www.youtube.com/watch?v=f1nUcCdQJ8Y" 19
        , Lesson "Jim Kurose (UMass Amherst)" "Network performance" "https://www.youtube.com/watch?v=hm1y4LsphQQ" 14
        , Lesson "Jim Kurose (UMass Amherst)" "Layering and encapsulation" "https://www.youtube.com/watch?v=IZ_PnVXtMeY" 11
        , Lesson "Jim Kurose (UMass Amherst)" "Networks under attack" "https://www.youtube.com/watch?v=yukwBqSwAkg" 7
        , Lesson "Jim Kurose (UMass Amherst)" "History of computer networking" "https://www.youtube.com/watch?v=l4q8iuqbuiQ" 13
        , Lesson "Jim Kurose (UMass Amherst)" "Who controls the Internet" "https://www.youtube.com/watch?v=xrd4hD_9fS8" 22
        , Lesson "Jim Kurose (UMass Amherst)" "Who uses the Internet" "https://www.youtube.com/watch?v=-YaGGf8C1A4" 13
        , Lesson "Jim Kurose (UMass Amherst)" "Principles of the application layer" "https://www.youtube.com/watch?v=abeupgK5z48" 24
        , Lesson "Jim Kurose (UMass Amherst)" "The Web and HTTP, part 1" "https://www.youtube.com/watch?v=S9GEPaQ1lFs" 18
        , Lesson "Jim Kurose (UMass Amherst)" "The Web and HTTP, part 2" "https://www.youtube.com/watch?v=4M39gEPWPYs" 14
        , Lesson "Jim Kurose (UMass Amherst)" "Web tracking, third-party cookies and GDPR" "https://www.youtube.com/watch?v=MCNtav3d_y8" 16
        , Lesson "Jim Kurose (UMass Amherst)" "Email" "https://www.youtube.com/watch?v=D3GMrOMR2dk" 10
        , Lesson "Jim Kurose (UMass Amherst)" "The Domain Name System (DNS)" "https://www.youtube.com/watch?v=6lRcMh5Yphg" 19
        , Lesson "Jim Kurose (UMass Amherst)" "Video streaming and content distribution networks" "https://www.youtube.com/watch?v=ak5bbb-xHLI" 17
        , Lesson "Jim Kurose (UMass Amherst)" "Socket programming" "https://www.youtube.com/watch?v=_iHMMo7SDfQ" 21
        , Lesson "Jim Kurose (UMass Amherst)" "Transport-layer services" "https://www.youtube.com/watch?v=lAvhH0XJLNE" 9
        , Lesson "Jim Kurose (UMass Amherst)" "Multiplexing and demultiplexing" "https://www.youtube.com/watch?v=CekW6ipRrGA" 14
        , Lesson "Jim Kurose (UMass Amherst)" "Connectionless transport: UDP" "https://www.youtube.com/watch?v=VjBDgcNno-Q" 12
        , Lesson "Jim Kurose (UMass Amherst)" "Principles of reliable data transfer, part 1" "https://www.youtube.com/watch?v=nyUHUtmxWg0" 24
        , Lesson "Jim Kurose (UMass Amherst)" "Principles of reliable data transfer, part 2" "https://www.youtube.com/watch?v=vxgH6r-II2Q" 21
        , Lesson "Jim Kurose (UMass Amherst)" "TCP reliability, flow control and connection management" "https://www.youtube.com/watch?v=UYJP-6mhF6E" 14
        , Lesson "Jim Kurose (UMass Amherst)" "TCP reliability and flow control, part 2" "https://www.youtube.com/watch?v=E4I6t0mI_is" 12
        , Lesson "Jim Kurose (UMass Amherst)" "Principles of congestion control" "https://www.youtube.com/watch?v=Fm92xvIp6JY" 15
        , Lesson "Jim Kurose (UMass Amherst)" "TCP congestion control" "https://www.youtube.com/watch?v=cIHiSR4j3g4" 22
        , Lesson "Jim Kurose (UMass Amherst)" "Evolution of transport-layer functionality" "https://www.youtube.com/watch?v=oRUIEmpzk0Y" 6
        , Lesson "Jim Kurose (UMass Amherst)" "Transport layer summary" "https://www.youtube.com/watch?v=XPPsub35eNY" 1
        , Lesson "Jim Kurose (UMass Amherst)" "Introduction to the network layer" "https://www.youtube.com/watch?v=olbr3WZwrdU" 16
        , Lesson "Jim Kurose (UMass Amherst)" "Inside a router, part 1" "https://www.youtube.com/watch?v=NfHR94JAO-s" 15
        , Lesson "Jim Kurose (UMass Amherst)" "Inside a router, part 2" "https://www.youtube.com/watch?v=zfzzz9KQOog" 22
        , Lesson "Jim Kurose (UMass Amherst)" "The Internet Protocol, part 1" "https://www.youtube.com/watch?v=sdIpLuIR1ZY" 30
        , Lesson "Jim Kurose (UMass Amherst)" "The Internet Protocol, part 2" "https://www.youtube.com/watch?v=H9DivCEFuUg" 21
        , Lesson "Jim Kurose (UMass Amherst)" "Generalized forwarding" "https://www.youtube.com/watch?v=HIPVDxTrHqI" 11
        , Lesson "Jim Kurose (UMass Amherst)" "Middleboxes and Internet architecture" "https://www.youtube.com/watch?v=kKZlPeyef0k" 12
        , Lesson "Jim Kurose (UMass Amherst)" "Introduction to the control plane" "https://www.youtube.com/watch?v=Aeb80Q_mJp4" 7
        , Lesson "Jim Kurose (UMass Amherst)" "Link-state routing" "https://www.youtube.com/watch?v=bdh2kfgxVuw" 20
        , Lesson "Jim Kurose (UMass Amherst)" "Distance-vector routing (Bellman-Ford)" "https://www.youtube.com/watch?v=jJU2AVX6gpU" 22
        , Lesson "Jim Kurose (UMass Amherst)" "Open Shortest Path First (OSPF)" "https://www.youtube.com/watch?v=iUQmn3nNjaI" 11
        , Lesson "Jim Kurose (UMass Amherst)" "BGP, the Border Gateway Protocol" "https://www.youtube.com/watch?v=2rV4tJkP-CQ" 18
        , Lesson "Jim Kurose (UMass Amherst)" "ICMP, the Internet Control Message Protocol" "https://www.youtube.com/watch?v=EHV0Q0R--Ns" 5
        , Lesson "Jim Kurose (UMass Amherst)" "Introduction to the link layer" "https://www.youtube.com/watch?v=lMGWJZLTulY" 11
        , Lesson "Jim Kurose (UMass Amherst)" "Error detection and correction" "https://www.youtube.com/watch?v=x-rQ3RiI7I0" 9
        , Lesson "Jim Kurose (UMass Amherst)" "Multiple access links and protocols" "https://www.youtube.com/watch?v=X2cLpzFRMT4" 28
        ]
      )
    , ( "theory-of-computation"
      , [ Lesson "Michael Sipser (MIT)" "Introduction, finite automata and regular expressions" "https://www.youtube.com/watch?v=9syvZr-9xwk" 61
        , Lesson "Michael Sipser (MIT)" "Nondeterminism, closure properties and converting regular expressions to automata" "https://www.youtube.com/watch?v=oNsscmUwjMU" 63
        , Lesson "Michael Sipser (MIT)" "Regular pumping lemma and converting automata to regular expressions" "https://www.youtube.com/watch?v=KAySmSEGc9U" 70
        , Lesson "Michael Sipser (MIT)" "Pushdown automata and context-free grammars" "https://www.youtube.com/watch?v=m9eHViDPAJQ" 69
        , Lesson "Michael Sipser (MIT)" "Context-free pumping lemma and Turing machines" "https://www.youtube.com/watch?v=IycOPFmEQk8" 74
        , Lesson "Michael Sipser (MIT)" "Turing machine variants and the Church-Turing thesis" "https://www.youtube.com/watch?v=TTArY7ojshU" 75
        , Lesson "Michael Sipser (MIT)" "Decision problems for automata and grammars" "https://www.youtube.com/watch?v=4MgN6uxd4i4" 77
        , Lesson "Michael Sipser (MIT)" "Undecidability" "https://www.youtube.com/watch?v=3PzuSPQPEU4" 77
        , Lesson "Michael Sipser (MIT)" "Reducibility" "https://www.youtube.com/watch?v=N28g_YBXY8Y" 77
        , Lesson "Michael Sipser (MIT)" "Computation history method" "https://www.youtube.com/watch?v=MGqoLm2aAgc" 82
        , Lesson "Michael Sipser (MIT)" "Recursion theorem and logic" "https://www.youtube.com/watch?v=N-_XmLanPYg" 78
        , Lesson "Michael Sipser (MIT)" "Time complexity" "https://www.youtube.com/watch?v=asjAc90L8rE" 86
        , Lesson "Michael Sipser (MIT)" "P and NP, SAT and polynomial-time reducibility" "https://www.youtube.com/watch?v=1VhnDdQsELo" 79
        , Lesson "Michael Sipser (MIT)" "NP-completeness" "https://www.youtube.com/watch?v=iZPzBHGDsWI" 86
        , Lesson "Michael Sipser (MIT)" "Cook-Levin theorem" "https://www.youtube.com/watch?v=6Az1gtDRaAU" 78
        , Lesson "Michael Sipser (MIT)" "Space complexity, PSPACE and Savitch's theorem" "https://www.youtube.com/watch?v=cT_qwkTigv4" 80
        , Lesson "Michael Sipser (MIT)" "PSPACE-completeness" "https://www.youtube.com/watch?v=aVv9WXwW95w" 78
        , Lesson "Michael Sipser (MIT)" "Games and generalized geography" "https://www.youtube.com/watch?v=4dFPVJrNLDs" 80
        , Lesson "Michael Sipser (MIT)" "L and NL, NL equals coNL" "https://www.youtube.com/watch?v=q3xvno_KgRY" 80
        , Lesson "Michael Sipser (MIT)" "Hierarchy theorems" "https://www.youtube.com/watch?v=vqFRAWeEcUs" 82
        , Lesson "Michael Sipser (MIT)" "Provably intractable problems and oracles" "https://www.youtube.com/watch?v=N32bnUliSzo" 83
        , Lesson "Michael Sipser (MIT)" "Probabilistic computation and BPP" "https://www.youtube.com/watch?v=Vp_AzDGQyrA" 84
        , Lesson "Michael Sipser (MIT)" "Probabilistic computation, part 2" "https://www.youtube.com/watch?v=7J1HD9rqEB4" 83
        , Lesson "Michael Sipser (MIT)" "Interactive proof systems" "https://www.youtube.com/watch?v=TSI3LR5WZmo" 74
        , Lesson "Michael Sipser (MIT)" "coNP is a subset of IP" "https://www.youtube.com/watch?v=eEXSv0jChO4" 84
        ]
      )
    , ( "software-engineering"
      , [ Lesson "Florian Echtler (Bauhaus-Universität Weimar)" "Introduction" "https://www.youtube.com/watch?v=jouBM4AH0jw" 29
        , Lesson "Florian Echtler (Bauhaus-Universität Weimar)" "Version control with git" "https://www.youtube.com/watch?v=XqSanynG--g" 18
        , Lesson "Florian Echtler (Bauhaus-Universität Weimar)" "Object-oriented programming refresher" "https://www.youtube.com/watch?v=1ZZ117N3bQg" 27
        , Lesson "Florian Echtler (Bauhaus-Universität Weimar)" "UML" "https://www.youtube.com/watch?v=rgJmLPI8mOg" 19
        , Lesson "Florian Echtler (Bauhaus-Universität Weimar)" "Testing basics" "https://www.youtube.com/watch?v=5xCGtPEo64E" 22
        , Lesson "Florian Echtler (Bauhaus-Universität Weimar)" "Software processes, part 1" "https://www.youtube.com/watch?v=Iz_c5Z05oE4" 29
        , Lesson "Florian Echtler (Bauhaus-Universität Weimar)" "Software processes, part 2" "https://www.youtube.com/watch?v=cUxsQFVfN0M" 24
        , Lesson "Florian Echtler (Bauhaus-Universität Weimar)" "Agile methods, part 1" "https://www.youtube.com/watch?v=v3VOgQCQ0fM" 20
        , Lesson "Florian Echtler (Bauhaus-Universität Weimar)" "Agile methods, part 2" "https://www.youtube.com/watch?v=jY3wyXG3Fo4" 20
        , Lesson "Florian Echtler (Bauhaus-Universität Weimar)" "Agile methods, part 3" "https://www.youtube.com/watch?v=yhGCaxIMsiI" 17
        , Lesson "Florian Echtler (Bauhaus-Universität Weimar)" "Design patterns, part 1" "https://www.youtube.com/watch?v=28QQ2Mka-5E" 28
        , Lesson "Florian Echtler (Bauhaus-Universität Weimar)" "Design patterns, part 2" "https://www.youtube.com/watch?v=fFY-aUMpEbM" 18
        , Lesson "Florian Echtler (Bauhaus-Universität Weimar)" "Design patterns, part 3" "https://www.youtube.com/watch?v=wywj1OOHsvE" 18
        , Lesson "Florian Echtler (Bauhaus-Universität Weimar)" "Design patterns, part 4" "https://www.youtube.com/watch?v=VPOZoJXHzrk" 15
        , Lesson "Florian Echtler (Bauhaus-Universität Weimar)" "Design patterns, part 5" "https://www.youtube.com/watch?v=6XIpg8Tojz4" 10
        , Lesson "Florian Echtler (Bauhaus-Universität Weimar)" "Code quality, part 1" "https://www.youtube.com/watch?v=H8KNIw1WsPU" 20
        , Lesson "Florian Echtler (Bauhaus-Universität Weimar)" "Code quality, part 2" "https://www.youtube.com/watch?v=THhyOpSBt70" 18
        , Lesson "Florian Echtler (Bauhaus-Universität Weimar)" "Code quality, part 3" "https://www.youtube.com/watch?v=dU_l6H-mfjc" 13
        , Lesson "Florian Echtler (Bauhaus-Universität Weimar)" "The build process" "https://www.youtube.com/watch?v=z_ppZ5eSMRs" 26
        , Lesson "Florian Echtler (Bauhaus-Universität Weimar)" "Debugging, part 1" "https://www.youtube.com/watch?v=WjKqTemxrso" 10
        , Lesson "Florian Echtler (Bauhaus-Universität Weimar)" "Debugging, part 2" "https://www.youtube.com/watch?v=cas54jnE0FQ" 13
        , Lesson "Florian Echtler (Bauhaus-Universität Weimar)" "Debugging, part 3" "https://www.youtube.com/watch?v=O9GVUr1HGEs" 10
        , Lesson "Florian Echtler (Bauhaus-Universität Weimar)" "Testing and continuous integration, part 1" "https://www.youtube.com/watch?v=hFvT-jh11hI" 24
        , Lesson "Florian Echtler (Bauhaus-Universität Weimar)" "Testing and continuous integration, part 2" "https://www.youtube.com/watch?v=QXVN3qATE1U" 20
        , Lesson "Florian Echtler (Bauhaus-Universität Weimar)" "Requirements engineering, part 1" "https://www.youtube.com/watch?v=CD8SpDDn3Bo" 21
        , Lesson "Florian Echtler (Bauhaus-Universität Weimar)" "Requirements engineering, part 2" "https://www.youtube.com/watch?v=qrW3_TAFmes" 14
        ]
      )
    , ( "programming-languages"
      , [ Lesson "Jerry Cain (Stanford)" "Introduction to programming paradigms" "https://www.youtube.com/watch?v=Ps8jOj7diA0" 17
        , Lesson "Jerry Cain (Stanford)" "C data types and bit representations" "https://www.youtube.com/watch?v=jTSvthW34GU" 51
        , Lesson "Jerry Cain (Stanford)" "Pointers, structs, arrays and memory layout" "https://www.youtube.com/watch?v=H4MQXBF6FN4" 53
        , Lesson "Jerry Cain (Stanford)" "Generic functions with void pointers" "https://www.youtube.com/watch?v=_eR4rxnM7Lc" 51
        , Lesson "Jerry Cain (Stanford)" "Generic linear search and comparison functions" "https://www.youtube.com/watch?v=73Z7gaAvovQ" 52
        , Lesson "Jerry Cain (Stanford)" "A generic stack" "https://www.youtube.com/watch?v=iyLNYXcEtWE" 51
        , Lesson "Jerry Cain (Stanford)" "Memory ownership and free functions" "https://www.youtube.com/watch?v=Yr1YnOVG-4g" 53
        , Lesson "Jerry Cain (Stanford)" "Heap management" "https://www.youtube.com/watch?v=1nYDflSL0Mg" 51
        , Lesson "Jerry Cain (Stanford)" "From C code to assembly" "https://www.youtube.com/watch?v=arjo2-JQeaY" 52
        , Lesson "Jerry Cain (Stanford)" "Activation records and function calls" "https://www.youtube.com/watch?v=FvpxXmEG1F8" 47
        , Lesson "Jerry Cain (Stanford)" "C++ code generation and references" "https://www.youtube.com/watch?v=DwTXMjVkIUY" 52
        , Lesson "Jerry Cain (Stanford)" "The preprocessor and macros" "https://www.youtube.com/watch?v=0rXjvLa2NSs" 50
        , Lesson "Jerry Cain (Stanford)" "Compilation and linking" "https://www.youtube.com/watch?v=ucQI5HpiFrI" 52
        , Lesson "Jerry Cain (Stanford)" "Memory bugs and the runtime stack" "https://www.youtube.com/watch?v=TRfbJIsDBIM" 45
        , Lesson "Jerry Cain (Stanford)" "Concurrent programming with threads" "https://www.youtube.com/watch?v=omE3YYpHhLo" 53
        , Lesson "Jerry Cain (Stanford)" "Semaphores and race conditions" "https://www.youtube.com/watch?v=OGHN_zVTMMo" 52
        , Lesson "Jerry Cain (Stanford)" "Dining philosophers and deadlock" "https://www.youtube.com/watch?v=kF3eSQTFagQ" 49
        , Lesson "Jerry Cain (Stanford)" "The ice cream store concurrency problem" "https://www.youtube.com/watch?v=ynwh5O3jVRM" 52
        , Lesson "Jerry Cain (Stanford)" "Introduction to functional programming in Scheme" "https://www.youtube.com/watch?v=_cV8NWQCxnE" 52
        , Lesson "Jerry Cain (Stanford)" "Recursion and run-time typing in Scheme" "https://www.youtube.com/watch?v=onKR7ICXacQ" 52
        , Lesson "Jerry Cain (Stanford)" "Mapping functions over lists" "https://www.youtube.com/watch?v=omzSd3En5g4" 50
        , Lesson "Jerry Cain (Stanford)" "Power sets, lambdas and let bindings" "https://www.youtube.com/watch?v=3LeCydausnk" 53
        , Lesson "Jerry Cain (Stanford)" "The Scheme memory model" "https://www.youtube.com/watch?v=TJkH1CSHg44" 50
        , Lesson "Jerry Cain (Stanford)" "Introduction to Python" "https://www.youtube.com/watch?v=_9XAlLofYwU" 49
        , Lesson "Jerry Cain (Stanford)" "Python objects and dictionaries" "https://www.youtube.com/watch?v=V-5DCBQdErM" 49
        , Lesson "Jerry Cain (Stanford)" "XML processing in Python" "https://www.youtube.com/watch?v=PrnRTwCaWz8" 50
        , Lesson "Jerry Cain (Stanford)" "Haskell (guest lecture)" "https://www.youtube.com/watch?v=cXY4fSA7DnM" 58
        ]
      )
    , ( "computer-security"
      , [ Lesson "Nickolai Zeldovich and James Mickens (MIT)" "Introduction and threat models" "https://www.youtube.com/watch?v=GqmQg-cszw4" 77
        , Lesson "Nickolai Zeldovich and James Mickens (MIT)" "Control hijacking attacks" "https://www.youtube.com/watch?v=r4KjHEgg9Wg" 88
        , Lesson "Nickolai Zeldovich and James Mickens (MIT)" "Buffer overflow exploits and defenses" "https://www.youtube.com/watch?v=xSQxaie_h1o" 82
        , Lesson "Nickolai Zeldovich and James Mickens (MIT)" "Privilege separation" "https://www.youtube.com/watch?v=dNl22h1kW1k" 83
        , Lesson "Nickolai Zeldovich and James Mickens (MIT)" "Capabilities" "https://www.youtube.com/watch?v=TQhmua7Z2cY" 82
        , Lesson "Nickolai Zeldovich and James Mickens (MIT)" "Sandboxing native code" "https://www.youtube.com/watch?v=I0Psvvky-44" 83
        , Lesson "Nickolai Zeldovich and James Mickens (MIT)" "Web security model" "https://www.youtube.com/watch?v=eRJ_r8WF1Y0" 83
        , Lesson "Nickolai Zeldovich and James Mickens (MIT)" "Securing web applications" "https://www.youtube.com/watch?v=WlmKwIe9z1Q" 82
        , Lesson "Nickolai Zeldovich and James Mickens (MIT)" "Symbolic execution" "https://www.youtube.com/watch?v=yRVZPvHYHzw" 82
        , Lesson "Nickolai Zeldovich and James Mickens (MIT)" "Ur/Web" "https://www.youtube.com/watch?v=XMEFdofERLI" 80
        , Lesson "Nickolai Zeldovich and James Mickens (MIT)" "Network security" "https://www.youtube.com/watch?v=BZTWXl9QNK8" 78
        , Lesson "Nickolai Zeldovich and James Mickens (MIT)" "Network protocols" "https://www.youtube.com/watch?v=QOtA76ga_fY" 81
        , Lesson "Nickolai Zeldovich and James Mickens (MIT)" "SSL and HTTPS" "https://www.youtube.com/watch?v=q1OF_0ICt9A" 78
        , Lesson "Nickolai Zeldovich and James Mickens (MIT)" "Medical software" "https://www.youtube.com/watch?v=bA3xCpYLA34" 76
        , Lesson "Nickolai Zeldovich and James Mickens (MIT)" "Side-channel attacks" "https://www.youtube.com/watch?v=3v5Von-oNUg" 82
        , Lesson "Nickolai Zeldovich and James Mickens (MIT)" "User authentication" "https://www.youtube.com/watch?v=MT7X17ZRo1U" 80
        , Lesson "Nickolai Zeldovich and James Mickens (MIT)" "Private browsing" "https://www.youtube.com/watch?v=YTWXAFJf8bw" 80
        , Lesson "Nickolai Zeldovich and James Mickens (MIT)" "Anonymous communication" "https://www.youtube.com/watch?v=OgGTJIgNewE" 80
        , Lesson "Nickolai Zeldovich and James Mickens (MIT)" "Mobile phone security" "https://www.youtube.com/watch?v=uT7BXusDgDM" 82
        , Lesson "Nickolai Zeldovich and James Mickens (MIT)" "Data tracking" "https://www.youtube.com/watch?v=WG5UbMrUiLU" 80
        , Lesson "Nickolai Zeldovich and James Mickens (MIT)" "Guest lecture by MIT IS&T" "https://www.youtube.com/watch?v=2PO8h1pVW50" 87
        , Lesson "Nickolai Zeldovich and James Mickens (MIT)" "Security economics" "https://www.youtube.com/watch?v=8PdnOZI7H5E" 77
        ]
      )
    , ( "artificial-intelligence"
      , [ Lesson "Patrick Winston (MIT)" "Introduction and scope" "https://www.youtube.com/watch?v=TjZBTDzGeGg" 47
        , Lesson "Patrick Winston (MIT)" "Reasoning: goal trees and problem solving" "https://www.youtube.com/watch?v=PNKj529yY5c" 46
        , Lesson "Patrick Winston (MIT)" "Reasoning: goal trees and rule-based expert systems" "https://www.youtube.com/watch?v=leXa7EKUPFk" 50
        , Lesson "Patrick Winston (MIT)" "Search: depth-first, hill climbing, beam" "https://www.youtube.com/watch?v=j1H3jAAGlEA" 49
        , Lesson "Patrick Winston (MIT)" "Search: optimal, branch and bound, A*" "https://www.youtube.com/watch?v=gGQ-vAmdAOI" 49
        , Lesson "Patrick Winston (MIT)" "Search: games, minimax and alpha-beta" "https://www.youtube.com/watch?v=STjW3eH0Cik" 48
        , Lesson "Patrick Winston (MIT)" "Constraints: interpreting line drawings" "https://www.youtube.com/watch?v=l-tzjenXrvI" 49
        , Lesson "Patrick Winston (MIT)" "Constraints: search and domain reduction" "https://www.youtube.com/watch?v=dARl_gGrS4o" 45
        , Lesson "Patrick Winston (MIT)" "Constraints: visual object recognition" "https://www.youtube.com/watch?v=gvmfbePC2pc" 52
        , Lesson "Patrick Winston (MIT)" "Introduction to learning, nearest neighbors" "https://www.youtube.com/watch?v=09mb78oiPkA" 50
        , Lesson "Patrick Winston (MIT)" "Learning: identification trees and disorder" "https://www.youtube.com/watch?v=SXBG3RGr_Rc" 50
        , Lesson "Patrick Winston (MIT)" "Neural nets" "https://www.youtube.com/watch?v=uXt8qF2Zzfo" 51
        , Lesson "Patrick Winston (MIT)" "Deep neural nets" "https://www.youtube.com/watch?v=VrMHA3yX_QI" 49
        , Lesson "Patrick Winston (MIT)" "Learning: genetic algorithms" "https://www.youtube.com/watch?v=kHyNqSnzP8Y" 47
        , Lesson "Patrick Winston (MIT)" "Learning: sparse spaces and phonology" "https://www.youtube.com/watch?v=L73hY1pBcQI" 48
        , Lesson "Patrick Winston (MIT)" "Learning: near misses and felicity conditions" "https://www.youtube.com/watch?v=sh3EPjhhd40" 47
        , Lesson "Patrick Winston (MIT)" "Learning: support vector machines" "https://www.youtube.com/watch?v=_PwhiWxHK8o" 50
        , Lesson "Patrick Winston (MIT)" "Learning: boosting" "https://www.youtube.com/watch?v=UHBmv7qCey4" 52
        , Lesson "Patrick Winston (MIT)" "Representations: classes, trajectories, transitions" "https://www.youtube.com/watch?v=bQI0OmJPby4" 49
        , Lesson "Patrick Winston (MIT)" "Architectures: GPS, SOAR, subsumption, society of mind" "https://www.youtube.com/watch?v=PimSbFGrwXM" 49
        , Lesson "Patrick Winston (MIT)" "Probabilistic inference, part 1" "https://www.youtube.com/watch?v=A6Ud6oUCRak" 48
        , Lesson "Patrick Winston (MIT)" "Probabilistic inference, part 2" "https://www.youtube.com/watch?v=EC6bf8JCpDQ" 49
        , Lesson "Patrick Winston (MIT)" "Model merging, cross-modal coupling and course summary" "https://www.youtube.com/watch?v=XPEJg_6Cg6o" 50
        ]
      )
    , ( "machine-learning"
      , [ Lesson "Andrew Ng (Stanford)" "Introduction to machine learning" "https://www.youtube.com/watch?v=jGwO_UgTS7I" 75
        , Lesson "Andrew Ng (Stanford)" "Linear regression and gradient descent" "https://www.youtube.com/watch?v=4b4MUYve_U8" 78
        , Lesson "Andrew Ng (Stanford)" "Locally weighted and logistic regression" "https://www.youtube.com/watch?v=het9HFqo1TQ" 80
        , Lesson "Andrew Ng (Stanford)" "Perceptron and generalized linear models" "https://www.youtube.com/watch?v=iZTeva0WSTQ" 82
        , Lesson "Andrew Ng (Stanford)" "Gaussian discriminant analysis and naive Bayes" "https://www.youtube.com/watch?v=nt63k3bfXS0" 79
        , Lesson "Andrew Ng (Stanford)" "Support vector machines" "https://www.youtube.com/watch?v=lDwow4aOrtg" 81
        , Lesson "Andrew Ng (Stanford)" "Kernels" "https://www.youtube.com/watch?v=8NYoQiRANpg" 80
        , Lesson "Andrew Ng (Stanford)" "Data splits, models and cross-validation" "https://www.youtube.com/watch?v=rjbkWSTjHzM" 83
        , Lesson "Andrew Ng (Stanford)" "Learning theory" "https://www.youtube.com/watch?v=iVOxMcumR4A" 86
        , Lesson "Andrew Ng (Stanford)" "Decision trees and ensemble methods" "https://www.youtube.com/watch?v=wr9gUr-eWdA" 81
        , Lesson "Andrew Ng (Stanford)" "Introduction to neural networks" "https://www.youtube.com/watch?v=MfIjxPh6Pys" 80
        , Lesson "Andrew Ng (Stanford)" "Backpropagation and improving neural networks" "https://www.youtube.com/watch?v=zUazLXZZA2U" 77
        , Lesson "Andrew Ng (Stanford)" "Debugging models and error analysis" "https://www.youtube.com/watch?v=ORrStCArmP4" 79
        , Lesson "Andrew Ng (Stanford)" "Expectation-maximization algorithms" "https://www.youtube.com/watch?v=rVfZHWTwXSA" 81
        , Lesson "Andrew Ng (Stanford)" "EM algorithm and factor analysis" "https://www.youtube.com/watch?v=tw6cmL5STuY" 80
        , Lesson "Andrew Ng (Stanford)" "PCA and ICA" "https://www.youtube.com/watch?v=dyb_cFywuik" 79
        , Lesson "Andrew Ng (Stanford)" "Independent component analysis and reinforcement learning" "https://www.youtube.com/watch?v=YQA9lLdLig8" 78
        , Lesson "Andrew Ng (Stanford)" "Markov decision processes, value and policy iteration" "https://www.youtube.com/watch?v=d5gaWTo6kDM" 79
        , Lesson "Andrew Ng (Stanford)" "Continuous state MDPs and model simulation" "https://www.youtube.com/watch?v=QFu5nuc-S0s" 80
        , Lesson "Andrew Ng (Stanford)" "Reward models and linear dynamical systems" "https://www.youtube.com/watch?v=0rt2CsEQv6U" 81
        , Lesson "Andrew Ng (Stanford)" "Debugging and diagnostics in reinforcement learning" "https://www.youtube.com/watch?v=pLhPQynL0tY" 73
        ]
      )
    , ( "distributed-systems"
      , [ Lesson "Robert Morris (MIT)" "Introduction" "https://www.youtube.com/watch?v=cQP8WApzIQQ" 80
        , Lesson "Robert Morris (MIT)" "RPC and threads" "https://www.youtube.com/watch?v=gA4YXUJX7t8" 80
        , Lesson "Robert Morris (MIT)" "GFS" "https://www.youtube.com/watch?v=EpIgvowZr00" 82
        , Lesson "Robert Morris (MIT)" "Primary-backup replication" "https://www.youtube.com/watch?v=M_teob23ZzY" 79
        , Lesson "Robert Morris (MIT)" "Go, threads and Raft" "https://www.youtube.com/watch?v=UzzcUS2OHqo" 82
        , Lesson "Robert Morris (MIT)" "Fault tolerance: Raft, part 1" "https://www.youtube.com/watch?v=64Zp3tzNbpE" 80
        , Lesson "Robert Morris (MIT)" "Fault tolerance: Raft, part 2" "https://www.youtube.com/watch?v=4r8Mz3MMivY" 78
        , Lesson "Robert Morris (MIT)" "ZooKeeper" "https://www.youtube.com/watch?v=pbmyrNjzdDk" 81
        , Lesson "Robert Morris (MIT)" "More replication, CRAQ" "https://www.youtube.com/watch?v=IXHzbCuADt0" 79
        , Lesson "Robert Morris (MIT)" "Cloud replicated database, Aurora" "https://www.youtube.com/watch?v=jJSh54J1s5o" 80
        , Lesson "Robert Morris (MIT)" "Cache consistency: Frangipani" "https://www.youtube.com/watch?v=-pKNCjUhPjQ" 80
        , Lesson "Robert Morris (MIT)" "Distributed transactions" "https://www.youtube.com/watch?v=aDp99WDIM_4" 77
        , Lesson "Robert Morris (MIT)" "Spanner" "https://www.youtube.com/watch?v=4eW5SWBi7vs" 79
        , Lesson "Robert Morris (MIT)" "Optimistic concurrency control" "https://www.youtube.com/watch?v=Cw6Nj2evjSs" 83
        , Lesson "Robert Morris (MIT)" "Big data: Spark" "https://www.youtube.com/watch?v=mzIoSW-cInA" 68
        , Lesson "Robert Morris (MIT)" "Cache consistency: Memcached at Facebook" "https://www.youtube.com/watch?v=Myp8z0ybdzM" 78
        , Lesson "Robert Morris (MIT)" "COPS, causal consistency" "https://www.youtube.com/watch?v=fR_NB714EAI" 83
        , Lesson "Robert Morris (MIT)" "Fork consistency, certificate transparency" "https://www.youtube.com/watch?v=UKdLJ7-0iFM" 74
        , Lesson "Robert Morris (MIT)" "Bitcoin" "https://www.youtube.com/watch?v=K_euhRou98Y" 57
        , Lesson "Robert Morris (MIT)" "Blockstack" "https://www.youtube.com/watch?v=XvXK_vZ0BNw" 79
        ]
      )
    , ( "compilers"
      , [ Lesson "Ghassan Shobaki (California State University, Sacramento)" "Introduction and syllabus" "https://www.youtube.com/watch?v=W9B98S2mGGE" 31
        , Lesson "Ghassan Shobaki (California State University, Sacramento)" "Compiler overview: structure and major components" "https://www.youtube.com/watch?v=mH0XqOZ6Yjk" 50
        , Lesson "Ghassan Shobaki (California State University, Sacramento)" "Compiler overview: register allocation concepts" "https://www.youtube.com/watch?v=1oJNDYwDNWY" 49
        , Lesson "Ghassan Shobaki (California State University, Sacramento)" "Compiler overview: instruction scheduling concepts" "https://www.youtube.com/watch?v=iuAmJsVM9hg" 47
        , Lesson "Ghassan Shobaki (California State University, Sacramento)" "Scanning: finite automata and regular expressions" "https://www.youtube.com/watch?v=bR5x5D2mMVg" 48
        , Lesson "Ghassan Shobaki (California State University, Sacramento)" "Scanning: regular expressions for programming languages" "https://www.youtube.com/watch?v=b-MXQ4qVoFU" 32
        , Lesson "Ghassan Shobaki (California State University, Sacramento)" "Scanning: from regular expression to NFA" "https://www.youtube.com/watch?v=ptefJiuvZhk" 28
        , Lesson "Ghassan Shobaki (California State University, Sacramento)" "Scanning: from NFA to DFA, part 1" "https://www.youtube.com/watch?v=QVFSSImRW0Y" 12
        , Lesson "Ghassan Shobaki (California State University, Sacramento)" "Scanning: from NFA to DFA, part 2" "https://www.youtube.com/watch?v=UPwo6tNmBQY" 49
        , Lesson "Ghassan Shobaki (California State University, Sacramento)" "Scanning: from NFA to DFA, part 3" "https://www.youtube.com/watch?v=ul8n60wLGHM" 19
        , Lesson "Ghassan Shobaki (California State University, Sacramento)" "Scanner implementation, part 1" "https://www.youtube.com/watch?v=Vi_IPx4GLSw" 30
        , Lesson "Ghassan Shobaki (California State University, Sacramento)" "Scanner implementation, part 2" "https://www.youtube.com/watch?v=sb2GbNZ0Fw4" 41
        , Lesson "Ghassan Shobaki (California State University, Sacramento)" "Parsing: context-free grammars" "https://www.youtube.com/watch?v=a4H30Af55No" 49
        , Lesson "Ghassan Shobaki (California State University, Sacramento)" "Parsing: grammars for programming language constructs" "https://www.youtube.com/watch?v=HXN2AGMRZWg" 50
        , Lesson "Ghassan Shobaki (California State University, Sacramento)" "LL(1) parsing, part 1" "https://www.youtube.com/watch?v=IAXJ3j2tB_Q" 50
        , Lesson "Ghassan Shobaki (California State University, Sacramento)" "LL(1) parsing: FIRST and FOLLOW sets" "https://www.youtube.com/watch?v=vrWr_5Yk1OA" 50
        , Lesson "Ghassan Shobaki (California State University, Sacramento)" "LL(1) parsing, part 3" "https://www.youtube.com/watch?v=GIXxByw6jYo" 49
        , Lesson "Ghassan Shobaki (California State University, Sacramento)" "Recursive descent parsing" "https://www.youtube.com/watch?v=Twv3q5NNPtM" 45
        , Lesson "Ghassan Shobaki (California State University, Sacramento)" "LR(1) parsing, part 1" "https://www.youtube.com/watch?v=tER4azjgBfI" 50
        , Lesson "Ghassan Shobaki (California State University, Sacramento)" "LR(1) parsing, part 2" "https://www.youtube.com/watch?v=p3AV5jhbL_A" 50
        , Lesson "Ghassan Shobaki (California State University, Sacramento)" "LR(1) parsing, part 3" "https://www.youtube.com/watch?v=r7_5wvnIUO4" 50
        , Lesson "Ghassan Shobaki (California State University, Sacramento)" "LR(1) parsing, part 4" "https://www.youtube.com/watch?v=DiYxgkhRNgE" 45
        , Lesson "Ghassan Shobaki (California State University, Sacramento)" "Syntax-directed translation, part 1" "https://www.youtube.com/watch?v=LBLwKB4cO00" 50
        , Lesson "Ghassan Shobaki (California State University, Sacramento)" "Syntax-directed translation, part 2" "https://www.youtube.com/watch?v=a9Ano-H7uUA" 50
        , Lesson "Ghassan Shobaki (California State University, Sacramento)" "Code generation for expressions" "https://www.youtube.com/watch?v=jKN_kjtb128" 35
        , Lesson "Ghassan Shobaki (California State University, Sacramento)" "Code generation for conditionals and loops, part 1" "https://www.youtube.com/watch?v=y_L4cC7cgag" 41
        , Lesson "Ghassan Shobaki (California State University, Sacramento)" "Code generation for conditionals and loops, part 2" "https://www.youtube.com/watch?v=xh_U5FaCID4" 18
        , Lesson "Ghassan Shobaki (California State University, Sacramento)" "Local register allocation, part 1" "https://www.youtube.com/watch?v=8x057jVBCVM" 42
        , Lesson "Ghassan Shobaki (California State University, Sacramento)" "Local register allocation, part 2" "https://www.youtube.com/watch?v=Q0VTbJeJ8To" 42
        , Lesson "Ghassan Shobaki (California State University, Sacramento)" "Global register allocation, part 1" "https://www.youtube.com/watch?v=e_Mn0SI_lI8" 48
        , Lesson "Ghassan Shobaki (California State University, Sacramento)" "Global register allocation, part 2" "https://www.youtube.com/watch?v=K6YIXlM1Wj8" 41
        , Lesson "Ghassan Shobaki (California State University, Sacramento)" "Global register allocation, part 3" "https://www.youtube.com/watch?v=xs_Ef4ThDAo" 18
        , Lesson "Ghassan Shobaki (California State University, Sacramento)" "Instruction scheduling, part 1" "https://www.youtube.com/watch?v=0wYgorCBaxM" 48
        , Lesson "Ghassan Shobaki (California State University, Sacramento)" "Instruction scheduling, part 2" "https://www.youtube.com/watch?v=IezEeP2R4iA" 48
        , Lesson "Ghassan Shobaki (California State University, Sacramento)" "Intermediate-level optimizations, part 1" "https://www.youtube.com/watch?v=cd1gndixx2A" 45
        , Lesson "Ghassan Shobaki (California State University, Sacramento)" "Intermediate-level optimizations, part 2" "https://www.youtube.com/watch?v=WrtT3Xwbt4s" 51
        , Lesson "Ghassan Shobaki (California State University, Sacramento)" "Intermediate-level optimizations, part 3" "https://www.youtube.com/watch?v=zTey9_rPYSI" 25
        , Lesson "Ghassan Shobaki (California State University, Sacramento)" "Program performance and profile-guided optimization" "https://www.youtube.com/watch?v=himxl1YiB6c" 20
        ]
      )
    , ( "numerical-methods"
      , [ Lesson "Jeffrey Chasnov (Hong Kong University of Science and Technology)" "Binary numbers" "https://www.youtube.com/watch?v=2zd-TgHJgVU" 11
        , Lesson "Jeffrey Chasnov (Hong Kong University of Science and Technology)" "Double precision" "https://www.youtube.com/watch?v=3RTbnzHtf7Q" 14
        , Lesson "Jeffrey Chasnov (Hong Kong University of Science and Technology)" "MATLAB as a calculator" "https://www.youtube.com/watch?v=Z2b5sAq-inQ" 6
        , Lesson "Jeffrey Chasnov (Hong Kong University of Science and Technology)" "Scripts and functions in MATLAB" "https://www.youtube.com/watch?v=LY0IsQvEqhE" 8
        , Lesson "Jeffrey Chasnov (Hong Kong University of Science and Technology)" "Vectors in MATLAB" "https://www.youtube.com/watch?v=1sFzTZ0mpi0" 6
        , Lesson "Jeffrey Chasnov (Hong Kong University of Science and Technology)" "Line plots in MATLAB" "https://www.youtube.com/watch?v=dw4a1SmUw7Q" 7
        , Lesson "Jeffrey Chasnov (Hong Kong University of Science and Technology)" "Matrices in MATLAB" "https://www.youtube.com/watch?v=hpQpsL0_WA8" 8
        , Lesson "Jeffrey Chasnov (Hong Kong University of Science and Technology)" "Logicals in MATLAB" "https://www.youtube.com/watch?v=zUq5TNff5mo" 4
        , Lesson "Jeffrey Chasnov (Hong Kong University of Science and Technology)" "Conditionals in MATLAB" "https://www.youtube.com/watch?v=jEIQqdcrkWQ" 4
        , Lesson "Jeffrey Chasnov (Hong Kong University of Science and Technology)" "Loops in MATLAB" "https://www.youtube.com/watch?v=gx922llI3ro" 5
        , Lesson "Jeffrey Chasnov (Hong Kong University of Science and Technology)" "Project I: logistic map, part A" "https://www.youtube.com/watch?v=mhHrjvmPnFY" 17
        , Lesson "Jeffrey Chasnov (Hong Kong University of Science and Technology)" "Project I: logistic map, part B" "https://www.youtube.com/watch?v=wuWdpgYi78A" 8
        , Lesson "Jeffrey Chasnov (Hong Kong University of Science and Technology)" "Bisection method" "https://www.youtube.com/watch?v=mzQFGOvH-mk" 9
        , Lesson "Jeffrey Chasnov (Hong Kong University of Science and Technology)" "Newton's method" "https://www.youtube.com/watch?v=cf_NK7NlWrs" 10
        , Lesson "Jeffrey Chasnov (Hong Kong University of Science and Technology)" "Secant method" "https://www.youtube.com/watch?v=Zz8AYQ8c5-U" 10
        , Lesson "Jeffrey Chasnov (Hong Kong University of Science and Technology)" "Order of convergence" "https://www.youtube.com/watch?v=dHQVQG8NqR8" 5
        , Lesson "Jeffrey Chasnov (Hong Kong University of Science and Technology)" "Convergence of Newton's method" "https://www.youtube.com/watch?v=IPP1p0NKdeo" 11
        , Lesson "Jeffrey Chasnov (Hong Kong University of Science and Technology)" "Fractals from Newton's method" "https://www.youtube.com/watch?v=vuL87WfRIQE" 8
        , Lesson "Jeffrey Chasnov (Hong Kong University of Science and Technology)" "Coding the Newton fractal" "https://www.youtube.com/watch?v=_FrpXPbP-zk" 22
        , Lesson "Jeffrey Chasnov (Hong Kong University of Science and Technology)" "Root-finding in MATLAB" "https://www.youtube.com/watch?v=Bel9Z5INuOg" 9
        , Lesson "Jeffrey Chasnov (Hong Kong University of Science and Technology)" "Project II: Feigenbaum delta, part A" "https://www.youtube.com/watch?v=Od3a6kx3t2k" 17
        , Lesson "Jeffrey Chasnov (Hong Kong University of Science and Technology)" "Project II: Feigenbaum delta, part B" "https://www.youtube.com/watch?v=Qbc2AdcHWRo" 18
        , Lesson "Jeffrey Chasnov (Hong Kong University of Science and Technology)" "Project II: Feigenbaum delta, part C" "https://www.youtube.com/watch?v=c7msbbiXtLw" 9
        , Lesson "Jeffrey Chasnov (Hong Kong University of Science and Technology)" "Gaussian elimination without pivoting" "https://www.youtube.com/watch?v=S5dL9xOj0lU" 11
        , Lesson "Jeffrey Chasnov (Hong Kong University of Science and Technology)" "Gaussian elimination with partial pivoting" "https://www.youtube.com/watch?v=WU3tSs5q1MM" 5
        , Lesson "Jeffrey Chasnov (Hong Kong University of Science and Technology)" "LU decomposition with partial pivoting" "https://www.youtube.com/watch?v=WgaFycuL8z0" 11
        , Lesson "Jeffrey Chasnov (Hong Kong University of Science and Technology)" "Operation counts" "https://www.youtube.com/watch?v=3yLy9vUihTc" 9
        , Lesson "Jeffrey Chasnov (Hong Kong University of Science and Technology)" "Operation counts for Gaussian elimination" "https://www.youtube.com/watch?v=WLqtv-fr0R4" 9
        , Lesson "Jeffrey Chasnov (Hong Kong University of Science and Technology)" "Operation counts for forward/backward substitution" "https://www.youtube.com/watch?v=_IbtdLqeisg" 7
        , Lesson "Jeffrey Chasnov (Hong Kong University of Science and Technology)" "Eigenvalue power method" "https://www.youtube.com/watch?v=_PDyi5BVY-E" 11
        , Lesson "Jeffrey Chasnov (Hong Kong University of Science and Technology)" "Eigenvalue power method (example)" "https://www.youtube.com/watch?v=nKd0lu3yThg" 8
        , Lesson "Jeffrey Chasnov (Hong Kong University of Science and Technology)" "Matrix algebra in MATLAB" "https://www.youtube.com/watch?v=QimxbtqF8es" 12
        , Lesson "Jeffrey Chasnov (Hong Kong University of Science and Technology)" "Systems of nonlinear equations" "https://www.youtube.com/watch?v=wrQA1_nei7w" 10
        , Lesson "Jeffrey Chasnov (Hong Kong University of Science and Technology)" "Systems of nonlinear equations (example)" "https://www.youtube.com/watch?v=IaZPy6noXc8" 10
        , Lesson "Jeffrey Chasnov (Hong Kong University of Science and Technology)" "Project III: fractals from the Lorenz equations" "https://www.youtube.com/watch?v=4fV2fm6whEQ" 9
        , Lesson "Jeffrey Chasnov (Hong Kong University of Science and Technology)" "Midpoint rule" "https://www.youtube.com/watch?v=9RZZgQl5TpU" 8
        , Lesson "Jeffrey Chasnov (Hong Kong University of Science and Technology)" "Trapezoidal rule" "https://www.youtube.com/watch?v=K4x3aBY62hc" 8
        , Lesson "Jeffrey Chasnov (Hong Kong University of Science and Technology)" "Simpson's rule" "https://www.youtube.com/watch?v=Z6-W6AXqFFs" 6
        , Lesson "Jeffrey Chasnov (Hong Kong University of Science and Technology)" "Composite quadrature rules" "https://www.youtube.com/watch?v=6x28YeHIkc4" 13
        , Lesson "Jeffrey Chasnov (Hong Kong University of Science and Technology)" "Gaussian quadrature" "https://www.youtube.com/watch?v=w2xjlPwYock" 9
        , Lesson "Jeffrey Chasnov (Hong Kong University of Science and Technology)" "Adaptive quadrature" "https://www.youtube.com/watch?v=U4NUXAwwR8E" 12
        , Lesson "Jeffrey Chasnov (Hong Kong University of Science and Technology)" "Quadrature in MATLAB" "https://www.youtube.com/watch?v=wbfzKRM_6lI" 4
        , Lesson "Jeffrey Chasnov (Hong Kong University of Science and Technology)" "Interpolation" "https://www.youtube.com/watch?v=RpxoN9-i7Jc" 10
        , Lesson "Jeffrey Chasnov (Hong Kong University of Science and Technology)" "Cubic spline interpolation, part A" "https://www.youtube.com/watch?v=LaolbjAzZvg" 16
        , Lesson "Jeffrey Chasnov (Hong Kong University of Science and Technology)" "Cubic spline interpolation, part B" "https://www.youtube.com/watch?v=4VpE9Tbie14" 11
        , Lesson "Jeffrey Chasnov (Hong Kong University of Science and Technology)" "Interpolation in MATLAB" "https://www.youtube.com/watch?v=0JrYTW-N2BA" 5
        , Lesson "Jeffrey Chasnov (Hong Kong University of Science and Technology)" "Project IV: Bessel functions and their zeros" "https://www.youtube.com/watch?v=NoblEFn49sw" 7
        , Lesson "Jeffrey Chasnov (Hong Kong University of Science and Technology)" "Euler method" "https://www.youtube.com/watch?v=WMQ2Cac4sqw" 7
        , Lesson "Jeffrey Chasnov (Hong Kong University of Science and Technology)" "Modified Euler method" "https://www.youtube.com/watch?v=d3sZa3T2TJw" 10
        , Lesson "Jeffrey Chasnov (Hong Kong University of Science and Technology)" "Runge-Kutta methods" "https://www.youtube.com/watch?v=C4UymmEi3Kw" 12
        , Lesson "Jeffrey Chasnov (Hong Kong University of Science and Technology)" "Second-order Runge-Kutta methods" "https://www.youtube.com/watch?v=wIiCaSzMJFw" 8
        , Lesson "Jeffrey Chasnov (Hong Kong University of Science and Technology)" "Higher-order Runge-Kutta methods" "https://www.youtube.com/watch?v=40NvJNrmHhw" 11
        , Lesson "Jeffrey Chasnov (Hong Kong University of Science and Technology)" "Higher-order ODEs and systems" "https://www.youtube.com/watch?v=wu1sS1g5ivs" 7
        , Lesson "Jeffrey Chasnov (Hong Kong University of Science and Technology)" "Adaptive Runge-Kutta methods" "https://www.youtube.com/watch?v=6bCBXvsD7gw" 13
        , Lesson "Jeffrey Chasnov (Hong Kong University of Science and Technology)" "Integrating ODEs in MATLAB, part A" "https://www.youtube.com/watch?v=uyXXWxx_zIo" 16
        , Lesson "Jeffrey Chasnov (Hong Kong University of Science and Technology)" "Integrating ODEs in MATLAB, part B" "https://www.youtube.com/watch?v=YdhN_gGuPiA" 7
        , Lesson "Jeffrey Chasnov (Hong Kong University of Science and Technology)" "Shooting method for boundary value problems" "https://www.youtube.com/watch?v=qIfxydBEdzg" 12
        , Lesson "Jeffrey Chasnov (Hong Kong University of Science and Technology)" "Project V: two-body problem, part A" "https://www.youtube.com/watch?v=lDKnPVCVzSQ" 10
        , Lesson "Jeffrey Chasnov (Hong Kong University of Science and Technology)" "Project V: two-body problem, part B" "https://www.youtube.com/watch?v=1i4dE3cp_44" 11
        , Lesson "Jeffrey Chasnov (Hong Kong University of Science and Technology)" "Boundary and initial value problems" "https://www.youtube.com/watch?v=tMO28AakkZ8" 5
        , Lesson "Jeffrey Chasnov (Hong Kong University of Science and Technology)" "Central difference approximation" "https://www.youtube.com/watch?v=Tfo12ylAMso" 9
        , Lesson "Jeffrey Chasnov (Hong Kong University of Science and Technology)" "Discrete Laplace equation" "https://www.youtube.com/watch?v=5-QAgZ81gg0" 10
        , Lesson "Jeffrey Chasnov (Hong Kong University of Science and Technology)" "Natural ordering" "https://www.youtube.com/watch?v=0Wq2U_6ibSw" 9
        , Lesson "Jeffrey Chasnov (Hong Kong University of Science and Technology)" "Matrix formulation of the Laplace equation" "https://www.youtube.com/watch?v=NcVifhGXwrs" 12
        , Lesson "Jeffrey Chasnov (Hong Kong University of Science and Technology)" "MATLAB solves the Laplace equation (direct method)" "https://www.youtube.com/watch?v=kl3c7XGRN9g" 17
        , Lesson "Jeffrey Chasnov (Hong Kong University of Science and Technology)" "Jacobi, Gauss-Seidel and SOR methods" "https://www.youtube.com/watch?v=QpzOttega9s" 12
        , Lesson "Jeffrey Chasnov (Hong Kong University of Science and Technology)" "Red-black ordering" "https://www.youtube.com/watch?v=giTZ89q-Bpk" 3
        , Lesson "Jeffrey Chasnov (Hong Kong University of Science and Technology)" "MATLAB solves the Laplace equation (iterative method)" "https://www.youtube.com/watch?v=vz-enxt57yY" 12
        , Lesson "Jeffrey Chasnov (Hong Kong University of Science and Technology)" "Explicit methods for solving the diffusion equation" "https://www.youtube.com/watch?v=MEqYYjGcnww" 14
        , Lesson "Jeffrey Chasnov (Hong Kong University of Science and Technology)" "Von Neumann stability analysis of the FTCS scheme" "https://www.youtube.com/watch?v=QUiUGNwNNmo" 15
        , Lesson "Jeffrey Chasnov (Hong Kong University of Science and Technology)" "Implicit methods for solving the diffusion equation" "https://www.youtube.com/watch?v=DgyGoLxWmcg" 8
        , Lesson "Jeffrey Chasnov (Hong Kong University of Science and Technology)" "Crank-Nicolson method for the diffusion equation" "https://www.youtube.com/watch?v=f_JZRjt8AZ4" 14
        , Lesson "Jeffrey Chasnov (Hong Kong University of Science and Technology)" "MATLAB solution of the diffusion equation" "https://www.youtube.com/watch?v=S3DXGvrdx1w" 12
        , Lesson "Jeffrey Chasnov (Hong Kong University of Science and Technology)" "Project VI: two-dimensional diffusion equation" "https://www.youtube.com/watch?v=-DJJqgr6HdE" 12
        ]
      )
    , ( "performance-engineering"
      , [ Lesson "Charles Leiserson and Julian Shun (MIT)" "Introduction and matrix multiplication" "https://www.youtube.com/watch?v=o7h_sYMk_oc" 60
        , Lesson "Charles Leiserson and Julian Shun (MIT)" "Bentley rules for optimizing work" "https://www.youtube.com/watch?v=H-1-X9bkop8" 80
        , Lesson "Charles Leiserson and Julian Shun (MIT)" "Bit hacks" "https://www.youtube.com/watch?v=ZusiKXcz_ac" 79
        , Lesson "Charles Leiserson and Julian Shun (MIT)" "Assembly language and computer architecture" "https://www.youtube.com/watch?v=L1ung0wil9Y" 78
        , Lesson "Charles Leiserson and Julian Shun (MIT)" "C to assembly" "https://www.youtube.com/watch?v=wt7a5BOztuM" 82
        , Lesson "Charles Leiserson and Julian Shun (MIT)" "Multicore programming" "https://www.youtube.com/watch?v=dx98pqJvZVk" 77
        , Lesson "Charles Leiserson and Julian Shun (MIT)" "Races and parallelism" "https://www.youtube.com/watch?v=a_R_DpsENfk" 75
        , Lesson "Charles Leiserson and Julian Shun (MIT)" "Analysis of multithreaded algorithms" "https://www.youtube.com/watch?v=6I26_r1BKd8" 78
        , Lesson "Charles Leiserson and Julian Shun (MIT)" "What compilers can and cannot do" "https://www.youtube.com/watch?v=ulJm7_aTiQM" 79
        , Lesson "Charles Leiserson and Julian Shun (MIT)" "Measurement and timing" "https://www.youtube.com/watch?v=LvX3g45ynu8" 81
        , Lesson "Charles Leiserson and Julian Shun (MIT)" "Storage allocation" "https://www.youtube.com/watch?v=nmMUUuXhk2A" 65
        , Lesson "Charles Leiserson and Julian Shun (MIT)" "Parallel storage allocation" "https://www.youtube.com/watch?v=d5e_YJGXXFU" 77
        , Lesson "Charles Leiserson and Julian Shun (MIT)" "The Cilk runtime system" "https://www.youtube.com/watch?v=Z7r4aAZ9Vqo" 82
        , Lesson "Charles Leiserson and Julian Shun (MIT)" "Caching and cache-efficient algorithms" "https://www.youtube.com/watch?v=xDKnMXtZKq8" 78
        , Lesson "Charles Leiserson and Julian Shun (MIT)" "Cache-oblivious algorithms" "https://www.youtube.com/watch?v=xwE568oVQ1Y" 82
        , Lesson "Charles Leiserson and Julian Shun (MIT)" "Nondeterministic parallel programming" "https://www.youtube.com/watch?v=mXkPCaZUXhg" 82
        , Lesson "Charles Leiserson and Julian Shun (MIT)" "Synchronization without locks" "https://www.youtube.com/watch?v=5sZo3SrLrGA" 80
        , Lesson "Charles Leiserson and Julian Shun (MIT)" "Domain specific languages and autotuning" "https://www.youtube.com/watch?v=bd-mavr5YlA" 71
        , Lesson "Charles Leiserson and Julian Shun (MIT)" "Leiserchess codewalk" "https://www.youtube.com/watch?v=euO8bqSW_Ow" 73
        , Lesson "Charles Leiserson and Julian Shun (MIT)" "Speculative parallelism and Leiserchess" "https://www.youtube.com/watch?v=gyaqXwi4BDk" 83
        , Lesson "Charles Leiserson and Julian Shun (MIT)" "Tuning a TSP algorithm" "https://www.youtube.com/watch?v=SS5KfIFzfEE" 81
        , Lesson "Charles Leiserson and Julian Shun (MIT)" "Graph optimization" "https://www.youtube.com/watch?v=IT_4fw6gfJw" 79
        , Lesson "Charles Leiserson and Julian Shun (MIT)" "High performance in dynamic languages" "https://www.youtube.com/watch?v=6JcMuFgnA6U" 86
        ]
      )
    , ( "advanced-algorithms"
      , [ Lesson "Erik Demaine, Srini Devadas and Nancy Lynch (MIT)" "Course overview, interval scheduling" "https://www.youtube.com/watch?v=2P-yW7LQr08" 84
        , Lesson "Erik Demaine, Srini Devadas and Nancy Lynch (MIT)" "Divide and conquer: convex hull, median finding" "https://www.youtube.com/watch?v=EzeYI7p9MjU" 81
        , Lesson "Erik Demaine, Srini Devadas and Nancy Lynch (MIT)" "Divide and conquer: FFT" "https://www.youtube.com/watch?v=iTMn0Kt18tg" 81
        , Lesson "Erik Demaine, Srini Devadas and Nancy Lynch (MIT)" "Divide and conquer: van Emde Boas trees" "https://www.youtube.com/watch?v=hmReJCupbNU" 80
        , Lesson "Erik Demaine, Srini Devadas and Nancy Lynch (MIT)" "Amortized analysis" "https://www.youtube.com/watch?v=3MpzavN3Mco" 76
        , Lesson "Erik Demaine, Srini Devadas and Nancy Lynch (MIT)" "Randomization: matrix multiply, quicksort" "https://www.youtube.com/watch?v=cNB2lADK3_s" 82
        , Lesson "Erik Demaine, Srini Devadas and Nancy Lynch (MIT)" "Randomization: skip lists" "https://www.youtube.com/watch?v=2g9OSRKJuzM" 81
        , Lesson "Erik Demaine, Srini Devadas and Nancy Lynch (MIT)" "Randomization: universal and perfect hashing" "https://www.youtube.com/watch?v=z0lJ2k0sl1g" 82
        , Lesson "Erik Demaine, Srini Devadas and Nancy Lynch (MIT)" "Augmentation: range trees" "https://www.youtube.com/watch?v=xVka6z1hu-I" 85
        , Lesson "Erik Demaine, Srini Devadas and Nancy Lynch (MIT)" "Advanced dynamic programming" "https://www.youtube.com/watch?v=Tw1k46ywN6E" 80
        , Lesson "Erik Demaine, Srini Devadas and Nancy Lynch (MIT)" "Dynamic programming: all-pairs shortest paths" "https://www.youtube.com/watch?v=NzgFUwOaoIw" 82
        , Lesson "Erik Demaine, Srini Devadas and Nancy Lynch (MIT)" "Greedy algorithms: minimum spanning tree" "https://www.youtube.com/watch?v=tKwnms5iRBU" 82
        , Lesson "Erik Demaine, Srini Devadas and Nancy Lynch (MIT)" "Max flow, min cut" "https://www.youtube.com/watch?v=VYZGlgzr_As" 83
        , Lesson "Erik Demaine, Srini Devadas and Nancy Lynch (MIT)" "Matching" "https://www.youtube.com/watch?v=8C_T4iTzPCU" 83
        , Lesson "Erik Demaine, Srini Devadas and Nancy Lynch (MIT)" "Linear programming: LP, reductions, simplex" "https://www.youtube.com/watch?v=WwMz2fJwUCg" 82
        , Lesson "Erik Demaine, Srini Devadas and Nancy Lynch (MIT)" "Complexity: P, NP, NP-completeness, reductions" "https://www.youtube.com/watch?v=eHZifpgyH_4" 85
        , Lesson "Erik Demaine, Srini Devadas and Nancy Lynch (MIT)" "Approximation algorithms" "https://www.youtube.com/watch?v=MEz1J9wY2iM" 81
        , Lesson "Erik Demaine, Srini Devadas and Nancy Lynch (MIT)" "Fixed-parameter algorithms" "https://www.youtube.com/watch?v=4q-jmGrmxKs" 78
        , Lesson "Erik Demaine, Srini Devadas and Nancy Lynch (MIT)" "Synchronous distributed algorithms: symmetry breaking, shortest-paths spanning trees" "https://www.youtube.com/watch?v=mUBmcbbJNf4" 78
        , Lesson "Erik Demaine, Srini Devadas and Nancy Lynch (MIT)" "Asynchronous distributed algorithms: shortest-paths spanning trees" "https://www.youtube.com/watch?v=EQjwWn-WrdI" 72
        , Lesson "Erik Demaine, Srini Devadas and Nancy Lynch (MIT)" "Cryptography: hash functions" "https://www.youtube.com/watch?v=KqqOXndnvic" 82
        , Lesson "Erik Demaine, Srini Devadas and Nancy Lynch (MIT)" "Cryptography: encryption" "https://www.youtube.com/watch?v=9TNI2wHmaeI" 84
        , Lesson "Erik Demaine, Srini Devadas and Nancy Lynch (MIT)" "Cache-oblivious algorithms: medians and matrices" "https://www.youtube.com/watch?v=CSqbjfCCLrU" 80
        , Lesson "Erik Demaine, Srini Devadas and Nancy Lynch (MIT)" "Cache-oblivious algorithms: searching and sorting" "https://www.youtube.com/watch?v=C6EWVBNCxsc" 78
        ]
      )
    , ( "multivariable-calculus"
      , [ Lesson "Denis Auroux (MIT)" "Dot product" "https://www.youtube.com/watch?v=PxCxlsl_YwY" 39
        , Lesson "Denis Auroux (MIT)" "Determinants and cross product" "https://www.youtube.com/watch?v=9FLItlbBUPY" 53
        , Lesson "Denis Auroux (MIT)" "Matrices and inverse matrices" "https://www.youtube.com/watch?v=bHdzkFrgRcA" 51
        , Lesson "Denis Auroux (MIT)" "Square systems and equations of planes" "https://www.youtube.com/watch?v=YBajUR3EFSM" 49
        , Lesson "Denis Auroux (MIT)" "Parametric equations for lines and curves" "https://www.youtube.com/watch?v=57jzPlxf4fk" 51
        , Lesson "Denis Auroux (MIT)" "Velocity, acceleration and Kepler's second law" "https://www.youtube.com/watch?v=0D4BbCa4gHo" 48
        , Lesson "Denis Auroux (MIT)" "Review" "https://www.youtube.com/watch?v=U1EcnfTKXJ0" 50
        , Lesson "Denis Auroux (MIT)" "Level curves, partial derivatives and tangent plane" "https://www.youtube.com/watch?v=dK3NEf13nPc" 46
        , Lesson "Denis Auroux (MIT)" "Max-min problems and least squares" "https://www.youtube.com/watch?v=UYe98CcxPbs" 50
        , Lesson "Denis Auroux (MIT)" "Second derivative test, boundaries and infinity" "https://www.youtube.com/watch?v=3_goGnJm5sA" 52
        , Lesson "Denis Auroux (MIT)" "Differentials and chain rule" "https://www.youtube.com/watch?v=7eZVshlT33Q" 50
        , Lesson "Denis Auroux (MIT)" "Gradient, directional derivative and tangent plane" "https://www.youtube.com/watch?v=2XraaWefBd8" 50
        , Lesson "Denis Auroux (MIT)" "Lagrange multipliers" "https://www.youtube.com/watch?v=15HVevXRsBA" 50
        , Lesson "Denis Auroux (MIT)" "Non-independent variables" "https://www.youtube.com/watch?v=23xbkrpQuAo" 49
        , Lesson "Denis Auroux (MIT)" "Partial differential equations and review" "https://www.youtube.com/watch?v=ChiM2-MV-qM" 45
        , Lesson "Denis Auroux (MIT)" "Double integrals" "https://www.youtube.com/watch?v=YP_B0AapU0c" 48
        , Lesson "Denis Auroux (MIT)" "Double integrals in polar coordinates and applications" "https://www.youtube.com/watch?v=60e4hdCi1D4" 52
        , Lesson "Denis Auroux (MIT)" "Change of variables" "https://www.youtube.com/watch?v=UZb9hZIAvL4" 50
        , Lesson "Denis Auroux (MIT)" "Vector fields and line integrals in the plane" "https://www.youtube.com/watch?v=xrypSZU8cBE" 51
        , Lesson "Denis Auroux (MIT)" "Path independence and conservative fields" "https://www.youtube.com/watch?v=o7UCBjGsRTE" 50
        , Lesson "Denis Auroux (MIT)" "Gradient fields and potential functions" "https://www.youtube.com/watch?v=z5TPjZrsp2k" 50
        , Lesson "Denis Auroux (MIT)" "Green's theorem" "https://www.youtube.com/watch?v=tYdoS0tkAHA" 47
        , Lesson "Denis Auroux (MIT)" "Flux and the normal form of Green's theorem" "https://www.youtube.com/watch?v=_CdoRiNSrqI" 50
        , Lesson "Denis Auroux (MIT)" "Simply connected regions and review" "https://www.youtube.com/watch?v=PnPIqh7Frlw" 49
        , Lesson "Denis Auroux (MIT)" "Triple integrals in rectangular and cylindrical coordinates" "https://www.youtube.com/watch?v=44R5HgbrUmc" 49
        , Lesson "Denis Auroux (MIT)" "Spherical coordinates and surface area" "https://www.youtube.com/watch?v=RMBGQtwkoyU" 51
        , Lesson "Denis Auroux (MIT)" "Vector fields in 3D, surface integrals and flux" "https://www.youtube.com/watch?v=phk05iSMezA" 51
        , Lesson "Denis Auroux (MIT)" "Divergence theorem" "https://www.youtube.com/watch?v=WfEQabCGAqI" 49
        , Lesson "Denis Auroux (MIT)" "Divergence theorem, applications and proof" "https://www.youtube.com/watch?v=wu8kXZSAp20" 50
        , Lesson "Denis Auroux (MIT)" "Line integrals in space, curl and exactness" "https://www.youtube.com/watch?v=seO7-TwXH_I" 50
        , Lesson "Denis Auroux (MIT)" "Stokes' theorem" "https://www.youtube.com/watch?v=tzoYhe3H5dM" 48
        , Lesson "Denis Auroux (MIT)" "Stokes' theorem continued and review" "https://www.youtube.com/watch?v=sr7kCpzAuYw" 50
        , Lesson "Denis Auroux (MIT)" "Topological considerations and Maxwell's equations" "https://www.youtube.com/watch?v=BChhAS1sFvA" 29
        , Lesson "Denis Auroux (MIT)" "Final review" "https://www.youtube.com/watch?v=ZwpwmGP5ITM" 44
        , Lesson "Denis Auroux (MIT)" "Final review, continued" "https://www.youtube.com/watch?v=24v9onS9Kcg" 49
        ]
      )
    , ( "data-science"
      , [ Lesson "John Guttag and Eric Grimson (MIT)" "Introduction and optimization problems" "https://www.youtube.com/watch?v=C1lhuz6pZC0" 41
        , Lesson "John Guttag and Eric Grimson (MIT)" "Optimization problems" "https://www.youtube.com/watch?v=uK5yvoXnkSk" 48
        , Lesson "John Guttag and Eric Grimson (MIT)" "Graph-theoretic models" "https://www.youtube.com/watch?v=V_TulH374hw" 50
        , Lesson "John Guttag and Eric Grimson (MIT)" "Stochastic thinking" "https://www.youtube.com/watch?v=-1BnXEwHUok" 50
        , Lesson "John Guttag and Eric Grimson (MIT)" "Random walks" "https://www.youtube.com/watch?v=6wUD_gp5WeE" 49
        , Lesson "John Guttag and Eric Grimson (MIT)" "Monte Carlo simulation" "https://www.youtube.com/watch?v=OgO1gpXSUzU" 50
        , Lesson "John Guttag and Eric Grimson (MIT)" "Confidence intervals" "https://www.youtube.com/watch?v=rUxP7TM8-wo" 50
        , Lesson "John Guttag and Eric Grimson (MIT)" "Sampling and standard error" "https://www.youtube.com/watch?v=soZv_KKax3E" 47
        , Lesson "John Guttag and Eric Grimson (MIT)" "Understanding experimental data" "https://www.youtube.com/watch?v=vIFKGFl1Cn8" 47
        , Lesson "John Guttag and Eric Grimson (MIT)" "Understanding experimental data, continued" "https://www.youtube.com/watch?v=fQvg-hh9dUw" 51
        , Lesson "John Guttag and Eric Grimson (MIT)" "Introduction to machine learning" "https://www.youtube.com/watch?v=h0e2HAPTGF4" 52
        , Lesson "John Guttag and Eric Grimson (MIT)" "Clustering" "https://www.youtube.com/watch?v=esmzYhuFnds" 51
        , Lesson "John Guttag and Eric Grimson (MIT)" "Classification" "https://www.youtube.com/watch?v=eg8DJYwdMyg" 50
        , Lesson "John Guttag and Eric Grimson (MIT)" "Classification and statistical sins" "https://www.youtube.com/watch?v=K2SC-WPdT6k" 49
        , Lesson "John Guttag and Eric Grimson (MIT)" "Statistical sins and wrap-up" "https://www.youtube.com/watch?v=iOZVbILaIZc" 45
        ]
      )
    , ( "cryptography"
      , [ Lesson "Christof Paar (Ruhr University Bochum)" "Introduction to cryptography" "https://www.youtube.com/watch?v=2aHkqB2-46k" 77
        , Lesson "Christof Paar (Ruhr University Bochum)" "Modular arithmetic and historical ciphers" "https://www.youtube.com/watch?v=W1SY6qKZrUk" 91
        , Lesson "Christof Paar (Ruhr University Bochum)" "Stream ciphers, random numbers and the one-time pad" "https://www.youtube.com/watch?v=AELVJL0axRs" 90
        , Lesson "Christof Paar (Ruhr University Bochum)" "Stream ciphers and linear feedback shift registers" "https://www.youtube.com/watch?v=sKUhFpVxNWc" 90
        , Lesson "Christof Paar (Ruhr University Bochum)" "DES encryption" "https://www.youtube.com/watch?v=kPBJIhpcZgE" 94
        , Lesson "Christof Paar (Ruhr University Bochum)" "DES key schedule and decryption" "https://www.youtube.com/watch?v=l-7YW06BFNs" 67
        , Lesson "Christof Paar (Ruhr University Bochum)" "Galois fields for AES" "https://www.youtube.com/watch?v=x1v2tX4_dkQ" 91
        , Lesson "Christof Paar (Ruhr University Bochum)" "Advanced Encryption Standard (AES)" "https://www.youtube.com/watch?v=NHuibtoL_qk" 93
        , Lesson "Christof Paar (Ruhr University Bochum)" "Modes of operation for block ciphers" "https://www.youtube.com/watch?v=4FBgb2uobWI" 85
        , Lesson "Christof Paar (Ruhr University Bochum)" "Multiple encryption and brute-force attacks" "https://www.youtube.com/watch?v=M10BVpTCzGg" 88
        , Lesson "Christof Paar (Ruhr University Bochum)" "Number theory for public-key cryptography" "https://www.youtube.com/watch?v=fq6SXByItUI" 91
        , Lesson "Christof Paar (Ruhr University Bochum)" "RSA and efficient exponentiation" "https://www.youtube.com/watch?v=QSlWzKNbKrU" 88
        , Lesson "Christof Paar (Ruhr University Bochum)" "Diffie-Hellman key exchange and the discrete log problem" "https://www.youtube.com/watch?v=aeOzBCbwxUo" 81
        , Lesson "Christof Paar (Ruhr University Bochum)" "The generalized discrete log problem and the security of Diffie-Hellman" "https://www.youtube.com/watch?v=IGqrbM52wtg" 89
        , Lesson "Christof Paar (Ruhr University Bochum)" "Elgamal encryption" "https://www.youtube.com/watch?v=tKNY1zhK3sQ" 78
        , Lesson "Christof Paar (Ruhr University Bochum)" "Introduction to elliptic curves" "https://www.youtube.com/watch?v=vnpZXJL6QCQ" 81
        , Lesson "Christof Paar (Ruhr University Bochum)" "Elliptic curve cryptography" "https://www.youtube.com/watch?v=zTt4gvuQ6sY" 87
        , Lesson "Christof Paar (Ruhr University Bochum)" "Digital signatures and security services" "https://www.youtube.com/watch?v=jbBe4AS5pk0" 77
        , Lesson "Christof Paar (Ruhr University Bochum)" "Elgamal digital signature" "https://www.youtube.com/watch?v=AQXRX55hgHs" 82
        , Lesson "Christof Paar (Ruhr University Bochum)" "Hash functions" "https://www.youtube.com/watch?v=tLkHk__-M6Q" 65
        , Lesson "Christof Paar (Ruhr University Bochum)" "SHA-1" "https://www.youtube.com/watch?v=JIhZWgJA-9o" 79
        , Lesson "Christof Paar (Ruhr University Bochum)" "SHA-3" "https://www.youtube.com/watch?v=JWskjzgiIa4" 98
        , Lesson "Christof Paar (Ruhr University Bochum)" "Hash-based post-quantum cryptography" "https://www.youtube.com/watch?v=aw8K-ljRpIE" 101
        , Lesson "Christof Paar (Ruhr University Bochum)" "Merkle signature scheme" "https://www.youtube.com/watch?v=CPysWGEv5eY" 93
        , Lesson "Christof Paar (Ruhr University Bochum)" "Message authentication codes and HMAC" "https://www.youtube.com/watch?v=DiLPn_ldAAQ" 75
        , Lesson "Christof Paar (Ruhr University Bochum)" "Symmetric key establishment and Kerberos" "https://www.youtube.com/watch?v=iaH8UG2yMg4" 54
        , Lesson "Christof Paar (Ruhr University Bochum)" "Man-in-the-middle attacks, certificates and PKI" "https://www.youtube.com/watch?v=B9UirR9YDnQ" 70
        ]
      )
    , ( "functional-programming"
      , [ Lesson "Graham Hutton (University of Nottingham)" "Course overview" "https://www.youtube.com/watch?v=qThX0aoW9YI" 8
        , Lesson "Graham Hutton (University of Nottingham)" "Haskell demo" "https://www.youtube.com/watch?v=Qmi6T2AKA3k" 7
        , Lesson "Graham Hutton (University of Nottingham)" "Introduction" "https://www.youtube.com/watch?v=RS3X-KpefdE" 35
        , Lesson "Graham Hutton (University of Nottingham)" "First steps" "https://www.youtube.com/watch?v=7hM4LrJVxDk" 40
        , Lesson "Graham Hutton (University of Nottingham)" "Types and classes" "https://www.youtube.com/watch?v=6w38pf__nZk" 48
        , Lesson "Graham Hutton (University of Nottingham)" "Defining functions" "https://www.youtube.com/watch?v=xBeI-TftpF8" 43
        , Lesson "Graham Hutton (University of Nottingham)" "List comprehensions" "https://www.youtube.com/watch?v=oq7-RPLp3sI" 40
        , Lesson "Graham Hutton (University of Nottingham)" "Recursive functions" "https://www.youtube.com/watch?v=RB2Ca7uqsUg" 35
        , Lesson "Graham Hutton (University of Nottingham)" "Exercises on recursion" "https://www.youtube.com/watch?v=NpsUylZCVSA" 35
        , Lesson "Graham Hutton (University of Nottingham)" "Higher-order functions" "https://www.youtube.com/watch?v=4cqtYzG1Tfw" 48
        , Lesson "Graham Hutton (University of Nottingham)" "How to think recursively" "https://www.youtube.com/watch?v=14corMR2sQ4" 38
        , Lesson "Graham Hutton (University of Nottingham)" "Declaring types and classes" "https://www.youtube.com/watch?v=JDrMF0ondUU" 45
        , Lesson "Graham Hutton (University of Nottingham)" "The countdown problem" "https://www.youtube.com/watch?v=rQ0AoSV90QQ" 53
        , Lesson "Graham Hutton (University of Nottingham)" "Interactive programming" "https://www.youtube.com/watch?v=oDqHNkQK97k" 38
        , Lesson "Graham Hutton (University of Nottingham)" "Exercises on interaction" "https://www.youtube.com/watch?v=LOxP_jxI4KI" 42
        , Lesson "Graham Hutton (University of Nottingham)" "Lazy evaluation" "https://www.youtube.com/watch?v=84bwnE2KZiA" 37
        , Lesson "Graham Hutton (University of Nottingham)" "Course wrap-up" "https://www.youtube.com/watch?v=Q6g-uXi9Rko" 15
        , Lesson "Graham Hutton (University of Nottingham)" "Advanced course overview" "https://www.youtube.com/watch?v=V1FamhjNVcs" 9
        , Lesson "Graham Hutton (University of Nottingham)" "Sudoku: first steps" "https://www.youtube.com/watch?v=6jKiCHuUb44" 29
        , Lesson "Graham Hutton (University of Nottingham)" "Sudoku: initial solvers" "https://www.youtube.com/watch?v=06nd2-N2FOA" 38
        , Lesson "Graham Hutton (University of Nottingham)" "Sudoku: improving performance" "https://www.youtube.com/watch?v=bK1z1Ps0wzc" 27
        , Lesson "Graham Hutton (University of Nottingham)" "Functors" "https://www.youtube.com/watch?v=FDIwb1lVi9U" 33
        , Lesson "Graham Hutton (University of Nottingham)" "Applicative functors" "https://www.youtube.com/watch?v=8oVHISjS3wI" 32
        , Lesson "Graham Hutton (University of Nottingham)" "Monads: basic concepts" "https://www.youtube.com/watch?v=NBO6kN7JEAw" 34
        , Lesson "Graham Hutton (University of Nottingham)" "Monads: Maybe, list and state" "https://www.youtube.com/watch?v=9injd7JE6vU" 43
        , Lesson "Graham Hutton (University of Nottingham)" "Monads: state revisited" "https://www.youtube.com/watch?v=CFNaCAOcykk" 37
        , Lesson "Graham Hutton (University of Nottingham)" "Monads: generics, laws and benefits" "https://www.youtube.com/watch?v=D2dxk7NMb9g" 38
        , Lesson "Graham Hutton (University of Nottingham)" "Reasoning about programs" "https://www.youtube.com/watch?v=GfWjhVywdTs" 35
        , Lesson "Graham Hutton (University of Nottingham)" "Induction" "https://www.youtube.com/watch?v=_Vg10FD5ULk" 43
        , Lesson "Graham Hutton (University of Nottingham)" "Making append vanish: fast reverse" "https://www.youtube.com/watch?v=9yJFmoUo200" 44
        , Lesson "Graham Hutton (University of Nottingham)" "Making append vanish: fast flatten" "https://www.youtube.com/watch?v=aenrh3nS-P8" 50
        , Lesson "Graham Hutton (University of Nottingham)" "Compiler correctness" "https://www.youtube.com/watch?v=Obqxx94l6CU" 44
        ]
      )
    , ( "deep-learning"
      , [ Lesson "Andrej Karpathy" "Neural networks and backpropagation: building micrograd" "https://www.youtube.com/watch?v=VMj-3S1tku0" 146
        , Lesson "Andrej Karpathy" "Language modeling: building makemore" "https://www.youtube.com/watch?v=PaCmpygFfXo" 118
        , Lesson "Andrej Karpathy" "Makemore, part 2: MLP" "https://www.youtube.com/watch?v=TCH_1BHY58I" 76
        , Lesson "Andrej Karpathy" "Makemore, part 3: activations, gradients and BatchNorm" "https://www.youtube.com/watch?v=P6sfmUTpUmc" 116
        , Lesson "Andrej Karpathy" "Makemore, part 4: becoming a backprop ninja" "https://www.youtube.com/watch?v=q8SA3rM6ckI" 115
        , Lesson "Andrej Karpathy" "Makemore, part 5: building a WaveNet" "https://www.youtube.com/watch?v=t3YJ5hKiMQ0" 56
        , Lesson "Andrej Karpathy" "Building GPT from scratch" "https://www.youtube.com/watch?v=kCc8FmEb1nY" 116
        , Lesson "Andrej Karpathy" "Building the GPT tokenizer" "https://www.youtube.com/watch?v=zduSFxRajkE" 134
        , Lesson "Andrej Karpathy" "Reproducing GPT-2 (124M)" "https://www.youtube.com/watch?v=l8pRSuU81PU" 241
        ]
      )
    , ( "computer-graphics"
      , [ Lesson "Keenan Crane (CMU)" "Course overview" "https://www.youtube.com/watch?v=PhxV_JrXeVk" 64
        , Lesson "Keenan Crane (CMU)" "Linear algebra review" "https://www.youtube.com/watch?v=2c8XQlQApx8" 103
        , Lesson "Keenan Crane (CMU)" "Vector calculus review" "https://www.youtube.com/watch?v=O7Bec2uX3ZQ" 90
        , Lesson "Keenan Crane (CMU)" "Drawing a triangle and an intro to sampling" "https://www.youtube.com/watch?v=B0hsT2npIc0" 70
        , Lesson "Keenan Crane (CMU)" "Spatial transformations" "https://www.youtube.com/watch?v=QmFBHSJS0Gw" 79
        , Lesson "Keenan Crane (CMU)" "3D rotations and complex representations" "https://www.youtube.com/watch?v=YF5ZUlKxSgE" 61
        , Lesson "Keenan Crane (CMU)" "Perspective projection and texture mapping" "https://www.youtube.com/watch?v=_4Q4O2Kgdo4" 90
        , Lesson "Keenan Crane (CMU)" "Depth and transparency" "https://www.youtube.com/watch?v=WtYfF48Z9mA" 53
        , Lesson "Keenan Crane (CMU)" "Introduction to geometry" "https://www.youtube.com/watch?v=MakhXtIX2YM" 75
        , Lesson "Keenan Crane (CMU)" "Meshes and manifolds" "https://www.youtube.com/watch?v=HePDHsp8spU" 68
        , Lesson "Keenan Crane (CMU)" "Digital geometry processing" "https://www.youtube.com/watch?v=BwpEoZYcrwY" 79
        , Lesson "Keenan Crane (CMU)" "Geometric queries" "https://www.youtube.com/watch?v=GPPyUT9Pytw" 70
        , Lesson "Keenan Crane (CMU)" "Spatial data structures" "https://www.youtube.com/watch?v=NF7r-pC8fFc" 82
        , Lesson "Keenan Crane (CMU)" "Color" "https://www.youtube.com/watch?v=77WBg0Mprt0" 81
        , Lesson "Keenan Crane (CMU)" "Radiometry" "https://www.youtube.com/watch?v=5lGYm8L_rfo" 67
        , Lesson "Keenan Crane (CMU)" "The rendering equation" "https://www.youtube.com/watch?v=Ttxdbn7TSLI" 46
        , Lesson "Keenan Crane (CMU)" "Numerical integration" "https://www.youtube.com/watch?v=EGNZm9m382s" 57
        , Lesson "Keenan Crane (CMU)" "Monte Carlo rendering" "https://www.youtube.com/watch?v=FUZJNlRqrAc" 76
        , Lesson "Keenan Crane (CMU)" "Variance reduction" "https://www.youtube.com/watch?v=IQhLk_XaFc8" 94
        , Lesson "Keenan Crane (CMU)" "Introduction to animation" "https://www.youtube.com/watch?v=XVTw68iHef0" 68
        , Lesson "Keenan Crane (CMU)" "Dynamics and time integration" "https://www.youtube.com/watch?v=Fi9xu3z97W4" 100
        , Lesson "Keenan Crane (CMU)" "Optimization" "https://www.youtube.com/watch?v=sDAEFFoiKZ0" 96
        , Lesson "Keenan Crane (CMU)" "Physically based animation and PDEs" "https://www.youtube.com/watch?v=gqdXsw_Q_as" 71
        ]
      )
    , ( "game-development"
      , [ Lesson "Colton Ogden (Harvard)" "Pong" "https://www.youtube.com/watch?v=GfwpRU0cT10" 97
        , Lesson "Colton Ogden (Harvard)" "Flappy Bird" "https://www.youtube.com/watch?v=3IdOCxHGMIo" 125
        , Lesson "Colton Ogden (Harvard)" "Breakout" "https://www.youtube.com/watch?v=F86edI_EF3s" 112
        , Lesson "Colton Ogden (Harvard)" "Match 3" "https://www.youtube.com/watch?v=jNOjPpanOBM" 114
        , Lesson "Colton Ogden (Harvard)" "Super Mario Bros." "https://www.youtube.com/watch?v=gvONAgleKPg" 114
        , Lesson "Colton Ogden (Harvard)" "Legend of Zelda" "https://www.youtube.com/watch?v=aE25rzLO-fo" 102
        , Lesson "Colton Ogden (Harvard)" "Angry Birds" "https://www.youtube.com/watch?v=rVCjeFQrK38" 93
        , Lesson "Colton Ogden (Harvard)" "Pokemon" "https://www.youtube.com/watch?v=OUDNncXB950" 121
        , Lesson "Colton Ogden (Harvard)" "Helicopter game 3D" "https://www.youtube.com/watch?v=u--IZytbXq0" 117
        , Lesson "Colton Ogden (Harvard)" "Dreadhalls" "https://www.youtube.com/watch?v=BORUaRbwOaI" 114
        , Lesson "Colton Ogden (Harvard)" "Portal" "https://www.youtube.com/watch?v=6twjdQJ1uSU" 92
        , Lesson "Colton Ogden (Harvard)" "Portal problems" "https://www.youtube.com/watch?v=ivyseNMVt-4" 101
        ]
      )
    , ( "mobile-apps"
      , [ Lesson "Paul Hegarty (Stanford)" "Intro to Xcode and SwiftUI" "https://www.youtube.com/watch?v=kCjDulwChRQ" 70
        , Lesson "Paul Hegarty (Stanford)" "Code Breaker app" "https://www.youtube.com/watch?v=63UHypFKRRM" 67
        , Lesson "Paul Hegarty (Stanford)" "Model and UI, and the Swift type system" "https://www.youtube.com/watch?v=B42CuI0RO7Y" 69
        , Lesson "Paul Hegarty (Stanford)" "Code Breaker's model" "https://www.youtube.com/watch?v=IvOF3Bmk-94" 71
        , Lesson "Paul Hegarty (Stanford)" "Layout and data flow" "https://www.youtube.com/watch?v=u6cgk1W6EXE" 67
        , Lesson "Paul Hegarty (Stanford)" "Demonstrating data flow" "https://www.youtube.com/watch?v=tvVj6MSBhBA" 75
        , Lesson "Paul Hegarty (Stanford)" "Animation" "https://www.youtube.com/watch?v=RYemrq0e7KM" 67
        , Lesson "Paul Hegarty (Stanford)" "Animation demonstration" "https://www.youtube.com/watch?v=OZK7_p1G8Pw" 71
        , Lesson "Paul Hegarty (Stanford)" "Protocols" "https://www.youtube.com/watch?v=o3D3rqh-IVA" 74
        , Lesson "Paul Hegarty (Stanford)" "Building complex UIs" "https://www.youtube.com/watch?v=NnJ91M9PRYo" 71
        , Lesson "Paul Hegarty (Stanford)" "iPad and Mac" "https://www.youtube.com/watch?v=PXcl5cjVNT0" 61
        , Lesson "Paul Hegarty (Stanford)" "Even more complex UIs" "https://www.youtube.com/watch?v=gNok5P7HLCw" 75
        , Lesson "Paul Hegarty (Stanford)" "SwiftData" "https://www.youtube.com/watch?v=k9wjAdgUY0A" 71
        , Lesson "Paul Hegarty (Stanford)" "SwiftData demonstration" "https://www.youtube.com/watch?v=1PDZl0LPryw" 69
        , Lesson "Paul Hegarty (Stanford)" "Multithreading" "https://www.youtube.com/watch?v=F0nefFT2Uik" 71
        , Lesson "Paul Hegarty (Stanford)" "Shapes, gestures and persistence" "https://www.youtube.com/watch?v=skECWIKpBVY" 93
        ]
      )
    ]
