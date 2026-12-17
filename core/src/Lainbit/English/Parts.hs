{- FOURMOLU_DISABLE -}
module Lainbit.English.Parts
  ( partsOf
  ) where

import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map

import Lainbit.Parts (Part (..))
import Lainbit.Roadmap (Slug)

partsOf :: Slug -> [Part]
partsOf slug = Map.findWithDefault [] slug parts

parts :: Map Slug [Part]
parts =
  Map.fromList
    [ ( "intro-programming"
      , [ Part "Programming basics" ["Strings and branching", "Loops", "Binary numbers"] ["https://www.youtube.com/watch?v=xAcTmDO6NTI", "https://www.youtube.com/watch?v=UdEX0E9lIQM", "https://www.youtube.com/watch?v=lzYrMcI92kw", "https://www.youtube.com/watch?v=fWNZAw5Bmco"]
        , Part "Numerical thinking" ["Floating point", "Approximation", "Bisection search"] ["https://www.youtube.com/watch?v=OF2sr5e7PrY", "https://www.youtube.com/watch?v=PJ_5VNvJGtA"]
        , Part "Functions and abstraction" ["Decomposition", "Functions as objects", "Tuples and lists"] ["https://www.youtube.com/watch?v=Qf6OVR8MLnU", "https://www.youtube.com/watch?v=0fEJFRKJN4U", "https://www.youtube.com/watch?v=h5abkZ_Ch6c"]
        , Part "Lists, testing and errors" ["Mutability", "Aliasing", "Testing and debugging", "Exceptions"] ["https://www.youtube.com/watch?v=Z4bm7xzYpKM", "https://www.youtube.com/watch?v=hpsp-LQurco", "https://www.youtube.com/watch?v=AZBxs3OvFrY", "https://www.youtube.com/watch?v=qT3_7FMuv-U"]
        , Part "Dictionaries and recursion" ["Dictionaries", "Recursion"] ["https://www.youtube.com/watch?v=lTgLOuaQsvk", "https://www.youtube.com/watch?v=Bbyp4VRbmyY", "https://www.youtube.com/watch?v=2XxGplWqXVQ"]
        , Part "Object-oriented programming" ["Classes", "Methods", "Inheritance"] ["https://www.youtube.com/watch?v=tsMrUdynbQQ", "https://www.youtube.com/watch?v=gLnCmUkgUQk", "https://www.youtube.com/watch?v=rgM7Z9BNm1s", "https://www.youtube.com/watch?v=-wyc5FwzkcM"]
        , Part "Efficiency" ["Counting operations", "Big O notation", "Sorting"] ["https://www.youtube.com/watch?v=lvp4NfED6K4", "https://www.youtube.com/watch?v=RJhoT5PEf_0", "https://www.youtube.com/watch?v=loX34ct0hxs", "https://www.youtube.com/watch?v=R8Rw9mIa7JQ"]
        , Part "Plotting and wrap-up" ["Plotting", "Hashing", "Simulations"] ["https://www.youtube.com/watch?v=Jov7G7IpuLo", "https://www.youtube.com/watch?v=4H0GXzQ41t0"]
        ]
      )
    , ( "developer-tools"
      , [ Part "The shell" ["Shell basics", "Scripting", "Finding files"] ["https://www.youtube.com/watch?v=Z56Jmr9Z34Q", "https://www.youtube.com/watch?v=kgII-YWo3Zw"]
        , Part "Editing and data" ["Vim", "Regular expressions", "Pipelines"] ["https://www.youtube.com/watch?v=a6Q8Na575qc", "https://www.youtube.com/watch?v=sz_dsktIjt4"]
        , Part "Environment and version control" ["Job control", "Dotfiles", "Git"] ["https://www.youtube.com/watch?v=e8BO_dYxk5c", "https://www.youtube.com/watch?v=2sjqTHE0zok"]
        , Part "Debugging and builds" ["Debuggers", "Profiling", "Build systems"] ["https://www.youtube.com/watch?v=l812pUnKxME", "https://www.youtube.com/watch?v=_Ms1Z4xfqv4"]
        , Part "Security and beyond" ["Hashing and encryption", "Keys and passwords", "Useful extras"] ["https://www.youtube.com/watch?v=tjwobAmnKTo", "https://www.youtube.com/watch?v=JZDt-PRq0uo", "https://www.youtube.com/watch?v=Wz50FvGG6xU"]
        ]
      )
    , ( "calculus"
      , [ Part "Derivatives" ["Limits", "Differentiation rules", "Exponentials and logarithms"] ["https://www.youtube.com/watch?v=7K1sB05pE0A", "https://www.youtube.com/watch?v=ryLdyDrBfvI", "https://www.youtube.com/watch?v=kCPVBl953eY", "https://www.youtube.com/watch?v=4sTKcvYMNxk", "https://www.youtube.com/watch?v=5q_3FDOkVRQ", "https://www.youtube.com/watch?v=9v25gg2qJYE", "https://www.youtube.com/watch?v=eHJuAByQf5A"]
        , Part "Applications of derivatives" ["Approximations", "Curve sketching", "Optimization", "Mean value theorem"] ["https://www.youtube.com/watch?v=BSAA0akmPEU", "https://www.youtube.com/watch?v=eRCN3daFCmU", "https://www.youtube.com/watch?v=twzGBqPeW0M", "https://www.youtube.com/watch?v=YN7k_bXXggY", "https://www.youtube.com/watch?v=sRIDVAcoG5A", "https://www.youtube.com/watch?v=4Q37iOyBq44"]
        , Part "Integrals" ["Antiderivatives", "Differential equations", "Fundamental theorem"] ["https://www.youtube.com/watch?v=-MI0b4h3rS0", "https://www.youtube.com/watch?v=60VGKnYBpbg", "https://www.youtube.com/watch?v=hjZhPczMkL4", "https://www.youtube.com/watch?v=1RLctDS2hUQ", "https://www.youtube.com/watch?v=Pd2xP5zDsRw"]
        , Part "Applications of integration" ["Volumes", "Work", "Numerical integration"] ["https://www.youtube.com/watch?v=_JXPe2J069c", "https://www.youtube.com/watch?v=ShGBRUx2ub8", "https://www.youtube.com/watch?v=R9a_NHXrBcg", "https://www.youtube.com/watch?v=jBkXbAgMj6s", "https://www.youtube.com/watch?v=zUEuKrxgHws"]
        , Part "Techniques of integration" ["Trigonometric integrals", "Partial fractions", "Integration by parts"] ["https://www.youtube.com/watch?v=Bv9kVDcj7yo", "https://www.youtube.com/watch?v=CXKoCMVqM9s", "https://www.youtube.com/watch?v=HgEqXhsIq_g", "https://www.youtube.com/watch?v=aeXp1zC6Hls"]
        , Part "Parametric and polar curves" ["Arc length", "Polar area"] ["https://www.youtube.com/watch?v=TpWQlKHPyJ4", "https://www.youtube.com/watch?v=XRkgBWbWvg4", "https://www.youtube.com/watch?v=BGE3wb7H2PA"]
        , Part "Limits and series" ["L'Hospital's rule", "Improper integrals", "Taylor series"] ["https://www.youtube.com/watch?v=PNTnmH6jsRI", "https://www.youtube.com/watch?v=KhwQKE_tld0", "https://www.youtube.com/watch?v=MK_0QHbUnIA", "https://www.youtube.com/watch?v=wOHrNt9ScYs", "https://www.youtube.com/watch?v=--lPz7VFnKI"]
        ]
      )
    , ( "how-computers-work"
      , [ Part "The clock" ["555 timer", "Clock logic"] ["https://www.youtube.com/watch?v=HyznrdDSSGM", "https://www.youtube.com/watch?v=kRlSFm519Bo", "https://www.youtube.com/watch?v=81BgFhm2vz8", "https://www.youtube.com/watch?v=WCwJNnx36Rk", "https://www.youtube.com/watch?v=SmQ5K7UQPMM"]
        , Part "Latches and registers" ["Latches and flip-flops", "Bus architecture", "Tri-state logic", "Registers"] ["https://www.youtube.com/watch?v=KM0DdEaY5sY", "https://www.youtube.com/watch?v=peCh_859q7Q", "https://www.youtube.com/watch?v=YW-_GkUguMM", "https://www.youtube.com/watch?v=QzWW-CBugZo", "https://www.youtube.com/watch?v=faAjse109Q8", "https://www.youtube.com/watch?v=-arYx_oVIj8", "https://www.youtube.com/watch?v=CiMaWbz_6E8", "https://www.youtube.com/watch?v=9WE3Obdjtv0"]
        , Part "Arithmetic" ["Two's complement", "ALU design"] ["https://www.youtube.com/watch?v=4qH4unVtJkE", "https://www.youtube.com/watch?v=mOVOS9AjgFs", "https://www.youtube.com/watch?v=S-3fXU3FZQc", "https://www.youtube.com/watch?v=U7Q8-2YZTUU", "https://www.youtube.com/watch?v=4nCMDvnR2Fg"]
        , Part "Memory" ["RAM", "Addressing"] ["https://www.youtube.com/watch?v=FnxPIZR1ybs", "https://www.youtube.com/watch?v=uYXwCBo40iA", "https://www.youtube.com/watch?v=KNve2LCcSRc", "https://www.youtube.com/watch?v=5rl1tEFXKt0", "https://www.youtube.com/watch?v=Vw3uDOUJRGw"]
        , Part "Counting and output" ["JK flip-flops", "Program counter", "EEPROMs", "Displays"] ["https://www.youtube.com/watch?v=F1OC5e7Tn_o", "https://www.youtube.com/watch?v=st3mUEub99E", "https://www.youtube.com/watch?v=rXHSB5w7CyE", "https://www.youtube.com/watch?v=exGEmA67dNc", "https://www.youtube.com/watch?v=g_1HyxBzjl0", "https://www.youtube.com/watch?v=tNwU7pK_3tk", "https://www.youtube.com/watch?v=7zffjsXqATg", "https://www.youtube.com/watch?v=BA12Z7gQ4P0", "https://www.youtube.com/watch?v=K88pgWhEb1M", "https://www.youtube.com/watch?v=dLh1n2dErzE", "https://www.youtube.com/watch?v=-6JAgFWCL9w"]
        , Part "Control logic" ["Control signals", "Microcode", "Flags", "Conditional jumps"] ["https://www.youtube.com/watch?v=AwUirxi9eBg", "https://www.youtube.com/watch?v=dXdoim96v5A", "https://www.youtube.com/watch?v=X7rCxs1ppyY", "https://www.youtube.com/watch?v=dHWFpkGsxOs", "https://www.youtube.com/watch?v=HtFro0UKqkk", "https://www.youtube.com/watch?v=JUVt_KYAp-I", "https://www.youtube.com/watch?v=FCscQGBIL-Y", "https://www.youtube.com/watch?v=AqNDk_UJW4k", "https://www.youtube.com/watch?v=ObnosznZvHY", "https://www.youtube.com/watch?v=Zg1NdPKoosU"]
        ]
      )
    , ( "program-design"
      , [ Part "Procedures and processes" ["Lisp basics", "Substitution model", "Higher-order procedures"] ["https://www.youtube.com/watch?v=-J_xL4IGhJA", "https://www.youtube.com/watch?v=V_7mmwpgJHU", "https://www.youtube.com/watch?v=eJeMOEiHv8c"]
        , Part "Data abstraction" ["Compound data", "Symbolic data", "Generic operators"] ["https://www.youtube.com/watch?v=DrFkf-T-6Co", "https://www.youtube.com/watch?v=PEwZL3H2oKg", "https://www.youtube.com/watch?v=bV87UzKMRtE", "https://www.youtube.com/watch?v=_fXQ1SwKjDg", "https://www.youtube.com/watch?v=OscT4N2qq7o"]
        , Part "State and streams" ["Assignment", "Objects", "Streams"] ["https://www.youtube.com/watch?v=dO1aqPBJCPg", "https://www.youtube.com/watch?v=yedzRWhi-9E", "https://www.youtube.com/watch?v=JkGKLILLy0I", "https://www.youtube.com/watch?v=qp05AtXbOP0"]
        , Part "Evaluators" ["Metacircular evaluator", "Logic programming"] ["https://www.youtube.com/watch?v=aAlR3cezPJg", "https://www.youtube.com/watch?v=QVEOq5k6Xi0", "https://www.youtube.com/watch?v=rCqMiPk1BJE", "https://www.youtube.com/watch?v=GReBwkGFZcs"]
        , Part "Machines" ["Register machines", "Compilation", "Garbage collection"] ["https://www.youtube.com/watch?v=cIc8ZBMcqAc", "https://www.youtube.com/watch?v=Z8-qWEEwTCk", "https://www.youtube.com/watch?v=TqO6V3qR9Ws", "https://www.youtube.com/watch?v=AbK4bZhUk48"]
        ]
      )
    , ( "discrete-math"
      , [ Part "Proofs" ["Proof techniques", "Induction"] ["https://www.youtube.com/watch?v=L3LMbpZIKhQ", "https://www.youtube.com/watch?v=z8HKWUWS-lA", "https://www.youtube.com/watch?v=NuGDkmwEObM"]
        , Part "Number theory" ["Modular arithmetic", "RSA"] ["https://www.youtube.com/watch?v=NuY7szYSXSw", "https://www.youtube.com/watch?v=XX7ePR21Ook"]
        , Part "Graphs" ["Coloring", "Matching", "Spanning trees", "Partial orders"] ["https://www.youtube.com/watch?v=h9wxtqoa1jY", "https://www.youtube.com/watch?v=5RSMLgy06Ew", "https://www.youtube.com/watch?v=GJpt_3ie4WU", "https://www.youtube.com/watch?v=bTyxpoi2dmM", "https://www.youtube.com/watch?v=DOIp5D7VMS4", "https://www.youtube.com/watch?v=1nScXLQAQ9A"]
        , Part "Sums and recurrences" ["Sums", "Asymptotics", "Recurrences"] ["https://www.youtube.com/watch?v=fAeShezAGLE", "https://www.youtube.com/watch?v=X9eErxRjQEI", "https://www.youtube.com/watch?v=Kqf0uO0oV6s", "https://www.youtube.com/watch?v=TWBB-JlmYUc"]
        , Part "Counting" ["Counting rules", "Pigeonhole principle"] ["https://www.youtube.com/watch?v=pNt5Ll6hGqo", "https://www.youtube.com/watch?v=09yIb3VHhMI"]
        , Part "Probability" ["Conditional probability", "Random variables", "Expectation", "Random walks"] ["https://www.youtube.com/watch?v=SmFwFdESMHI", "https://www.youtube.com/watch?v=E6FbvM-FGZ8", "https://www.youtube.com/watch?v=l1BCv3qqW4A", "https://www.youtube.com/watch?v=MOfhhFaQdjw", "https://www.youtube.com/watch?v=gGlMSe7uEkA", "https://www.youtube.com/watch?v=oI9fMUqgfxY", "https://www.youtube.com/watch?v=q4mwO2qS2z4", "https://www.youtube.com/watch?v=56iFMY8QW2k"]
        ]
      )
    , ( "web-programming"
      , [ Part "Pages and version control" ["Git", "HTML", "CSS"] ["https://www.youtube.com/watch?v=1u2qu-EmIRc", "https://www.youtube.com/watch?v=XQs5KcUj-Do"]
        , Part "Server-side Python" ["Flask", "SQL", "ORMs", "APIs"] ["https://www.youtube.com/watch?v=j5wysXqaIV8", "https://www.youtube.com/watch?v=Eda-NmcE5mQ", "https://www.youtube.com/watch?v=24Kf3v7kZyE"]
        , Part "The browser" ["JavaScript", "Single-page apps"] ["https://www.youtube.com/watch?v=xMs4ER1rcLg", "https://www.youtube.com/watch?v=ZRV7JCXAFTs"]
        , Part "Django and testing" ["Django", "Testing", "Continuous integration"] ["https://www.youtube.com/watch?v=ZjAMRnCu-84", "https://www.youtube.com/watch?v=alMRNeRJKUE", "https://www.youtube.com/watch?v=2A7nVdAoqqk"]
        , Part "Production" ["Scalability", "Security"] ["https://www.youtube.com/watch?v=QkEBn8lEERU", "https://www.youtube.com/watch?v=9dLTFp-1w_A"]
        ]
      )
    , ( "data-structures"
      , [ Part "Java and lists" ["Java classes", "Testing", "Linked lists", "Resizing arrays"] ["https://www.youtube.com/watch?v=x5ZT_oSxXUw", "https://www.youtube.com/watch?v=3XGB1dsg62E", "https://www.youtube.com/watch?v=ZumKK42NHbc", "https://www.youtube.com/watch?v=ZXDTUagGPRY", "https://www.youtube.com/watch?v=4Buta_Cw9fY", "https://www.youtube.com/watch?v=lSgta6_emBc", "https://www.youtube.com/watch?v=OghHfO5snmQ"]
        , Part "Inheritance and interfaces" ["Interfaces", "Iterators", "Comparators"] ["https://www.youtube.com/watch?v=KNxSuvW_OCA", "https://www.youtube.com/watch?v=pQe6kHPRL0U", "https://www.youtube.com/watch?v=GBHnvXfNfU0"]
        , Part "Asymptotics and disjoint sets" ["Big O and Theta", "Amortized cost", "Union-find"] ["https://www.youtube.com/watch?v=81w_vPohulg", "https://www.youtube.com/watch?v=PFAdowX3K6s", "https://www.youtube.com/watch?v=o5dQz4ylVP4", "https://www.youtube.com/watch?v=VSPMkSMQUqQ"]
        , Part "Search trees and heaps" ["Binary search trees", "Balanced trees", "Priority queues"] ["https://www.youtube.com/watch?v=a-a1Jer5oJw", "https://www.youtube.com/watch?v=z1q1imA6coI", "https://www.youtube.com/watch?v=KdhsP3ReBLI", "https://www.youtube.com/watch?v=O88fDtgdWSs"]
        , Part "Graphs" ["Traversals", "Shortest paths", "Minimum spanning trees"] ["https://www.youtube.com/watch?v=tSKAavhugls", "https://www.youtube.com/watch?v=w3VRoZ6fmBg", "https://www.youtube.com/watch?v=A6VcwvmBENM", "https://www.youtube.com/watch?v=1IG_ny5CORQ", "https://www.youtube.com/watch?v=Hwbg6-R37ac"]
        , Part "Hashing, tries and design" ["Hash tables", "Tries", "Software design"] ["https://www.youtube.com/watch?v=CbzDbGwrQRQ", "https://www.youtube.com/watch?v=KjbQH6myVmw", "https://www.youtube.com/watch?v=peqlzvOSf_Q", "https://www.youtube.com/watch?v=76M2z87CxXY", "https://www.youtube.com/watch?v=BRsuHSQ800U"]
        , Part "Sorting" ["Comparison sorts", "Quicksort", "Radix sorts", "Lower bounds"] ["https://www.youtube.com/watch?v=lzag844x4mc", "https://www.youtube.com/watch?v=ON1mvnN8V5Y", "https://www.youtube.com/watch?v=8EydCt2HCHg", "https://www.youtube.com/watch?v=h4Gq078qXRM", "https://www.youtube.com/watch?v=ytNQpHoE_8s"]
        , Part "Beyond the course" ["Compression", "Computing and society"] ["https://www.youtube.com/watch?v=xZ1s02wVFGA", "https://www.youtube.com/watch?v=FMgG5u3-wlo", "https://www.youtube.com/watch?v=y1yWwn1HNpM", "https://www.youtube.com/watch?v=VUL93byf1FI"]
        ]
      )
    , ( "linear-algebra"
      , [ Part "Elimination and matrices" ["Row picture and column picture", "Elimination", "Inverses", "LU factorization"] ["https://www.youtube.com/watch?v=J7DzL2_Na80", "https://www.youtube.com/watch?v=QVKj3LADCnA", "https://www.youtube.com/watch?v=FX4C-JpTFgY", "https://www.youtube.com/watch?v=MsIvs_6vC38"]
        , Part "Vector spaces" ["Column space and nullspace", "Rank", "Basis and dimension", "Four subspaces"] ["https://www.youtube.com/watch?v=JibVXBElKL0", "https://www.youtube.com/watch?v=8o5Cmfpeo6g", "https://www.youtube.com/watch?v=VqP2tREMvt0", "https://www.youtube.com/watch?v=9Q1q7s1jTzU", "https://www.youtube.com/watch?v=yjBerM5jWsc", "https://www.youtube.com/watch?v=nHlE7EgJFds", "https://www.youtube.com/watch?v=2IdtqGM6KWU", "https://www.youtube.com/watch?v=6-wh6yvk6uc"]
        , Part "Orthogonality" ["Projections", "Least squares", "Gram-Schmidt"] ["https://www.youtube.com/watch?v=YzZUIYRCE38", "https://www.youtube.com/watch?v=Y_Ac6KiQ1t0", "https://www.youtube.com/watch?v=osh80YCg_GM", "https://www.youtube.com/watch?v=0MtwqhIwdrI"]
        , Part "Determinants" ["Determinant properties", "Cofactors", "Cramer's rule"] ["https://www.youtube.com/watch?v=srxexLishgY", "https://www.youtube.com/watch?v=23LLB9mNJvc", "https://www.youtube.com/watch?v=QNpj-gOXW9M"]
        , Part "Eigenvalues" ["Eigenvectors", "Diagonalization", "Markov matrices"] ["https://www.youtube.com/watch?v=cdZnhQjJu4I", "https://www.youtube.com/watch?v=13r9QY6cmjc", "https://www.youtube.com/watch?v=IZqwi0wJovM", "https://www.youtube.com/watch?v=lGGDIGizcQ0"]
        , Part "Symmetric matrices and the SVD" ["Positive definite matrices", "Jordan form", "Singular value decomposition"] ["https://www.youtube.com/watch?v=UCc9q_cAhho", "https://www.youtube.com/watch?v=M0Sa8fLOajA", "https://www.youtube.com/watch?v=vF7eyJ2g3kU", "https://www.youtube.com/watch?v=TSdXJw83kyA", "https://www.youtube.com/watch?v=TX_vooSnhm8"]
        , Part "Linear transformations" ["Change of basis", "Pseudoinverse"] ["https://www.youtube.com/watch?v=Ts3o2I8_Mxc", "https://www.youtube.com/watch?v=0h43aV4aH7I", "https://www.youtube.com/watch?v=Go2aLo7ZOlU"]
        ]
      )
    , ( "computer-architecture"
      , [ Part "Digital logic" ["Combinational logic", "Sequential logic", "Hardware description languages", "Timing"] ["https://www.youtube.com/watch?v=VcKjvwD930o", "https://www.youtube.com/watch?v=pRLFHaG6hK8", "https://www.youtube.com/watch?v=M-8KpveWi5M", "https://www.youtube.com/watch?v=ZOOiSTLxrpY", "https://www.youtube.com/watch?v=AFK2nL8aaZk", "https://www.youtube.com/watch?v=EZ6DFDuSBrM", "https://www.youtube.com/watch?v=qGO5w9KZiHQ"]
        , Part "Instruction sets" ["Von Neumann model", "ISA design", "Assembly programming"] ["https://www.youtube.com/watch?v=QXhTd5LP8pM", "https://www.youtube.com/watch?v=l5ckuOkVtBY", "https://www.youtube.com/watch?v=0RcenL_XpPs", "https://www.youtube.com/watch?v=oYaxD1j6MOU"]
        , Part "Microarchitecture and pipelining" ["Single-cycle design", "Multi-cycle design", "Pipelining", "Hazards"] ["https://www.youtube.com/watch?v=SX2xMDV2lAA", "https://www.youtube.com/watch?v=49zRKmEXAcE", "https://www.youtube.com/watch?v=jBcFKHG1hBU", "https://www.youtube.com/watch?v=523JOL6jck0"]
        , Part "Out-of-order execution" ["Precise exceptions", "Register renaming", "Branch prediction"] ["https://www.youtube.com/watch?v=nkWVrZqW584", "https://www.youtube.com/watch?v=AhtIrJNSQws", "https://www.youtube.com/watch?v=UZAjQXUwzT4", "https://www.youtube.com/watch?v=PWGKttldt_M", "https://www.youtube.com/watch?v=g9H_79ITdbM"]
        , Part "Parallel architectures" ["VLIW", "SIMD and vector processors", "GPUs"] ["https://www.youtube.com/watch?v=Ayo8uVPvjyw", "https://www.youtube.com/watch?v=gkMaO3yJMz0", "https://www.youtube.com/watch?v=6gh7tWf3xgM", "https://www.youtube.com/watch?v=UFD8K-lprbQ"]
        , Part "Memory hierarchy" ["DRAM organization", "Caches", "Prefetching"] ["https://www.youtube.com/watch?v=CDOOxhRBMIY", "https://www.youtube.com/watch?v=1zXDoDDkICQ", "https://www.youtube.com/watch?v=b7y3rN-NX5E", "https://www.youtube.com/watch?v=cLTCEOrB428"]
        , Part "Virtual memory" ["Address translation", "Future architectures"] ["https://www.youtube.com/watch?v=NoujNpqvPmk", "https://www.youtube.com/watch?v=UaS0oqgWiIk", "https://www.youtube.com/watch?v=XqAiRrZiEdY"]
        ]
      )
    , ( "algorithms"
      , [ Part "Foundations" ["Models of computation", "Asymptotic analysis", "Dynamic arrays"] ["https://www.youtube.com/watch?v=ZA-tUyM_y7s", "https://www.youtube.com/watch?v=CHhwJjR0mZA"]
        , Part "Sorting and hashing" ["Comparison sorting", "Hash tables", "Counting and radix sort"] ["https://www.youtube.com/watch?v=oS9aPzUNG-s", "https://www.youtube.com/watch?v=Nu8YGneFCWE", "https://www.youtube.com/watch?v=yndgIDO0zQQ"]
        , Part "Trees and heaps" ["Binary trees", "AVL balancing", "Binary heaps"] ["https://www.youtube.com/watch?v=76dhtgZt38A", "https://www.youtube.com/watch?v=U1JYwHcFfso", "https://www.youtube.com/watch?v=Xnpo1atN-Iw"]
        , Part "Graphs" ["Breadth-first search", "Depth-first search", "Shortest paths"] ["https://www.youtube.com/watch?v=oFVYVzlvk9c", "https://www.youtube.com/watch?v=IBfWDYSffUU", "https://www.youtube.com/watch?v=5cF5Bgv59Sc", "https://www.youtube.com/watch?v=f9cVS_URPc0", "https://www.youtube.com/watch?v=NSHizBK9JD8", "https://www.youtube.com/watch?v=EmSmaW-ud6A"]
        , Part "Dynamic programming" ["SRTBOT framework", "Subproblem design", "Pseudopolynomial time"] ["https://www.youtube.com/watch?v=r4-cftqTcdI", "https://www.youtube.com/watch?v=KLBCUx1is2c", "https://www.youtube.com/watch?v=TDo3r5M1LNo", "https://www.youtube.com/watch?v=i9OAOk0CUQE"]
        , Part "Complexity and beyond" ["P and NP", "Reductions"] ["https://www.youtube.com/watch?v=JbafQJx1CIA", "https://www.youtube.com/watch?v=4nXw-f6NJ9s"]
        ]
      )
    , ( "probability"
      , [ Part "Counting and probability" ["Counting", "Story proofs", "Axioms of probability"] ["https://www.youtube.com/watch?v=KbB0FjPg0mw", "https://www.youtube.com/watch?v=FJd_1H3rZGg", "https://www.youtube.com/watch?v=LZ5Wergp_PA"]
        , Part "Conditional probability" ["Bayes rule", "Law of total probability", "Independence"] ["https://www.youtube.com/watch?v=P7NE4WF8j-Q", "https://www.youtube.com/watch?v=JzDvVgNDxo8", "https://www.youtube.com/watch?v=fDcjhAKuhqQ", "https://www.youtube.com/watch?v=PNrqCdslGi4"]
        , Part "Random variables and expectation" ["Distributions", "Linearity of expectation", "Indicators", "Poisson"] ["https://www.youtube.com/watch?v=k2BB0p8byGA", "https://www.youtube.com/watch?v=LX2q356N2rU", "https://www.youtube.com/watch?v=P1fSFvhPf7Q", "https://www.youtube.com/watch?v=TD1N4hxqMzY"]
        , Part "Continuous distributions" ["Uniform", "Normal", "LOTUS", "Exponential"] ["https://www.youtube.com/watch?v=Tci---bVs60", "https://www.youtube.com/watch?v=72QjzHnYvL0", "https://www.youtube.com/watch?v=9vp1Ll2NpRw", "https://www.youtube.com/watch?v=bM6nFDjvEns"]
        , Part "Joint distributions" ["Moment generating functions", "Joint and marginal distributions", "Covariance"] ["https://www.youtube.com/watch?v=N8O6zd6vTZ8", "https://www.youtube.com/watch?v=tVDdx6xUOcs", "https://www.youtube.com/watch?v=J70dP_AECzQ", "https://www.youtube.com/watch?v=xiVWNkQUqKk", "https://www.youtube.com/watch?v=IujCYxtpszU"]
        , Part "Transformations and named distributions" ["Convolutions", "Beta and Gamma", "Poisson process"] ["https://www.youtube.com/watch?v=yXwPUAIvFyg", "https://www.youtube.com/watch?v=UZjlBQbV1KU", "https://www.youtube.com/watch?v=Qjeswpm0cWY", "https://www.youtube.com/watch?v=2LR5JYbhyjg"]
        , Part "Conditional expectation and limit theorems" ["Conditional expectation", "Inequalities", "Central limit theorem"] ["https://www.youtube.com/watch?v=PgawcWisb0I", "https://www.youtube.com/watch?v=gjBvCiRt8QA", "https://www.youtube.com/watch?v=UtXK_EQ3Pow", "https://www.youtube.com/watch?v=OprNqnHsVIA", "https://www.youtube.com/watch?v=MF-XSJOsGqw"]
        , Part "Markov chains" ["Transition matrices", "Stationary distributions"] ["https://www.youtube.com/watch?v=8AJPs3gvNlY", "https://www.youtube.com/watch?v=aBGOyZv2pZE", "https://www.youtube.com/watch?v=Q-pCzTpwPBU", "https://www.youtube.com/watch?v=ChS3K2O-h7o"]
        ]
      )
    , ( "computer-systems"
      , [ Part "Data representation" ["Integers", "Two's complement", "Floating point"] ["https://www.youtube.com/watch?v=4CpHpFu_KYM", "https://www.youtube.com/watch?v=SIHjTvIM1EQ", "https://www.youtube.com/watch?v=hs3wRnQUh0o", "https://www.youtube.com/watch?v=E8_ymtFfZvA"]
        , Part "Machine-level programming" ["x86-64 assembly", "Procedures and the stack", "Buffer overflows"] ["https://www.youtube.com/watch?v=-UbRr4gDnyE", "https://www.youtube.com/watch?v=Q9DHaqlS3ZM", "https://www.youtube.com/watch?v=lthX7JQjlgI", "https://www.youtube.com/watch?v=hZHmIW6ru3I", "https://www.youtube.com/watch?v=8vcm7kpTDow"]
        , Part "Performance and the memory hierarchy" ["Program optimization", "Locality", "Caches"] ["https://www.youtube.com/watch?v=rH91tGltTiw", "https://www.youtube.com/watch?v=zDJxqQ3J8r0", "https://www.youtube.com/watch?v=bdn4QuJOVSc"]
        , Part "Linking and exceptional control flow" ["Linking", "Processes", "Signals", "Unix I/O"] ["https://www.youtube.com/watch?v=ZbKImUe3mQs", "https://www.youtube.com/watch?v=H8PpoEAnB6k", "https://www.youtube.com/watch?v=rznU-XtrLhA", "https://www.youtube.com/watch?v=G4z6h_DcV4c"]
        , Part "Virtual memory and allocation" ["Address translation", "Memory mapping", "malloc and free"] ["https://www.youtube.com/watch?v=I9Qxm2zYZv8", "https://www.youtube.com/watch?v=PCOkUPC65Jk", "https://www.youtube.com/watch?v=TmykAwKQo6g", "https://www.youtube.com/watch?v=ru_2lvPNeQM"]
        , Part "Network programming" ["Sockets", "Web servers"] ["https://www.youtube.com/watch?v=LPxALdezA8Y", "https://www.youtube.com/watch?v=f-KltQKLwd0"]
        , Part "Concurrency" ["Threads", "Synchronization", "Parallelism"] ["https://www.youtube.com/watch?v=_sQZ3ouLFZ4", "https://www.youtube.com/watch?v=k2AtE2ks454", "https://www.youtube.com/watch?v=JW-letxOAgM", "https://www.youtube.com/watch?v=-uv8xsvhfp4", "https://www.youtube.com/watch?v=eeKMluYiDgI"]
        ]
      )
    , ( "databases"
      , [ Part "Relational model and SQL" ["Relational algebra", "Modern SQL"] ["https://www.youtube.com/watch?v=7NPIENPr-zk", "https://www.youtube.com/watch?v=O5gU9NQjCAs"]
        , Part "Storage" ["Pages and tuples", "Buffer pools", "Log-structured storage", "Column stores"] ["https://www.youtube.com/watch?v=PRLXdIMJhOg", "https://www.youtube.com/watch?v=8-2yv4z0VZc", "https://www.youtube.com/watch?v=2_sTdS4h-bY", "https://www.youtube.com/watch?v=yWnToWrskXE"]
        , Part "Indexes" ["Hash tables", "B+trees", "Concurrent indexes"] ["https://www.youtube.com/watch?v=nuNW8IfgPNU", "https://www.youtube.com/watch?v=u7ii_Lvm9rM", "https://www.youtube.com/watch?v=PjST2n7abAY", "https://www.youtube.com/watch?v=YgOvfXl6pss"]
        , Part "Query processing" ["Sorting and joins", "Query execution", "Query optimization"] ["https://www.youtube.com/watch?v=LzyKTpeIgts", "https://www.youtube.com/watch?v=YIdIaPopfpk", "https://www.youtube.com/watch?v=E-UUd6cB57w", "https://www.youtube.com/watch?v=Kzf1hGjtZOU", "https://www.youtube.com/watch?v=b53huOGcsZ8", "https://www.youtube.com/watch?v=azTHRpzl10o"]
        , Part "Transactions" ["ACID", "Two-phase locking", "MVCC"] ["https://www.youtube.com/watch?v=tMFAgvDViAI", "https://www.youtube.com/watch?v=drStlhNbfHI", "https://www.youtube.com/watch?v=risHwKeWbBM", "https://www.youtube.com/watch?v=tUFha9-DuSk"]
        , Part "Recovery" ["Write-ahead logging", "Crash recovery"] ["https://www.youtube.com/watch?v=CedEy54pe3g", "https://www.youtube.com/watch?v=X2jc4qalNy0"]
        , Part "Distributed databases" ["Partitioning", "Distributed transactions", "Analytical systems"] ["https://www.youtube.com/watch?v=IFLQBWY6dlE", "https://www.youtube.com/watch?v=pQh5fka3FC0", "https://www.youtube.com/watch?v=qiVUf9X6ItM"]
        ]
      )
    , ( "operating-systems"
      , [ Part "Kernel and isolation" ["Unix system calls", "Kernel organization", "Page tables", "Traps and system call entry"] ["https://www.youtube.com/watch?v=J3LCzufEYt0", "https://www.youtube.com/watch?v=bKfeeIRWrbQ", "https://www.youtube.com/watch?v=NUf1ST0Yrr0", "https://www.youtube.com/watch?v=_lsMqF9nJLo", "https://www.youtube.com/watch?v=TwdtCvKB8RE"]
        , Part "Page faults and interrupts" ["Lazy allocation", "Copy-on-write", "Interrupts and device drivers"] ["https://www.youtube.com/watch?v=B04t8Y9c8pM", "https://www.youtube.com/watch?v=o4_L-BJmQt8", "https://www.youtube.com/watch?v=OZP_Yp0gZ2k"]
        , Part "Concurrency" ["Spinlocks", "Thread switching", "Sleep and wakeup"] ["https://www.youtube.com/watch?v=dPiKBDgsicQ", "https://www.youtube.com/watch?v=x5kwu29Ejng", "https://www.youtube.com/watch?v=VdL-mP1RoZc"]
        , Part "File systems" ["Inodes and directories", "Logging", "Crash recovery"] ["https://www.youtube.com/watch?v=-PXQ7rX9LKA", "https://www.youtube.com/watch?v=zroYc7rHahQ", "https://www.youtube.com/watch?v=8NCvK6p9xd4"]
        , Part "Kernel design" ["User-level virtual memory", "Microkernels", "Virtual machines", "Kernels in high-level languages"] ["https://www.youtube.com/watch?v=XNiaUaS6vpI", "https://www.youtube.com/watch?v=LIk9hqZYov0", "https://www.youtube.com/watch?v=VvQQf2C80Zs", "https://www.youtube.com/watch?v=f-STQ3IWOWg"]
        , Part "Networking and modern topics" ["Network stack", "Meltdown", "Read-copy update"] ["https://www.youtube.com/watch?v=efyL9i4GyfY", "https://www.youtube.com/watch?v=HG6TncfI2ok", "https://www.youtube.com/watch?v=8oWIa_45Xxg"]
        ]
      )
    , ( "computer-networks"
      , [ Part "The Internet at a glance" ["Network edge and core", "Delay, loss and throughput", "Protocol layers", "Security threats"] ["https://www.youtube.com/watch?v=74sEFYBBRAY", "https://www.youtube.com/watch?v=k8NmM-hImBU", "https://www.youtube.com/watch?v=f1nUcCdQJ8Y", "https://www.youtube.com/watch?v=hm1y4LsphQQ", "https://www.youtube.com/watch?v=IZ_PnVXtMeY", "https://www.youtube.com/watch?v=yukwBqSwAkg", "https://www.youtube.com/watch?v=l4q8iuqbuiQ", "https://www.youtube.com/watch?v=xrd4hD_9fS8", "https://www.youtube.com/watch?v=-YaGGf8C1A4"]
        , Part "Application layer" ["HTTP and the Web", "DNS", "Content distribution", "Socket programming"] ["https://www.youtube.com/watch?v=abeupgK5z48", "https://www.youtube.com/watch?v=S9GEPaQ1lFs", "https://www.youtube.com/watch?v=4M39gEPWPYs", "https://www.youtube.com/watch?v=MCNtav3d_y8", "https://www.youtube.com/watch?v=D3GMrOMR2dk", "https://www.youtube.com/watch?v=6lRcMh5Yphg", "https://www.youtube.com/watch?v=ak5bbb-xHLI", "https://www.youtube.com/watch?v=_iHMMo7SDfQ"]
        , Part "Transport layer" ["UDP", "Reliable data transfer", "TCP", "Congestion control"] ["https://www.youtube.com/watch?v=lAvhH0XJLNE", "https://www.youtube.com/watch?v=CekW6ipRrGA", "https://www.youtube.com/watch?v=VjBDgcNno-Q", "https://www.youtube.com/watch?v=nyUHUtmxWg0", "https://www.youtube.com/watch?v=vxgH6r-II2Q", "https://www.youtube.com/watch?v=UYJP-6mhF6E", "https://www.youtube.com/watch?v=E4I6t0mI_is", "https://www.youtube.com/watch?v=Fm92xvIp6JY", "https://www.youtube.com/watch?v=cIHiSR4j3g4", "https://www.youtube.com/watch?v=oRUIEmpzk0Y", "https://www.youtube.com/watch?v=XPPsub35eNY"]
        , Part "Network layer: data plane" ["Router architecture", "IPv4 and IPv6", "Generalized forwarding", "Middleboxes"] ["https://www.youtube.com/watch?v=olbr3WZwrdU", "https://www.youtube.com/watch?v=NfHR94JAO-s", "https://www.youtube.com/watch?v=zfzzz9KQOog", "https://www.youtube.com/watch?v=sdIpLuIR1ZY", "https://www.youtube.com/watch?v=H9DivCEFuUg", "https://www.youtube.com/watch?v=HIPVDxTrHqI", "https://www.youtube.com/watch?v=kKZlPeyef0k"]
        , Part "Network layer: control plane" ["Link-state routing", "Distance-vector routing", "OSPF and BGP", "ICMP"] ["https://www.youtube.com/watch?v=Aeb80Q_mJp4", "https://www.youtube.com/watch?v=bdh2kfgxVuw", "https://www.youtube.com/watch?v=jJU2AVX6gpU", "https://www.youtube.com/watch?v=iUQmn3nNjaI", "https://www.youtube.com/watch?v=2rV4tJkP-CQ", "https://www.youtube.com/watch?v=EHV0Q0R--Ns"]
        , Part "Link layer" ["Error detection", "Multiple access protocols"] ["https://www.youtube.com/watch?v=lMGWJZLTulY", "https://www.youtube.com/watch?v=x-rQ3RiI7I0", "https://www.youtube.com/watch?v=X2cLpzFRMT4"]
        ]
      )
    , ( "theory-of-computation"
      , [ Part "Regular languages" ["Finite automata", "Nondeterminism", "Regular expressions", "Pumping lemma"] ["https://www.youtube.com/watch?v=9syvZr-9xwk", "https://www.youtube.com/watch?v=oNsscmUwjMU", "https://www.youtube.com/watch?v=KAySmSEGc9U"]
        , Part "Context-free languages and Turing machines" ["Pushdown automata", "Context-free grammars", "Turing machines", "Church-Turing thesis"] ["https://www.youtube.com/watch?v=m9eHViDPAJQ", "https://www.youtube.com/watch?v=IycOPFmEQk8", "https://www.youtube.com/watch?v=TTArY7ojshU"]
        , Part "Computability" ["Decidability", "Undecidability", "Reductions", "Recursion theorem"] ["https://www.youtube.com/watch?v=4MgN6uxd4i4", "https://www.youtube.com/watch?v=3PzuSPQPEU4", "https://www.youtube.com/watch?v=N28g_YBXY8Y", "https://www.youtube.com/watch?v=MGqoLm2aAgc", "https://www.youtube.com/watch?v=N-_XmLanPYg"]
        , Part "Time complexity" ["The class P", "The class NP", "NP-completeness", "Cook-Levin theorem"] ["https://www.youtube.com/watch?v=asjAc90L8rE", "https://www.youtube.com/watch?v=1VhnDdQsELo", "https://www.youtube.com/watch?v=iZPzBHGDsWI", "https://www.youtube.com/watch?v=6Az1gtDRaAU"]
        , Part "Space complexity" ["PSPACE", "Savitch's theorem", "L and NL", "Hierarchy theorems"] ["https://www.youtube.com/watch?v=cT_qwkTigv4", "https://www.youtube.com/watch?v=aVv9WXwW95w", "https://www.youtube.com/watch?v=4dFPVJrNLDs", "https://www.youtube.com/watch?v=q3xvno_KgRY", "https://www.youtube.com/watch?v=vqFRAWeEcUs"]
        , Part "Advanced topics" ["Oracles", "Probabilistic computation", "Interactive proofs"] ["https://www.youtube.com/watch?v=N32bnUliSzo", "https://www.youtube.com/watch?v=Vp_AzDGQyrA", "https://www.youtube.com/watch?v=7J1HD9rqEB4", "https://www.youtube.com/watch?v=TSI3LR5WZmo", "https://www.youtube.com/watch?v=eEXSv0jChO4"]
        ]
      )
    , ( "software-engineering"
      , [ Part "Foundations" ["Version control", "Object-oriented design", "UML", "Unit testing"] ["https://www.youtube.com/watch?v=jouBM4AH0jw", "https://www.youtube.com/watch?v=XqSanynG--g", "https://www.youtube.com/watch?v=1ZZ117N3bQg", "https://www.youtube.com/watch?v=rgJmLPI8mOg", "https://www.youtube.com/watch?v=5xCGtPEo64E"]
        , Part "Processes" ["Classic process models", "Agile methods", "Scrum"] ["https://www.youtube.com/watch?v=Iz_c5Z05oE4", "https://www.youtube.com/watch?v=cUxsQFVfN0M", "https://www.youtube.com/watch?v=v3VOgQCQ0fM", "https://www.youtube.com/watch?v=jY3wyXG3Fo4", "https://www.youtube.com/watch?v=yhGCaxIMsiI"]
        , Part "Design patterns" ["Creational patterns", "Structural patterns", "Behavioral patterns"] ["https://www.youtube.com/watch?v=28QQ2Mka-5E", "https://www.youtube.com/watch?v=fFY-aUMpEbM", "https://www.youtube.com/watch?v=wywj1OOHsvE", "https://www.youtube.com/watch?v=VPOZoJXHzrk", "https://www.youtube.com/watch?v=6XIpg8Tojz4"]
        , Part "Code quality and builds" ["Clean code", "Refactoring", "Build automation"] ["https://www.youtube.com/watch?v=H8KNIw1WsPU", "https://www.youtube.com/watch?v=THhyOpSBt70", "https://www.youtube.com/watch?v=dU_l6H-mfjc", "https://www.youtube.com/watch?v=z_ppZ5eSMRs"]
        , Part "Debugging and testing" ["Debugging techniques", "Test automation", "Continuous integration"] ["https://www.youtube.com/watch?v=WjKqTemxrso", "https://www.youtube.com/watch?v=cas54jnE0FQ", "https://www.youtube.com/watch?v=O9GVUr1HGEs", "https://www.youtube.com/watch?v=hFvT-jh11hI", "https://www.youtube.com/watch?v=QXVN3qATE1U"]
        , Part "Requirements" ["Requirements elicitation", "Specification"] ["https://www.youtube.com/watch?v=CD8SpDDn3Bo", "https://www.youtube.com/watch?v=qrW3_TAFmes"]
        ]
      )
    , ( "programming-languages"
      , [ Part "Data and memory in C" ["Data representation", "Pointers and arrays", "Generic programming in C", "Heap management"] ["https://www.youtube.com/watch?v=Ps8jOj7diA0", "https://www.youtube.com/watch?v=jTSvthW34GU", "https://www.youtube.com/watch?v=H4MQXBF6FN4", "https://www.youtube.com/watch?v=_eR4rxnM7Lc", "https://www.youtube.com/watch?v=73Z7gaAvovQ", "https://www.youtube.com/watch?v=iyLNYXcEtWE", "https://www.youtube.com/watch?v=Yr1YnOVG-4g", "https://www.youtube.com/watch?v=1nYDflSL0Mg"]
        , Part "Assembly and compilation" ["Assembly code generation", "Activation records", "Preprocessor", "Linking"] ["https://www.youtube.com/watch?v=arjo2-JQeaY", "https://www.youtube.com/watch?v=FvpxXmEG1F8", "https://www.youtube.com/watch?v=DwTXMjVkIUY", "https://www.youtube.com/watch?v=0rXjvLa2NSs", "https://www.youtube.com/watch?v=ucQI5HpiFrI", "https://www.youtube.com/watch?v=TRfbJIsDBIM"]
        , Part "Concurrency" ["Threads", "Semaphores", "Deadlock"] ["https://www.youtube.com/watch?v=omE3YYpHhLo", "https://www.youtube.com/watch?v=OGHN_zVTMMo", "https://www.youtube.com/watch?v=kF3eSQTFagQ", "https://www.youtube.com/watch?v=ynwh5O3jVRM"]
        , Part "Functional programming in Scheme" ["Recursion", "Higher-order functions", "Lambdas", "Memory model"] ["https://www.youtube.com/watch?v=_cV8NWQCxnE", "https://www.youtube.com/watch?v=onKR7ICXacQ", "https://www.youtube.com/watch?v=omzSd3En5g4", "https://www.youtube.com/watch?v=3LeCydausnk", "https://www.youtube.com/watch?v=TJkH1CSHg44"]
        , Part "Python and Haskell" ["Dynamic typing", "Objects and dictionaries", "Lazy evaluation"] ["https://www.youtube.com/watch?v=_9XAlLofYwU", "https://www.youtube.com/watch?v=V-5DCBQdErM", "https://www.youtube.com/watch?v=PrnRTwCaWz8", "https://www.youtube.com/watch?v=cXY4fSA7DnM"]
        ]
      )
    , ( "computer-security"
      , [ Part "Memory safety" ["Threat models", "Control hijacking", "Buffer overflow defenses"] ["https://www.youtube.com/watch?v=GqmQg-cszw4", "https://www.youtube.com/watch?v=r4KjHEgg9Wg", "https://www.youtube.com/watch?v=xSQxaie_h1o"]
        , Part "Isolation" ["Privilege separation", "Capabilities", "Sandboxing"] ["https://www.youtube.com/watch?v=dNl22h1kW1k", "https://www.youtube.com/watch?v=TQhmua7Z2cY", "https://www.youtube.com/watch?v=I0Psvvky-44"]
        , Part "Web security and program analysis" ["Same-origin policy", "Web application security", "Symbolic execution"] ["https://www.youtube.com/watch?v=eRJ_r8WF1Y0", "https://www.youtube.com/watch?v=WlmKwIe9z1Q", "https://www.youtube.com/watch?v=yRVZPvHYHzw", "https://www.youtube.com/watch?v=XMEFdofERLI"]
        , Part "Network security" ["Network attacks", "Protocol weaknesses", "TLS and HTTPS"] ["https://www.youtube.com/watch?v=BZTWXl9QNK8", "https://www.youtube.com/watch?v=QOtA76ga_fY", "https://www.youtube.com/watch?v=q1OF_0ICt9A"]
        , Part "Attacks in the real world" ["Embedded and medical devices", "Side channels", "Authentication"] ["https://www.youtube.com/watch?v=bA3xCpYLA34", "https://www.youtube.com/watch?v=3v5Von-oNUg", "https://www.youtube.com/watch?v=MT7X17ZRo1U"]
        , Part "Privacy and the bigger picture" ["Private browsing", "Tor", "Mobile security", "Security economics"] ["https://www.youtube.com/watch?v=YTWXAFJf8bw", "https://www.youtube.com/watch?v=OgGTJIgNewE", "https://www.youtube.com/watch?v=uT7BXusDgDM", "https://www.youtube.com/watch?v=WG5UbMrUiLU", "https://www.youtube.com/watch?v=2PO8h1pVW50", "https://www.youtube.com/watch?v=8PdnOZI7H5E"]
        ]
      )
    , ( "artificial-intelligence"
      , [ Part "Reasoning and rules" ["Goal trees", "Rule-based expert systems"] ["https://www.youtube.com/watch?v=TjZBTDzGeGg", "https://www.youtube.com/watch?v=PNKj529yY5c", "https://www.youtube.com/watch?v=leXa7EKUPFk"]
        , Part "Search" ["Uninformed and heuristic search", "A* search", "Minimax and alpha-beta"] ["https://www.youtube.com/watch?v=j1H3jAAGlEA", "https://www.youtube.com/watch?v=gGQ-vAmdAOI", "https://www.youtube.com/watch?v=STjW3eH0Cik"]
        , Part "Constraints" ["Constraint propagation", "Domain reduction", "Object recognition"] ["https://www.youtube.com/watch?v=l-tzjenXrvI", "https://www.youtube.com/watch?v=dARl_gGrS4o", "https://www.youtube.com/watch?v=gvmfbePC2pc"]
        , Part "Learning from examples" ["Nearest neighbors", "Identification trees", "Neural nets", "Genetic algorithms"] ["https://www.youtube.com/watch?v=09mb78oiPkA", "https://www.youtube.com/watch?v=SXBG3RGr_Rc", "https://www.youtube.com/watch?v=uXt8qF2Zzfo", "https://www.youtube.com/watch?v=VrMHA3yX_QI", "https://www.youtube.com/watch?v=kHyNqSnzP8Y"]
        , Part "Learning with structure and margins" ["Sparse spaces", "Near-miss learning", "Support vector machines", "Boosting"] ["https://www.youtube.com/watch?v=L73hY1pBcQI", "https://www.youtube.com/watch?v=sh3EPjhhd40", "https://www.youtube.com/watch?v=_PwhiWxHK8o", "https://www.youtube.com/watch?v=UHBmv7qCey4"]
        , Part "Representations, architectures and probability" ["Knowledge representations", "Cognitive architectures", "Probabilistic inference"] ["https://www.youtube.com/watch?v=bQI0OmJPby4", "https://www.youtube.com/watch?v=PimSbFGrwXM", "https://www.youtube.com/watch?v=A6Ud6oUCRak", "https://www.youtube.com/watch?v=EC6bf8JCpDQ", "https://www.youtube.com/watch?v=XPEJg_6Cg6o"]
        ]
      )
    , ( "machine-learning"
      , [ Part "Supervised learning foundations" ["Linear regression", "Logistic regression", "Generalized linear models", "Generative models"] ["https://www.youtube.com/watch?v=jGwO_UgTS7I", "https://www.youtube.com/watch?v=4b4MUYve_U8", "https://www.youtube.com/watch?v=het9HFqo1TQ", "https://www.youtube.com/watch?v=iZTeva0WSTQ", "https://www.youtube.com/watch?v=nt63k3bfXS0"]
        , Part "Margins, kernels and generalization" ["Support vector machines", "Kernels", "Cross-validation", "Learning theory"] ["https://www.youtube.com/watch?v=lDwow4aOrtg", "https://www.youtube.com/watch?v=8NYoQiRANpg", "https://www.youtube.com/watch?v=rjbkWSTjHzM", "https://www.youtube.com/watch?v=iVOxMcumR4A"]
        , Part "Trees and neural networks" ["Decision trees and ensembles", "Backpropagation", "Error analysis"] ["https://www.youtube.com/watch?v=wr9gUr-eWdA", "https://www.youtube.com/watch?v=MfIjxPh6Pys", "https://www.youtube.com/watch?v=zUazLXZZA2U", "https://www.youtube.com/watch?v=ORrStCArmP4"]
        , Part "Unsupervised learning" ["Expectation-maximization", "Factor analysis", "PCA and ICA"] ["https://www.youtube.com/watch?v=rVfZHWTwXSA", "https://www.youtube.com/watch?v=tw6cmL5STuY", "https://www.youtube.com/watch?v=dyb_cFywuik", "https://www.youtube.com/watch?v=YQA9lLdLig8"]
        , Part "Reinforcement learning" ["Markov decision processes", "Value and policy iteration", "Continuous state control"] ["https://www.youtube.com/watch?v=d5gaWTo6kDM", "https://www.youtube.com/watch?v=QFu5nuc-S0s", "https://www.youtube.com/watch?v=0rt2CsEQv6U", "https://www.youtube.com/watch?v=pLhPQynL0tY"]
        ]
      )
    , ( "distributed-systems"
      , [ Part "Foundations" ["RPC", "Threads in Go", "Distributed file systems"] ["https://www.youtube.com/watch?v=cQP8WApzIQQ", "https://www.youtube.com/watch?v=gA4YXUJX7t8", "https://www.youtube.com/watch?v=EpIgvowZr00"]
        , Part "Replication and consensus" ["Primary-backup replication", "Raft leader election", "Raft log replication"] ["https://www.youtube.com/watch?v=M_teob23ZzY", "https://www.youtube.com/watch?v=UzzcUS2OHqo", "https://www.youtube.com/watch?v=64Zp3tzNbpE", "https://www.youtube.com/watch?v=4r8Mz3MMivY"]
        , Part "Coordination and replicated storage" ["ZooKeeper", "Chain replication", "Cloud databases", "Cache coherence"] ["https://www.youtube.com/watch?v=pbmyrNjzdDk", "https://www.youtube.com/watch?v=IXHzbCuADt0", "https://www.youtube.com/watch?v=jJSh54J1s5o", "https://www.youtube.com/watch?v=-pKNCjUhPjQ"]
        , Part "Transactions" ["Two-phase commit", "Spanner and TrueTime", "Optimistic concurrency control"] ["https://www.youtube.com/watch?v=aDp99WDIM_4", "https://www.youtube.com/watch?v=4eW5SWBi7vs", "https://www.youtube.com/watch?v=Cw6Nj2evjSs"]
        , Part "Systems at scale" ["Spark", "Memcache at Facebook"] ["https://www.youtube.com/watch?v=mzIoSW-cInA", "https://www.youtube.com/watch?v=Myp8z0ybdzM"]
        , Part "Consistency, trust and decentralization" ["Causal consistency", "Certificate transparency", "Bitcoin", "Decentralized applications"] ["https://www.youtube.com/watch?v=fR_NB714EAI", "https://www.youtube.com/watch?v=UKdLJ7-0iFM", "https://www.youtube.com/watch?v=K_euhRou98Y", "https://www.youtube.com/watch?v=XvXK_vZ0BNw"]
        ]
      )
    , ( "compilers"
      , [ Part "Compiler overview" ["Compiler structure", "Register allocation", "Instruction scheduling"] ["https://www.youtube.com/watch?v=W9B98S2mGGE", "https://www.youtube.com/watch?v=mH0XqOZ6Yjk", "https://www.youtube.com/watch?v=1oJNDYwDNWY", "https://www.youtube.com/watch?v=iuAmJsVM9hg"]
        , Part "Scanning" ["Regular expressions", "NFA construction", "Subset construction", "Scanner implementation"] ["https://www.youtube.com/watch?v=bR5x5D2mMVg", "https://www.youtube.com/watch?v=b-MXQ4qVoFU", "https://www.youtube.com/watch?v=ptefJiuvZhk", "https://www.youtube.com/watch?v=QVFSSImRW0Y", "https://www.youtube.com/watch?v=UPwo6tNmBQY", "https://www.youtube.com/watch?v=ul8n60wLGHM", "https://www.youtube.com/watch?v=Vi_IPx4GLSw", "https://www.youtube.com/watch?v=sb2GbNZ0Fw4"]
        , Part "Parsing" ["Context-free grammars", "LL(1) parsing", "Recursive descent", "LR(1) parsing"] ["https://www.youtube.com/watch?v=a4H30Af55No", "https://www.youtube.com/watch?v=HXN2AGMRZWg", "https://www.youtube.com/watch?v=IAXJ3j2tB_Q", "https://www.youtube.com/watch?v=vrWr_5Yk1OA", "https://www.youtube.com/watch?v=GIXxByw6jYo", "https://www.youtube.com/watch?v=Twv3q5NNPtM", "https://www.youtube.com/watch?v=tER4azjgBfI", "https://www.youtube.com/watch?v=p3AV5jhbL_A", "https://www.youtube.com/watch?v=r7_5wvnIUO4", "https://www.youtube.com/watch?v=DiYxgkhRNgE"]
        , Part "Translation and code generation" ["Syntax-directed translation", "Expressions", "Control flow"] ["https://www.youtube.com/watch?v=LBLwKB4cO00", "https://www.youtube.com/watch?v=a9Ano-H7uUA", "https://www.youtube.com/watch?v=jKN_kjtb128", "https://www.youtube.com/watch?v=y_L4cC7cgag", "https://www.youtube.com/watch?v=xh_U5FaCID4"]
        , Part "Register allocation" ["Local allocation", "Graph coloring", "Spilling"] ["https://www.youtube.com/watch?v=8x057jVBCVM", "https://www.youtube.com/watch?v=Q0VTbJeJ8To", "https://www.youtube.com/watch?v=e_Mn0SI_lI8", "https://www.youtube.com/watch?v=K6YIXlM1Wj8", "https://www.youtube.com/watch?v=xs_Ef4ThDAo"]
        , Part "Scheduling and optimization" ["List scheduling", "Redundancy elimination", "Profile-guided optimization"] ["https://www.youtube.com/watch?v=0wYgorCBaxM", "https://www.youtube.com/watch?v=IezEeP2R4iA", "https://www.youtube.com/watch?v=cd1gndixx2A", "https://www.youtube.com/watch?v=WrtT3Xwbt4s", "https://www.youtube.com/watch?v=zTey9_rPYSI", "https://www.youtube.com/watch?v=himxl1YiB6c"]
        ]
      )
    , ( "numerical-methods"
      , [ Part "Floating point and MATLAB" ["Binary numbers", "Double precision", "MATLAB basics"] ["https://www.youtube.com/watch?v=2zd-TgHJgVU", "https://www.youtube.com/watch?v=3RTbnzHtf7Q", "https://www.youtube.com/watch?v=Z2b5sAq-inQ", "https://www.youtube.com/watch?v=LY0IsQvEqhE", "https://www.youtube.com/watch?v=1sFzTZ0mpi0", "https://www.youtube.com/watch?v=dw4a1SmUw7Q", "https://www.youtube.com/watch?v=hpQpsL0_WA8", "https://www.youtube.com/watch?v=zUq5TNff5mo", "https://www.youtube.com/watch?v=jEIQqdcrkWQ", "https://www.youtube.com/watch?v=gx922llI3ro", "https://www.youtube.com/watch?v=mhHrjvmPnFY", "https://www.youtube.com/watch?v=wuWdpgYi78A"]
        , Part "Root finding" ["Bisection", "Newton's method", "Order of convergence"] ["https://www.youtube.com/watch?v=mzQFGOvH-mk", "https://www.youtube.com/watch?v=cf_NK7NlWrs", "https://www.youtube.com/watch?v=Zz8AYQ8c5-U", "https://www.youtube.com/watch?v=dHQVQG8NqR8", "https://www.youtube.com/watch?v=IPP1p0NKdeo", "https://www.youtube.com/watch?v=vuL87WfRIQE", "https://www.youtube.com/watch?v=_FrpXPbP-zk", "https://www.youtube.com/watch?v=Bel9Z5INuOg", "https://www.youtube.com/watch?v=Od3a6kx3t2k", "https://www.youtube.com/watch?v=Qbc2AdcHWRo", "https://www.youtube.com/watch?v=c7msbbiXtLw"]
        , Part "Linear systems and eigenvalues" ["Gaussian elimination", "LU decomposition", "Operation counts", "Power method"] ["https://www.youtube.com/watch?v=S5dL9xOj0lU", "https://www.youtube.com/watch?v=WU3tSs5q1MM", "https://www.youtube.com/watch?v=WgaFycuL8z0", "https://www.youtube.com/watch?v=3yLy9vUihTc", "https://www.youtube.com/watch?v=WLqtv-fr0R4", "https://www.youtube.com/watch?v=_IbtdLqeisg", "https://www.youtube.com/watch?v=_PDyi5BVY-E", "https://www.youtube.com/watch?v=nKd0lu3yThg", "https://www.youtube.com/watch?v=QimxbtqF8es", "https://www.youtube.com/watch?v=wrQA1_nei7w", "https://www.youtube.com/watch?v=IaZPy6noXc8", "https://www.youtube.com/watch?v=4fV2fm6whEQ"]
        , Part "Quadrature" ["Newton-Cotes rules", "Gaussian quadrature", "Adaptive quadrature"] ["https://www.youtube.com/watch?v=9RZZgQl5TpU", "https://www.youtube.com/watch?v=K4x3aBY62hc", "https://www.youtube.com/watch?v=Z6-W6AXqFFs", "https://www.youtube.com/watch?v=6x28YeHIkc4", "https://www.youtube.com/watch?v=w2xjlPwYock", "https://www.youtube.com/watch?v=U4NUXAwwR8E", "https://www.youtube.com/watch?v=wbfzKRM_6lI"]
        , Part "Interpolation" ["Polynomial interpolation", "Cubic splines"] ["https://www.youtube.com/watch?v=RpxoN9-i7Jc", "https://www.youtube.com/watch?v=LaolbjAzZvg", "https://www.youtube.com/watch?v=4VpE9Tbie14", "https://www.youtube.com/watch?v=0JrYTW-N2BA", "https://www.youtube.com/watch?v=NoblEFn49sw"]
        , Part "Ordinary differential equations" ["Euler methods", "Runge-Kutta methods", "Shooting method"] ["https://www.youtube.com/watch?v=WMQ2Cac4sqw", "https://www.youtube.com/watch?v=d3sZa3T2TJw", "https://www.youtube.com/watch?v=C4UymmEi3Kw", "https://www.youtube.com/watch?v=wIiCaSzMJFw", "https://www.youtube.com/watch?v=40NvJNrmHhw", "https://www.youtube.com/watch?v=wu1sS1g5ivs", "https://www.youtube.com/watch?v=6bCBXvsD7gw", "https://www.youtube.com/watch?v=uyXXWxx_zIo", "https://www.youtube.com/watch?v=YdhN_gGuPiA", "https://www.youtube.com/watch?v=qIfxydBEdzg", "https://www.youtube.com/watch?v=lDKnPVCVzSQ", "https://www.youtube.com/watch?v=1i4dE3cp_44"]
        , Part "Partial differential equations" ["Finite differences", "Laplace equation", "Diffusion equation", "Stability analysis"] ["https://www.youtube.com/watch?v=tMO28AakkZ8", "https://www.youtube.com/watch?v=Tfo12ylAMso", "https://www.youtube.com/watch?v=5-QAgZ81gg0", "https://www.youtube.com/watch?v=0Wq2U_6ibSw", "https://www.youtube.com/watch?v=NcVifhGXwrs", "https://www.youtube.com/watch?v=kl3c7XGRN9g", "https://www.youtube.com/watch?v=QpzOttega9s", "https://www.youtube.com/watch?v=giTZ89q-Bpk", "https://www.youtube.com/watch?v=vz-enxt57yY", "https://www.youtube.com/watch?v=MEqYYjGcnww", "https://www.youtube.com/watch?v=QUiUGNwNNmo", "https://www.youtube.com/watch?v=DgyGoLxWmcg", "https://www.youtube.com/watch?v=f_JZRjt8AZ4", "https://www.youtube.com/watch?v=S3DXGvrdx1w", "https://www.youtube.com/watch?v=-DJJqgr6HdE"]
        ]
      )
    , ( "performance-engineering"
      , [ Part "Optimizing work" ["Matrix multiplication", "Bentley rules", "Bit hacks"] ["https://www.youtube.com/watch?v=o7h_sYMk_oc", "https://www.youtube.com/watch?v=H-1-X9bkop8", "https://www.youtube.com/watch?v=ZusiKXcz_ac"]
        , Part "The machine underneath" ["x86-64 assembly", "Compiling C to assembly"] ["https://www.youtube.com/watch?v=L1ung0wil9Y", "https://www.youtube.com/watch?v=wt7a5BOztuM"]
        , Part "Multicore parallelism" ["Fork-join parallelism", "Determinacy races", "Work and span"] ["https://www.youtube.com/watch?v=dx98pqJvZVk", "https://www.youtube.com/watch?v=a_R_DpsENfk", "https://www.youtube.com/watch?v=6I26_r1BKd8"]
        , Part "Compilers and measurement" ["Compiler optimizations", "Timing and profiling"] ["https://www.youtube.com/watch?v=ulJm7_aTiQM", "https://www.youtube.com/watch?v=LvX3g45ynu8"]
        , Part "Memory and runtimes" ["Storage allocation", "Parallel allocators", "Work stealing"] ["https://www.youtube.com/watch?v=nmMUUuXhk2A", "https://www.youtube.com/watch?v=d5e_YJGXXFU", "https://www.youtube.com/watch?v=Z7r4aAZ9Vqo"]
        , Part "Caches and synchronization" ["Cache-efficient algorithms", "Cache-oblivious algorithms", "Locks and lock-free code", "Autotuning"] ["https://www.youtube.com/watch?v=xDKnMXtZKq8", "https://www.youtube.com/watch?v=xwE568oVQ1Y", "https://www.youtube.com/watch?v=mXkPCaZUXhg", "https://www.youtube.com/watch?v=5sZo3SrLrGA", "https://www.youtube.com/watch?v=bd-mavr5YlA"]
        , Part "Case studies" ["Game tree search", "TSP tuning", "Graph algorithms", "Dynamic languages"] ["https://www.youtube.com/watch?v=euO8bqSW_Ow", "https://www.youtube.com/watch?v=gyaqXwi4BDk", "https://www.youtube.com/watch?v=SS5KfIFzfEE", "https://www.youtube.com/watch?v=IT_4fw6gfJw", "https://www.youtube.com/watch?v=6JcMuFgnA6U"]
        ]
      )
    , ( "advanced-algorithms"
      , [ Part "Divide and conquer" ["Recurrences", "FFT", "van Emde Boas trees"] ["https://www.youtube.com/watch?v=2P-yW7LQr08", "https://www.youtube.com/watch?v=EzeYI7p9MjU", "https://www.youtube.com/watch?v=iTMn0Kt18tg", "https://www.youtube.com/watch?v=hmReJCupbNU"]
        , Part "Amortization and randomization" ["Amortized analysis", "Skip lists", "Universal hashing"] ["https://www.youtube.com/watch?v=3MpzavN3Mco", "https://www.youtube.com/watch?v=cNB2lADK3_s", "https://www.youtube.com/watch?v=2g9OSRKJuzM", "https://www.youtube.com/watch?v=z0lJ2k0sl1g"]
        , Part "Augmentation and dynamic programming" ["Range trees", "Advanced dynamic programming"] ["https://www.youtube.com/watch?v=xVka6z1hu-I", "https://www.youtube.com/watch?v=Tw1k46ywN6E", "https://www.youtube.com/watch?v=NzgFUwOaoIw"]
        , Part "Greedy, flow and linear programming" ["Minimum spanning trees", "Max flow", "Matching", "Simplex"] ["https://www.youtube.com/watch?v=tKwnms5iRBU", "https://www.youtube.com/watch?v=VYZGlgzr_As", "https://www.youtube.com/watch?v=8C_T4iTzPCU", "https://www.youtube.com/watch?v=WwMz2fJwUCg"]
        , Part "Complexity" ["NP-completeness", "Approximation", "Fixed-parameter tractability"] ["https://www.youtube.com/watch?v=eHZifpgyH_4", "https://www.youtube.com/watch?v=MEz1J9wY2iM", "https://www.youtube.com/watch?v=4q-jmGrmxKs"]
        , Part "Distributed algorithms and cryptography" ["Distributed algorithms", "Hash functions", "Encryption"] ["https://www.youtube.com/watch?v=mUBmcbbJNf4", "https://www.youtube.com/watch?v=EQjwWn-WrdI", "https://www.youtube.com/watch?v=KqqOXndnvic", "https://www.youtube.com/watch?v=9TNI2wHmaeI"]
        , Part "Cache-oblivious algorithms" ["External memory model", "Cache-oblivious sorting"] ["https://www.youtube.com/watch?v=CSqbjfCCLrU", "https://www.youtube.com/watch?v=C6EWVBNCxsc"]
        ]
      )
    , ( "multivariable-calculus"
      , [ Part "Vectors and matrices" ["Dot and cross products", "Matrices", "Planes"] ["https://www.youtube.com/watch?v=PxCxlsl_YwY", "https://www.youtube.com/watch?v=9FLItlbBUPY", "https://www.youtube.com/watch?v=bHdzkFrgRcA", "https://www.youtube.com/watch?v=YBajUR3EFSM"]
        , Part "Curves and motion" ["Parametric curves", "Velocity and acceleration"] ["https://www.youtube.com/watch?v=57jzPlxf4fk", "https://www.youtube.com/watch?v=0D4BbCa4gHo", "https://www.youtube.com/watch?v=U1EcnfTKXJ0"]
        , Part "Partial derivatives" ["Gradient", "Chain rule", "Lagrange multipliers"] ["https://www.youtube.com/watch?v=dK3NEf13nPc", "https://www.youtube.com/watch?v=UYe98CcxPbs", "https://www.youtube.com/watch?v=3_goGnJm5sA", "https://www.youtube.com/watch?v=7eZVshlT33Q", "https://www.youtube.com/watch?v=2XraaWefBd8", "https://www.youtube.com/watch?v=15HVevXRsBA", "https://www.youtube.com/watch?v=23xbkrpQuAo", "https://www.youtube.com/watch?v=ChiM2-MV-qM"]
        , Part "Double integrals" ["Polar coordinates", "Change of variables"] ["https://www.youtube.com/watch?v=YP_B0AapU0c", "https://www.youtube.com/watch?v=60e4hdCi1D4", "https://www.youtube.com/watch?v=UZb9hZIAvL4"]
        , Part "Vector fields in the plane" ["Line integrals", "Conservative fields", "Green's theorem"] ["https://www.youtube.com/watch?v=xrypSZU8cBE", "https://www.youtube.com/watch?v=o7UCBjGsRTE", "https://www.youtube.com/watch?v=z5TPjZrsp2k", "https://www.youtube.com/watch?v=tYdoS0tkAHA", "https://www.youtube.com/watch?v=_CdoRiNSrqI", "https://www.youtube.com/watch?v=PnPIqh7Frlw"]
        , Part "Triple and surface integrals" ["Spherical coordinates", "Flux", "Divergence theorem"] ["https://www.youtube.com/watch?v=44R5HgbrUmc", "https://www.youtube.com/watch?v=RMBGQtwkoyU", "https://www.youtube.com/watch?v=phk05iSMezA", "https://www.youtube.com/watch?v=WfEQabCGAqI", "https://www.youtube.com/watch?v=wu8kXZSAp20"]
        , Part "Stokes' theorem" ["Curl", "Stokes' theorem", "Maxwell's equations"] ["https://www.youtube.com/watch?v=seO7-TwXH_I", "https://www.youtube.com/watch?v=tzoYhe3H5dM", "https://www.youtube.com/watch?v=sr7kCpzAuYw", "https://www.youtube.com/watch?v=BChhAS1sFvA", "https://www.youtube.com/watch?v=ZwpwmGP5ITM", "https://www.youtube.com/watch?v=24v9onS9Kcg"]
        ]
      )
    , ( "data-science"
      , [ Part "Optimization and graphs" ["Knapsack problems", "Dynamic programming", "Graph search"] ["https://www.youtube.com/watch?v=C1lhuz6pZC0", "https://www.youtube.com/watch?v=uK5yvoXnkSk", "https://www.youtube.com/watch?v=V_TulH374hw"]
        , Part "Simulation" ["Stochastic programs", "Random walks", "Monte Carlo"] ["https://www.youtube.com/watch?v=-1BnXEwHUok", "https://www.youtube.com/watch?v=6wUD_gp5WeE", "https://www.youtube.com/watch?v=OgO1gpXSUzU"]
        , Part "Statistics" ["Confidence intervals", "Standard error", "Curve fitting"] ["https://www.youtube.com/watch?v=rUxP7TM8-wo", "https://www.youtube.com/watch?v=soZv_KKax3E", "https://www.youtube.com/watch?v=vIFKGFl1Cn8", "https://www.youtube.com/watch?v=fQvg-hh9dUw"]
        , Part "Machine learning" ["Clustering", "Classification", "Statistical sins"] ["https://www.youtube.com/watch?v=h0e2HAPTGF4", "https://www.youtube.com/watch?v=esmzYhuFnds", "https://www.youtube.com/watch?v=eg8DJYwdMyg", "https://www.youtube.com/watch?v=K2SC-WPdT6k", "https://www.youtube.com/watch?v=iOZVbILaIZc"]
        ]
      )
    , ( "cryptography"
      , [ Part "Foundations and stream ciphers" ["Classical ciphers", "Modular arithmetic", "One-time pad", "Linear feedback shift registers"] ["https://www.youtube.com/watch?v=2aHkqB2-46k", "https://www.youtube.com/watch?v=W1SY6qKZrUk", "https://www.youtube.com/watch?v=AELVJL0axRs", "https://www.youtube.com/watch?v=sKUhFpVxNWc"]
        , Part "Block ciphers" ["DES", "Galois fields", "AES", "Modes of operation"] ["https://www.youtube.com/watch?v=kPBJIhpcZgE", "https://www.youtube.com/watch?v=l-7YW06BFNs", "https://www.youtube.com/watch?v=x1v2tX4_dkQ", "https://www.youtube.com/watch?v=NHuibtoL_qk", "https://www.youtube.com/watch?v=4FBgb2uobWI", "https://www.youtube.com/watch?v=M10BVpTCzGg"]
        , Part "Public-key cryptography" ["Euclidean algorithm", "RSA", "Diffie-Hellman", "Discrete logarithms"] ["https://www.youtube.com/watch?v=fq6SXByItUI", "https://www.youtube.com/watch?v=QSlWzKNbKrU", "https://www.youtube.com/watch?v=aeOzBCbwxUo", "https://www.youtube.com/watch?v=IGqrbM52wtg", "https://www.youtube.com/watch?v=tKNY1zhK3sQ"]
        , Part "Elliptic curves and signatures" ["Elliptic curves", "ECC", "Digital signatures"] ["https://www.youtube.com/watch?v=vnpZXJL6QCQ", "https://www.youtube.com/watch?v=zTt4gvuQ6sY", "https://www.youtube.com/watch?v=jbBe4AS5pk0", "https://www.youtube.com/watch?v=AQXRX55hgHs"]
        , Part "Hash functions" ["Hash function security", "SHA-1 and SHA-3", "Post-quantum signatures"] ["https://www.youtube.com/watch?v=tLkHk__-M6Q", "https://www.youtube.com/watch?v=JIhZWgJA-9o", "https://www.youtube.com/watch?v=JWskjzgiIa4", "https://www.youtube.com/watch?v=aw8K-ljRpIE", "https://www.youtube.com/watch?v=CPysWGEv5eY"]
        , Part "Keys and protocols" ["MACs and HMAC", "Key establishment", "Certificates and PKI"] ["https://www.youtube.com/watch?v=DiLPn_ldAAQ", "https://www.youtube.com/watch?v=iaH8UG2yMg4", "https://www.youtube.com/watch?v=B9UirR9YDnQ"]
        ]
      )
    , ( "functional-programming"
      , [ Part "First steps" ["The GHC toolchain", "Expressions and types", "Type classes"] ["https://www.youtube.com/watch?v=qThX0aoW9YI", "https://www.youtube.com/watch?v=Qmi6T2AKA3k", "https://www.youtube.com/watch?v=RS3X-KpefdE", "https://www.youtube.com/watch?v=7hM4LrJVxDk", "https://www.youtube.com/watch?v=6w38pf__nZk"]
        , Part "Functions and recursion" ["Pattern matching", "List comprehensions", "Recursion", "Higher-order functions"] ["https://www.youtube.com/watch?v=xBeI-TftpF8", "https://www.youtube.com/watch?v=oq7-RPLp3sI", "https://www.youtube.com/watch?v=RB2Ca7uqsUg", "https://www.youtube.com/watch?v=NpsUylZCVSA", "https://www.youtube.com/watch?v=4cqtYzG1Tfw", "https://www.youtube.com/watch?v=14corMR2sQ4"]
        , Part "Types, interaction and laziness" ["Algebraic data types", "Search problems", "IO", "Lazy evaluation"] ["https://www.youtube.com/watch?v=JDrMF0ondUU", "https://www.youtube.com/watch?v=rQ0AoSV90QQ", "https://www.youtube.com/watch?v=oDqHNkQK97k", "https://www.youtube.com/watch?v=LOxP_jxI4KI", "https://www.youtube.com/watch?v=84bwnE2KZiA", "https://www.youtube.com/watch?v=Q6g-uXi9Rko"]
        , Part "A Sudoku solver" ["Wholemeal programming", "Pruning the search space", "Performance"] ["https://www.youtube.com/watch?v=V1FamhjNVcs", "https://www.youtube.com/watch?v=6jKiCHuUb44", "https://www.youtube.com/watch?v=06nd2-N2FOA", "https://www.youtube.com/watch?v=bK1z1Ps0wzc"]
        , Part "Functors and monads" ["Functors", "Applicatives", "Monads", "State"] ["https://www.youtube.com/watch?v=FDIwb1lVi9U", "https://www.youtube.com/watch?v=8oVHISjS3wI", "https://www.youtube.com/watch?v=NBO6kN7JEAw", "https://www.youtube.com/watch?v=9injd7JE6vU", "https://www.youtube.com/watch?v=CFNaCAOcykk", "https://www.youtube.com/watch?v=D2dxk7NMb9g"]
        , Part "Reasoning about programs" ["Equational reasoning", "Induction", "Program calculation", "Compiler correctness"] ["https://www.youtube.com/watch?v=GfWjhVywdTs", "https://www.youtube.com/watch?v=_Vg10FD5ULk", "https://www.youtube.com/watch?v=9yJFmoUo200", "https://www.youtube.com/watch?v=aenrh3nS-P8", "https://www.youtube.com/watch?v=Obqxx94l6CU"]
        ]
      )
    , ( "deep-learning"
      , [ Part "Backpropagation from scratch" ["Autograd", "Computational graphs", "Gradient descent"] ["https://www.youtube.com/watch?v=VMj-3S1tku0"]
        , Part "Language models with MLPs" ["Bigram models", "Embeddings", "Multilayer perceptrons"] ["https://www.youtube.com/watch?v=PaCmpygFfXo", "https://www.youtube.com/watch?v=TCH_1BHY58I"]
        , Part "Training deep networks well" ["Initialization", "Batch normalization", "Manual backpropagation", "Deeper architectures"] ["https://www.youtube.com/watch?v=P6sfmUTpUmc", "https://www.youtube.com/watch?v=q8SA3rM6ckI", "https://www.youtube.com/watch?v=t3YJ5hKiMQ0"]
        , Part "Transformers and GPT" ["Self-attention", "Tokenization", "Training at scale"] ["https://www.youtube.com/watch?v=kCc8FmEb1nY", "https://www.youtube.com/watch?v=zduSFxRajkE", "https://www.youtube.com/watch?v=l8pRSuU81PU"]
        ]
      )
    , ( "computer-graphics"
      , [ Part "Math toolkit" ["Linear algebra", "Vector calculus"] ["https://www.youtube.com/watch?v=PhxV_JrXeVk", "https://www.youtube.com/watch?v=2c8XQlQApx8", "https://www.youtube.com/watch?v=O7Bec2uX3ZQ"]
        , Part "The rasterization pipeline" ["Sampling and antialiasing", "Transformations", "Perspective projection", "Texture mapping", "Depth and blending"] ["https://www.youtube.com/watch?v=B0hsT2npIc0", "https://www.youtube.com/watch?v=QmFBHSJS0Gw", "https://www.youtube.com/watch?v=YF5ZUlKxSgE", "https://www.youtube.com/watch?v=_4Q4O2Kgdo4", "https://www.youtube.com/watch?v=WtYfF48Z9mA"]
        , Part "Geometry" ["Surface representations", "Meshes", "Geometry processing", "Spatial data structures"] ["https://www.youtube.com/watch?v=MakhXtIX2YM", "https://www.youtube.com/watch?v=HePDHsp8spU", "https://www.youtube.com/watch?v=BwpEoZYcrwY", "https://www.youtube.com/watch?v=GPPyUT9Pytw", "https://www.youtube.com/watch?v=NF7r-pC8fFc"]
        , Part "Light and color" ["Color", "Radiometry", "The rendering equation"] ["https://www.youtube.com/watch?v=77WBg0Mprt0", "https://www.youtube.com/watch?v=5lGYm8L_rfo", "https://www.youtube.com/watch?v=Ttxdbn7TSLI"]
        , Part "Rendering by sampling" ["Numerical integration", "Path tracing", "Variance reduction"] ["https://www.youtube.com/watch?v=EGNZm9m382s", "https://www.youtube.com/watch?v=FUZJNlRqrAc", "https://www.youtube.com/watch?v=IQhLk_XaFc8"]
        , Part "Animation" ["Splines and keyframes", "Time integration", "Optimization", "Physical simulation"] ["https://www.youtube.com/watch?v=XVTw68iHef0", "https://www.youtube.com/watch?v=Fi9xu3z97W4", "https://www.youtube.com/watch?v=sDAEFFoiKZ0", "https://www.youtube.com/watch?v=gqdXsw_Q_as"]
        ]
      )
    , ( "game-development"
      , [ Part "Arcade foundations" ["Game loop", "State machines", "Collision detection"] ["https://www.youtube.com/watch?v=GfwpRU0cT10", "https://www.youtube.com/watch?v=3IdOCxHGMIo", "https://www.youtube.com/watch?v=F86edI_EF3s"]
        , Part "Puzzles and platformers" ["Tweening and timers", "Tile maps", "Procedural levels"] ["https://www.youtube.com/watch?v=jNOjPpanOBM", "https://www.youtube.com/watch?v=gvONAgleKPg"]
        , Part "Bigger 2D worlds" ["Entities and AI", "Box2D physics", "Turn-based battles"] ["https://www.youtube.com/watch?v=aE25rzLO-fo", "https://www.youtube.com/watch?v=rVCjeFQrK38", "https://www.youtube.com/watch?v=OUDNncXB950"]
        , Part "3D games with Unity" ["Unity and C#", "First-person controllers", "Procedural mazes", "Shaders and level design"] ["https://www.youtube.com/watch?v=u--IZytbXq0", "https://www.youtube.com/watch?v=BORUaRbwOaI", "https://www.youtube.com/watch?v=6twjdQJ1uSU", "https://www.youtube.com/watch?v=ivyseNMVt-4"]
        ]
      )
    , ( "mobile-apps"
      , [ Part "Swift and SwiftUI basics" ["Xcode", "Views and modifiers", "Swift type system", "Model and UI separation"] ["https://www.youtube.com/watch?v=kCjDulwChRQ", "https://www.youtube.com/watch?v=63UHypFKRRM", "https://www.youtube.com/watch?v=B42CuI0RO7Y", "https://www.youtube.com/watch?v=IvOF3Bmk-94"]
        , Part "Layout and data flow" ["Stacks and layout", "State and bindings", "Observable models"] ["https://www.youtube.com/watch?v=u6cgk1W6EXE", "https://www.youtube.com/watch?v=tvVj6MSBhBA"]
        , Part "Animation" ["Implicit and explicit animation", "Transitions"] ["https://www.youtube.com/watch?v=RYemrq0e7KM", "https://www.youtube.com/watch?v=OZK7_p1G8Pw"]
        , Part "Protocols and complex interfaces" ["Protocols and generics", "Navigation", "Multiplatform apps"] ["https://www.youtube.com/watch?v=o3D3rqh-IVA", "https://www.youtube.com/watch?v=NnJ91M9PRYo", "https://www.youtube.com/watch?v=PXcl5cjVNT0", "https://www.youtube.com/watch?v=gNok5P7HLCw"]
        , Part "Persistence and concurrency" ["SwiftData", "Swift concurrency", "Shapes and gestures"] ["https://www.youtube.com/watch?v=k9wjAdgUY0A", "https://www.youtube.com/watch?v=1PDZl0LPryw", "https://www.youtube.com/watch?v=F0nefFT2Uik", "https://www.youtube.com/watch?v=skECWIKpBVY"]
        ]
      )
    ]
