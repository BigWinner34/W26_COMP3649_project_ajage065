COMP 3649 Winter 2026 Project
Group Members: Alfred Jageregger
Instructor: Marc Schroeder

This program translates intermediate code represented by a list of three-address instructions into equivalent target code represented by a list of optimized assembly instructions. 

This program is written and compiled in two different languages: Python and Haskell

For main program execution, enter:
Python: python main.py [file path] [num_registers]
Haskell: .\compiler_hs.exe [file path] [num_registers]

For Haskell main program compilation, enter:
ghc -o compiler_hs.exe main.hs

TESTING
For testing, change directory to testing subdirectory:
cd .\testing\

Then, for executing test programs, enter:
Python: python [source file] [file path] [num_registers]
e.g. python outputTest.py intcode.txt 10

Haskell: [test executable] [file path] [num_registers]
e.g. .\outputTest.exe intcode.txt 10

(num_registers only for color and output testing)

For Haskell testing program compilation, enter:
ghc -o [executable name] [source file]
e.g. ghc -o outputTest.exe outputTest.hs