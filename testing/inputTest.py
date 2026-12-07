import sys
from pathlib import Path

sys.path.append(str((Path(__file__).resolve().parent.parent / "Python")))

from scanner import Scanner
from input import Parser

if len(sys.argv[1:]) != 1:
    print("Enter: python inputTest.py [filepath]")
else:
    filepath = sys.argv[1]

    try:
        with open(filepath) as file:
            scanner = Scanner(file)
            parser = Parser(scanner.tokens)
            intCode = parser.parse()
            print(intCode)
    except Exception as e:
        print(e)