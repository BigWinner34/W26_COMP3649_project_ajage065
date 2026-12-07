import sys
from pathlib import Path

sys.path.append(str((Path(__file__).resolve().parent.parent / "Python")))

from scanner import Scanner
from input import Parser
from liveness import LiveScan, InterferenceGraph
from colorgraph import ColorGraph, print_region_colors

if len(sys.argv[1:]) !=2:
    print("Enter: python livenessTest.py [filepath] [num_registers]")
else:
    filepath = sys.argv[1]
    num_registers = int(sys.argv[2])

    if (num_registers < 1):
        print("Enter a number of available registers >= 1")
    else:
        try:
            with open(filepath) as file:
                scanner = Scanner(file)
                parser = Parser(scanner.tokens)
                intCode = parser.parse()
                live_scanner = LiveScan(intCode)
                graph = InterferenceGraph(live_scanner.scan())
                puzzle = ColorGraph(graph, num_registers)
                if puzzle.solve():
                    reg_assignment = puzzle.get_region_colors()
                    print("Color Assignments:")
                    print_region_colors(reg_assignment)
                else:
                    print("Not enough registers available.")
        except Exception as e:
            print(e)