import sys
import os

sys.path.append(os.path.join(os.path.dirname(__file__), 'Python'))

from scanner import Scanner
from input import Parser
from liveness import LiveScan, InterferenceGraph
from colorgraph import ColorGraph, print_region_colors
from assembler import Assembler

if len(sys.argv[1:]) != 2:
    print("Enter: python main.py [filepath] [num_registers]")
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
                    assembler = Assembler(intCode, reg_assignment)
                    targetCode = assembler.translate_code()
                    print("Interference:")
                    graph.print_interference()
                    print("Register Assignment:")
                    print_region_colors(reg_assignment)
                    with open("targetcode_py.txt", "w", encoding="utf-8") as out:
                        print(targetCode, file=out)
                else:
                    print("Not enough registers available.")
        except Exception as e:
            print(e)
