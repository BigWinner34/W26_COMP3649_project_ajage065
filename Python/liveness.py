import numpy as np
from intCode import Instruction, IntCode

"""
Liveness analysis:

A dictionary of line code ranges at which the key variable is considered live.
Each key holds as a value a list of integer pairs. 
Pair elements represent the line numbers at which a variable is defined and last used, respectively. 
Pairs are stored in a list to take account of the fact that variables may be re-defined later in the code.
"""
Liveness = dict[list[tuple[int,int]]]

Region = tuple[str, tuple[int,int]]
Adjacency = list[list[int]]

class LiveScan:
    def __init__(self, int_code: IntCode):
        self._int_code = int_code
    
    def _scan_instructions(self, instructions: list[Instruction]) -> Liveness:
        """
        Scans a sequence of intermediate code instructions and returns its liveness analysis.
        """
        instrCount = self._int_code.get_instruction_count()

        if len(instructions) == 0:
            return {var: [(0, instrCount + 1)] for var in self._int_code.live_vars}

        analysis = self._scan_instructions(instructions[1:])

        curr_line = instrCount - len(instructions) + 1
        analysis = self._scan_instruction(instructions[0], curr_line, analysis)

        return analysis
    
    def _scan_instruction(self, instruction: Instruction, line_num: int, code_analysis: Liveness) -> Liveness:
        """
        Scans a single instruction of intermediate code and returns its liveness analysis that is based on
        the line number at which the instruction occurs.
        """

        analysis = code_analysis.copy()
        dest = instruction.dest
        srcs = instruction.srcs

        for s in srcs:
            if isinstance(s, str):
                if s not in analysis:
                    analysis[s] = [(0, line_num)]
                else:
                    if analysis[s][-1][0] != 0:             # If variable definition has been found and we subsequently find it being used
                        analysis[s].append((0, line_num))   # Create a separate liveness region for that variable
        
        if dest in analysis and dest not in srcs:
            analysis[dest][-1] = (line_num, analysis[dest][-1][1])

        return analysis
    
    def scan(self) -> Liveness:
        instructions = self._int_code.instructions
        analysis = self._scan_instructions(instructions)

        return analysis
    
class InterferenceGraph:
    def __init__(self, liveness: Liveness):
        self.regions = [(var, range) for var, ranges in liveness.items() for range in ranges]   # flattens dictionary into list of regions
        self.regions.sort(key=lambda r: r[1])
        self.interference = self._graph_interference(self.regions)
        
    def _graph_interference(self, regions: list[Region]) -> Adjacency:
        """
        Graphs the interference of Region nodes in the form of an adjacency matrix.
        """

        num_regions = len(regions)
        matrix = np.zeros((num_regions, num_regions), dtype=int)

        def overlaps(p1: tuple[int, int], p2: tuple[int, int]):
            p1_start, p1_end = p1
            p2_start, p2_end = p2

            return max(p1_start, p2_start) < min(p1_end, p2_end)

        for i in range(num_regions):
            for j in range(num_regions):
                if overlaps(regions[i][1], regions[j][1]):
                    matrix[i, j] = 1

        return matrix
    
    def get_adjacent(self, region_num: int) -> list[int]:
        """
        Returns indices of Region nodes that are adjacent to the region indexed at the given number.
        """
        
        return [i for i in range(len(self.regions)) if region_num != i and self.interference[region_num, i] == 1]
    
    def get_region_num(self, target: Region) -> int:
        """
        Returns index of target region. Returns None if region does not exist.
        """

        region_idx = next(
            (i for i, region in enumerate(self.regions) if region == target),
            None
        )

        return region_idx
    
    def print_interference(self):
        for region_num in range(len(self.regions)):
            print(f"{self.regions[region_num]}: {self.get_adjacent(region_num)}")