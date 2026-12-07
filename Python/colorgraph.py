import numpy as np
from liveness import InterferenceGraph, Region

class ColorGraph:
    def __init__(self, graph: InterferenceGraph, n_colors: int):
        self.graph = graph
        self.n_colors = n_colors
        self.color_state = np.full(len(graph.regions), -1).tolist()
        self.uncolored = set(graph.regions)
    
    def _get_available_colors(self, region_num: int) -> set[int]:
        """
        Returns set of colors available to the region node indexed at the given number.
        """

        taken = set([self.color_state[i] for i in self.graph.get_adjacent(region_num)])

        return set(range(self.n_colors)) - taken    # Removes colors assigned to adjacent nodes
    
    def _get_choices(self, region: Region) -> list[np.ndarray]:
        """
        Returns list of valid color states when assigning a color to the given Region node.
        """

        region_num = self.graph.get_region_num(region)
        choices = []

        if region_num is not None:
            for color in self._get_available_colors(region_num):
                choice = self.color_state.copy()
                choice[region_num] = color
                choices.append(choice)

        return choices
    
    def _apply_choice(self, new_state: np.ndarray, region: Region):
        """
        Applies the given color state to the color graph and removes the given Region node from the set of uncolored regions.
        """

        self.color_state = new_state
        self.uncolored.remove(region)

    def _undo_choice(self, old_state: np.ndarray, old_uncolored: set[Region]):
        """
        Undoes the most recent color choice by restoring the given color state and uncolored set.
        """

        self.color_state = old_state.copy()
        self.uncolored = old_uncolored.copy()

    def _is_solved(self) -> bool:
        """
        Checks if color graph is solved by verifying that no two adjacent nodes are assigned the same color.
        """

        for region in self.graph.regions:
            region_num = self.graph.get_region_num(region)
            curr_color = self.color_state[region_num]

            if curr_color < 0:
                return False
            
            for adj in self.graph.get_adjacent(region_num):
                if curr_color == self.color_state[adj]:
                    return False
        
        return True
    
    def solve(self) -> bool:
        """
        Solves the color graph by coloring the provided graph. Returns on applying the first valid color configuration encountered. 
        """

        if self._is_solved():
            return True
        
        old_uncolored = self.uncolored.copy()
        old_state = self.color_state.copy()
        
        for region in self.graph.regions:
            if region in old_uncolored:
                for choice in self._get_choices(region):
                    self._apply_choice(choice, region)
                    
                    if self.solve():
                        return True
                    
                    self._undo_choice(old_state, old_uncolored)

        return False

    def get_region_colors(self) -> list[(int, Region)]:
        """
        Returns the list of color-region assignments, represented as pairs.
        """

        return list(zip(self.color_state, self.graph.regions))
            
def print_region_colors(color_state: list[(int, Region)]):
    for i in range(len(color_state)):
        color, region = color_state[i]
        print(f"{region} <- {color}")