import operator
from scanner import Token
from intCode import Instruction, IntCode

class Parser:
    def __init__(self, tokens: list[Token]):
        self.tokens = tokens
        self._instructions = None
        self._vars = None
        self._live_vars = None
    
    def _search_for_type(self, tokens: list[Token], type: str) -> int:
        """
        Returns index of first occurrence of token with given type.
        Returns length of list if type does not occur in list.
        """

        idx = next(
            (i for i, token in enumerate(tokens) if token.type == type),
            len(tokens)
        )

        return idx

    def _read_intermediate_code(self, tokens: list[Token]) -> list[Instruction]:
        """
        Reads a list of tokens representing a sequence of intermediate code, returning the list of instruction
        present in the sequence.
        """

        if len(tokens) == 0:
            return []

        split_idx = self._search_for_type(tokens, "NEWLINE")
        curr_line = tokens[:split_idx]
        rest = tokens[split_idx + 1:]   # skips over \n char

        if len(curr_line) == 0:
            return self._read_intermediate_code(rest)

        instruction = self._read_instruction(curr_line)
        return [instruction] + self._read_intermediate_code(rest)
    
    def _read_instruction(self, line: list[Token]) -> Instruction:
        """
        Reads a list of tokens representing a single line of intermediate code, returning the instruction
        present at that line.
        """

        self._validate_instruction(line)

        destination = line[0].name
        sources = [token.name if token.type == "VAR" else token.value
                   for token in line[2:]
                   if token.is_src()]
        op_idx = self._search_for_type(line, "OP")

        if op_idx in range(len(line)):
            operator = line[op_idx].operator
        else:
            operator = None

        return Instruction(destination, sources, operator)

    def _validate_instruction(self, line: list[Token]):
        """
        Validates a list of tokens representing a line of intermediate code, verifying that it follows the Context-Free Grammar:

            3AS ->  3A [3AS]
            3A  ->  D '=' S OP S
                ->  D '=' '-' S
                ->  D '=' S
            OP  ->  '+', '-', '*', '/' 
        """

        if len(line) > 5:
            raise Exception(f"Error: Line exceeds max number of tokens: {' '.join(map(str, line))}")

        lhs = line[:2]
        rhs = line[2:]
        
        if lhs[0].type == "VAR" and lhs[1].type == "EQ":
            if len(line) == 3 and rhs[0].is_src():
                return
            
            if len(line) == 4 and rhs[0].type == "OP" and rhs[1].is_src():

                if rhs[0].operator != operator.sub:
                    raise Exception(f"Error: Use of invalid operator '{rhs[0].alias}' in unary operation")

                return
            
            if len(line) == 5 and rhs[0].is_src() and rhs[1].type == "OP" and rhs[2].is_src():
                return       

        raise Exception(f"Error: Invalid Syntax ({line})")

    def _get_var_set(self, instructions: list[Token]) -> set[str]:
        if len(instructions) == 0:
            return set()
        
        return set([token.alias for token in instructions if token.type == "VAR"])

    def _read_live_vars(self, line: list[Token], expected="VAR") -> list[str]:
        """
        Reads through tokens in the 'live' line of a block of intermediate code and 
        returns the list of variables marked live on exit.
        """
        if len(line) == 0:
            return []
        
        curr_token = line[0]
        
        if curr_token.type == "NEWLINE":
            return []

        if curr_token.type != expected:
            raise Exception(f"Error: Unexpected token at 'live' line: '{curr_token.alias}', expected a {'variable' if expected == 'VAR' else 'comma'}")
        
        if curr_token.type == "VAR":
            rest = self._read_live_vars(line[1:], expected="COMMA")

            if curr_token not in rest:
                return [curr_token.name] + rest
            else:
                return rest
        
        return self._read_live_vars(line[1:], expected="VAR")
    
    def parse(self) -> IntCode:
        """
        Parses through the provided list of tokens to generate a block of intermediate code.
        """

        split_idx = self._search_for_type(self.tokens, "LIVE")
        instructions = self.tokens[:split_idx]
        live_vars = self.tokens[split_idx:]

        if len(live_vars) == 0:
            raise Exception(f"Error: End of File encountered without a terminating 'live:' line")

        self._instructions = self._read_intermediate_code(instructions)
        self._vars = self._get_var_set(instructions)
        self._live_vars = self._read_live_vars(live_vars[1:])
        difference = set(self._live_vars) - self._vars

        if difference:
            raise Exception(f"Error: Variables are listed live that do not occur in code: {difference}")

        return IntCode(self._instructions, self._live_vars)