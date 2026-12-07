import operator

OP_TO_CHAR = {
    operator.add: '+',
    operator.sub: '-',
    operator.mul: '*',
    operator.truediv: '/'
}

class Instruction:
    def __init__(self, destination: str, sources, operator=None):
        self.dest = destination
        self.srcs = sources
        self.op = operator

    def __str__(self):
        lhs = f"{self.dest} = "

        if len(self.srcs) == 2:
            rhs = f"{self.srcs[0]} {OP_TO_CHAR[self.op]} {self.srcs[1]}"
        else:
            if self.op:
                rhs = f"{OP_TO_CHAR[self.op]}{self.srcs[0]}"
            else:
                rhs = f"{self.srcs[0]}"

        return lhs + rhs

class IntCode:
    def __init__(self, instructions: list[Instruction], live_vars: list[str]):
        self.instructions = instructions
        self.live_vars = live_vars

    def __str__(self):
        instructions = "\n".join(map(str, self.instructions))
        live_vars = "live: " + ", ".join(self.live_vars)

        return instructions + "\n" + live_vars

    def get_instruction_count(self) -> int:
        return len(self.instructions)
