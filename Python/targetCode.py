import operator

OP_TO_STR = {
    operator.add: 'ADD',
    operator.sub: 'SUB',
    operator.mul: 'MUL',
    operator.truediv: 'DIV',
    operator.eq: 'MOV'
}

class Command:
    def __init__(self, operator: operator, source: str, destination: str):
        self.operator = OP_TO_STR[operator]
        self.src = source
        self.dest = destination

    def __str__(self):
        return f"{self.operator} \t {self.src},{self.dest}"
    
class TargetCode:
    def __init__(self, commands: list[Command]):
        self.target_code = commands

    def __str__(self):
        return "\n".join(map(str, self.target_code))