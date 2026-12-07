import operator
from intCode import Instruction, IntCode
from targetCode import Command, TargetCode
from liveness import Region

class Assembler:
    def __init__(self, int_code: IntCode, reg_assignment: list[(int, Region)]):
        self._int_code = int_code
        self._reg_assignment = reg_assignment
        self._live_on_entry = [var for (reg, (var, (lower, upper))) in reg_assignment if lower <= 0]
        self._live_on_exit = [var for (reg, (var, (lower, upper))) in reg_assignment if upper > int_code.get_instruction_count()]

    def _get_reg_assignment(self, target: str, line_num: int) -> int:
        """
        Returns number of register assigned to the target value at the given line number.
        Returns None if variable does not exist or if variable is not assigned a register at the specified line number.
        """

        register_num = next(
            (reg for (reg, (var, (lower, upper))) in self._reg_assignment
             if var == target and lower <= line_num <= upper),
            None
        )

        return register_num

    def _create_command(self, op: operator, source, destination: str, line_num: int) -> Command:
        """
        Creates an assembly language command from the given operator, source and destination operands, and line number
        of its intermediate code counterpart.
        """

        src = None
        dest = None

        if isinstance(source, str):
            if line_num <= 0:
                src = source
            else:
                src_register = self._get_reg_assignment(source, line_num)
                if src_register is not None: 
                    src = f"R{src_register}"
        else:
            src = f"#{source}"

        if line_num > self._int_code.get_instruction_count():
            dest = destination
        else:
            dest_register = self._get_reg_assignment(destination, line_num)
            if dest_register is not None: 
                dest = f"R{dest_register}"
        
        if src is None or dest is None:
            return None
        
        if op == operator.eq and src == dest:
            return None
        
        return Command(op, src, dest)

    def _translate_instructions(self, instructions: list[Instruction]) -> list[Command]:
        """
        Translates a sequence of intermediate code instructions into an equivalent sequence of assembly commands.
        """

        if len(instructions) == 0:
            return [self._create_command(operator.eq, var, var, self._int_code.get_instruction_count() + 1) for var in self._live_on_exit]

        curr_line = self._int_code.get_instruction_count() - len(instructions) + 1
        translation = self._translate_instruction(instructions[0], curr_line)

        return translation + self._translate_instructions(instructions[1:])
    
    def _translate_instruction(self, instruction: Instruction, line_num: int) -> list[Command]:
        """
        Translates a single intermediate code instruction into an equivalent sequence of assembly commands.
        """

        commands = []
        dest = instruction.dest
        srcs = instruction.srcs
        srcsSameRegAsDest = [src for src in srcs 
                             if isinstance(src, str)
                             and self._get_reg_assignment(src, line_num) == self._get_reg_assignment(dest, line_num)]

        if srcsSameRegAsDest:
            if len(srcs) == 2:
                if srcs[0] == srcsSameRegAsDest[0]:
                    commands.append(self._create_command(instruction.op, srcs[1], dest, line_num))
                elif srcs[1] == srcsSameRegAsDest[0]:
                    if instruction.op == operator.sub:
                        commands.append(self._create_command(operator.mul, int(-1), dest, line_num))
                        commands.append(self._create_command(operator.add, srcs[0], dest, line_num))
                    else:
                        commands.append(self._create_command(instruction.op, srcs[0], dest, line_num))
        else:
            if len(srcs) == 2:
                commands.append(self._create_command(operator.eq, srcs[0], dest, line_num))
                commands.append(self._create_command(instruction.op, srcs[1], dest, line_num))
            else:
                commands.append(self._create_command(operator.eq, srcs[0], dest, line_num))
        
        if len(srcs) == 1 and instruction.op == operator.sub:
            commands.append(self._create_command(operator.mul, int(-1), dest, line_num))

        return commands

    def translate_code(self) -> TargetCode:
        """
        Translates a block of intermediate code into an equivalent block of assembly language code.
        """

        commands = [self._create_command(operator.eq, var, var, 0) for var in self._live_on_entry] + self._translate_instructions(self._int_code.instructions)
        commands = [command for command in commands if command is not None]

        return TargetCode(commands)