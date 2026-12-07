import operator
import re

OPERATORS = {
    '+': operator.add, 
    '-': operator.sub, 
    '*': operator.mul, 
    '/': operator.truediv
    }

SPECIAL = ['\n', ',', '=', '+', '-', '*', '/']

class Token:
    def __init__(self, string: str):
        self.alias = string
        self.type = None
        self.operator = None
        self.name = None
        self.value = None

        match self.alias:
            case "\n":
                self.type = "NEWLINE"
            case ",":
                self.type = "COMMA"
            case "=":
                self.type = "EQ"
            case s if s.lower() == "live:":
                self.type = "LIVE"
            case s if s.isnumeric():
                self.type = "LIT"
                self.value = int(self.alias)
            case s if self._is_variable(s):
                self.type = "VAR"
                self.name = self.alias
            case s if s in OPERATORS:
                self.type = "OP"
                self.operator = OPERATORS[s]
    
    def __str__(self):
        return f"{self.alias}"

    def __repr__(self):
        return f"{self.alias} (type={self.type})"
        
    def _is_variable(self, string: str) -> bool:
        if string != 't' and len(string) == 1 and string.isalpha() and string.islower():
            return True
        
        if string[0] == 't' and string[1:].isnumeric():
            return True
        
        return False

    def is_src(self) -> bool:
        return self.type in ("VAR", "LIT")
    
class Scanner:
    def __init__(self, file):
        strings = self._scan_file(file)
        self.tokens = self._generate_tokens(strings)

    def _scan_file(self, file) -> list[str]:
        """
        Returns file contents as strings separated by characters in SPECIAL. 
        Special characters are separated into their own strings.
        """

        escape_special = [re.escape(d) for d in SPECIAL]    # escapes special characters
        pattern = rf"({'|'.join(escape_special)}|[^{''.join(escape_special)}\s]+)"  # matches single special char or continuous string of regular chars.
        
        return re.findall(pattern, file.read())

    def _generate_tokens(self, strings: list[str]) -> list[Token]:
        """
        Generates a list of token objects from a given list of strings.
        """
        
        if len(strings) == 0:
            return []

        token = Token(strings[0])

        if not token.type:
            raise Exception(f"Error: Invalid Token '{token.alias}'")
        
        return [token] + self._generate_tokens(strings[1:])