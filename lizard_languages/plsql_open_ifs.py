"""
Nesting of IF inside IF in PL/SQL packages.

The nesting metrics close every level at a semicolon, so an IF loses its level
after its first statement. This state counts each IF until its END IF.

SQL*Plus can replace &name with any text, such as an END IF, and a script can
select another symbol than &. The state stops there, and at code that the
tokenizer misreads. The rest of the file keeps the values of the metrics.
"""

import re

from .code_reader import CodeStateMachine

_METRICS = ("max_nesting_depth", "max_nested_structures")
_SCHEMA_PREFIX = re.compile(r"\w+(?:\.(?:\.(\w+)?)?)?$")
# In this order: a substitution, a setting of SQL*Plus, a backslash that is not
# an escape in PL/SQL, a # in a name, the division in 5//* and a line comment
# that ends at a carriage return.
_IN_DOUBT = re.compile(r"&|\bdef(?:i|in|ine)?\b|\\|^#|^//|^--.*\r(?!$)", re.I)


class PLSQLOpenIfs(CodeStateMachine):

    def __init__(self, context):
        super().__init__(context)
        self.words = ("", "")
        self.prefix = ""
        self.is_package = False
        self.has_condition = False
        self.function = None
        self.open_ifs = 0

    def read_comment(self, token):
        if _IN_DOUBT.search(token):
            self.next(self._state_in_doubt)

    def _state_global(self, token):
        word = token.lower()
        if not word.strip():
            return
        before, last = self.words
        self.words = (last, word)
        if word in ("&", "&&") and (
                last == "update" and before != "for" or (before, last) == ("insert", "into")):
            self.prefix = ""
            self.next(self._state_schema_prefix)
        elif _IN_DOUBT.search(word) or (last, word) in (("$", "if"), ("if", "$")):
            self.next(self._state_in_doubt)
        elif (last, word) == ("package", "body"):
            self.is_package = True
        elif word == "end_if":
            self.open_ifs -= 1
        elif word in ("if", ";"):
            self.has_condition = word == "if"
        elif word == "then" and self.has_condition and self.is_package:
            self.has_condition = False
            self._open_if()

    def _state_schema_prefix(self, token):
        """Read the rest of &owner..table"""
        self.prefix += token
        match = _SCHEMA_PREFIX.match(self.prefix)
        if not match:
            self.next(self._state_in_doubt)
        elif match.group(1):
            self.next(self._state_global)

    def _state_in_doubt(self, _):
        pass

    def _open_if(self):
        function = self.context.current_function
        if function is not self.function:
            self.function, self.open_ifs = function, 0
        self.open_ifs += 1
        for metric in _METRICS:
            # The metric of an extension that is not loaded stays 0.
            if 0 < getattr(function, metric, 0) < self.open_ifs:
                setattr(function, metric, self.open_ifs)
