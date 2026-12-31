"""
Nesting of IF inside IF in PL/SQL packages.

The nesting metrics close every level at a semicolon, so an IF loses its level
after its first statement. This state counts each IF until its END IF.

SQL*Plus can replace &name with any text, such as an END IF, and a script can
define the text or select another symbol. So the state stops at an &, where a
script command can start and at code that the tokenizer misreads. The rest of
the file keeps the values of the nesting metrics.
"""

import re

from .code_reader import CodeStateMachine

_METRICS = ("max_nesting_depth", "max_nested_structures")
_PACKAGE_HEADER = ("create", "or", "replace", "editionable", "noneditionable", "package")
# What comes before an IF statement; the > ends a label. SQL also permits a name
# that is spelled if, such as a table alias.
_BEFORE_IF = (";", "begin", "then", "else", "loop", ">")
_SQL_STATEMENTS = ("select", "insert", "update", "delete", "merge")
# In this order: a substitution, a backslash that is not an escape in PL/SQL,
# a # in a name, the division in 5//*, a line comment that ends at a carriage
# return, a q'' literal with a form feed or similar as its delimiter and a line in
# a comment or string that SQL*Plus reads itself: it starts with # or @, or is a
# lone . or /
_IN_DOUBT = re.compile(r"&|\\|^#|^//|^--.*\r(?!$)|^'[^\S \t\r\n]"
                       r"|[\r\n][^\S\r\n]*(?:[#@]|[./][^\S\r\n]*[\r\n])")


class PLSQLOpenIfs(CodeStateMachine):

    def __init__(self, context):
        super().__init__(context)
        self.last = ""
        self.line = 0
        self.is_lone = False  # The last token is a . or / that starts a line.
        self.is_package = False
        self.is_sql = False
        self.sql_parens = 0
        self.function = None
        self.open_ifs = 0

    def read_comment(self, token):
        if _IN_DOUBT.search(token):
            self.next(self._state_in_doubt)

    def _state_global(self, token):
        word = token.lower()
        if not word.strip():
            if "\r" in word:
                self.line = 0  # Lizard does not count this line.
            return
        line, self.line = self.line, getattr(self.context, "current_line", 0)
        starts_line = self.line != line
        is_command = starts_line and (self.is_lone or word[0] == "@")
        self.is_lone = starts_line and word in ("/", ".")
        last, self.last = self.last, word
        self._follow_sql(word)
        if last == ";" and word == "/":
            self.is_package = False
            self.open_ifs = 0  # The input can end inside an IF.
        elif not self.is_package:
            self.is_package = word == "package"
            if word not in _PACKAGE_HEADER:
                self.next(self._state_in_doubt)
        elif is_command or _IN_DOUBT.search(word) or (last, word) in (("$", "if"), ("if", "$")):
            self.next(self._state_in_doubt)
        elif token == "END_IF" or (last, word) == ("end", "if"):
            self.open_ifs -= 1
        elif word == "if" and last in _BEFORE_IF and not self.is_sql:
            self._open_if()
        elif word == "then":
            self._raise_metrics()

    def _follow_sql(self, word):
        """A query in a cursor FOR loop ends at its closing parenthesis."""
        if word == ";" or word == "loop" and self.sql_parens < 0:
            self.is_sql = False
        elif self.is_sql:
            self.sql_parens = max(self.sql_parens, 0) + (word == "(") - (word == ")")
        elif word in _SQL_STATEMENTS:
            self.is_sql = True
            self.sql_parens = 0

    def _state_in_doubt(self, _):
        pass

    def _open_if(self):
        if self.context.current_function is not self.function:
            self.function, self.open_ifs = self.context.current_function, 0
        self.open_ifs += 1

    def _raise_metrics(self):
        for metric in _METRICS:
            # The metric of an extension that is not loaded stays 0.
            if 0 < getattr(self.function, metric, 0) < self.open_ifs:
                setattr(self.function, metric, self.open_ifs)
