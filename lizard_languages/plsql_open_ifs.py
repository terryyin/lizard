"""
Nesting of IF inside IF in PL/SQL packages.

The nesting metrics close every level at a semicolon, so an IF loses its level
after its first statement. This state counts each IF until its END IF.

SQL*Plus can replace &name with any text, such as an END IF, and a script can
define the text or select another symbol. So the state stops at an unexplained
&, at a script command between packages and at code that the tokenizer
misreads. The rest of the file keeps the values of the nesting metrics.
"""

import re

from .code_reader import CodeStateMachine

_METRICS = ("max_nesting_depth", "max_nested_structures")
_PACKAGE_HEADER = ("create", "or", "replace", "editionable", "noneditionable", "package")
# What comes before an IF statement, except a label. SQL also permits a name that
# is spelled if, such as a table alias.
_BEFORE_IF = (";", "begin", "then", "else", "loop")
_SQL_STATEMENTS = ("select", "insert", "update", "delete", "merge")
_SCHEMA_PREFIX = re.compile(r"\w+(?:\.(?:\.(\w+)?)?)?$")
# In this order: a substitution, a backslash that is not an escape in PL/SQL,
# a # in a name, the division in 5//*, a line comment that ends at a carriage
# return, a q'' literal with a form feed or similar as its delimiter and a
# wrapped package, which is encoded and ends without a semicolon.
_IN_DOUBT = re.compile(r"&|\\|^#|^//|^--.*\r(?!$)|^'[^\S \t\r\n]|^wrapped$")


class PLSQLOpenIfs(CodeStateMachine):

    def __init__(self, context):
        super().__init__(context)
        self.words = ("", "")
        self.prefix = ""
        self.is_package = False
        self.sql_words = 0
        self.sql_parens = 0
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
        self._count_sql_words(last, word)
        if last == ";" and word in ("/", "."):
            self.is_package = False
        elif not self.is_package:
            self.is_package = word == "package"
            if word not in _PACKAGE_HEADER:
                self.next(self._state_in_doubt)
        elif word in ("&", "&&") and (
                (self.sql_words, last) == (2, "update")
                or (self.sql_words, before, last) == (3, "insert", "into")):
            self.prefix = ""
            self.next(self._state_schema_prefix)
        elif _IN_DOUBT.search(word) or (last, word) in (("$", "if"), ("if", "$")):
            self.next(self._state_in_doubt)
        elif token == "END_IF" or (last, word) == ("end", "if"):
            self.open_ifs -= 1
        elif word == "if" and not self.sql_words:
            if last in _BEFORE_IF or (before, last) == (">", ">"):
                self._open_if()
        elif word == "then":
            self._raise_metrics()

    def _count_sql_words(self, last, word):
        """A query in a cursor FOR loop ends at its closing parenthesis."""
        if word == ";" or word == "loop" and self.sql_parens < 0:
            self.sql_words = 0
        elif self.sql_words:
            self.sql_words += 1
            self.sql_parens = max(self.sql_parens, 0) + (word == "(") - (word == ")")
        elif word in _SQL_STATEMENTS and last != "$":
            self.sql_words = 1
            self.sql_parens = 0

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
        if self.context.current_function is not self.function:
            self.function, self.open_ifs = self.context.current_function, 0
        self.open_ifs += 1

    def _raise_metrics(self):
        for metric in _METRICS:
            # The metric of an extension that is not loaded stays 0.
            if 0 < getattr(self.function, metric, 0) < self.open_ifs:
                setattr(self.function, metric, self.open_ifs)
