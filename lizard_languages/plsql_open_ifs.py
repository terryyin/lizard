"""
Nesting of IF inside IF in PL/SQL package body files.

The nesting metrics close every level at a semicolon, so an IF loses its level
after its first statement. This state counts each IF until its END IF.

SQL*Plus can replace a name with other text, such as an IF or an END IF. A file
that is not plain PL/SQL, or that the tokenizer can misread, keeps the values
of the nesting metrics.
"""

from collections import Counter

from .code_reader import CodeStateMachine

_METRICS = ("max_nesting_depth", "max_nested_structures")
_STATEMENT_STARTS = (";", "then", "else", "begin", "loop")
_ALLOWED_AFTER = {
    "create": ("or", "package"),
    "replace": ("package", "("),
    "%": ("type", "rowtype", "found", "notfound", "isopen", "rowcount",
          "bulk_rowcount", "bulk_exceptions"),
}
_FOREIGN_SYMBOLS = "$^~!?@\\{}`|[]:_"
_OPERATORS = (":=", "||", "!=", "^=")
_IN_DOUBT = float("inf")


class PLSQLOpenIfs(CodeStateMachine):

    def __init__(self, context):
        super().__init__(context)
        self.open_ifs = Counter()
        self.deepest = Counter()
        self.is_file_in_doubt = False
        self.words = ("", ";", "/")  # A file begins like the code after a unit.
        self.line = 0
        self.function = None

    def _state_global(self, token):
        if self.is_file_in_doubt or token.isspace():
            return
        word = token.lower()
        self.words = self.words[1:] + (word,)
        function, self.function = self.function, self.context.current_function
        line, self.line = self.line, self.context.current_line
        if self._is_in_doubt(begins_line=line != self.line):
            self.is_file_in_doubt = True
        elif self.words[1] == "end" and self.function is not function:
            self.open_ifs[self.function] = _IN_DOUBT  # A CASE can end a function.
        elif word in ("if", "end_if"):
            self.open_ifs[self.function] += 1 if word == "if" else -1
            self.deepest[self.function] = max(
                self.deepest[self.function], self.open_ifs[self.function])

    def _is_in_doubt(self, begins_line):
        before_last, last, word = self.words
        begins_statement = last in _STATEMENT_STARTS
        if word == "if":
            return not (begins_line and begins_statement)
        if (before_last, last) == (";", "/"):
            return word != "create"
        if last in _ALLOWED_AFTER:
            return word not in _ALLOWED_AFTER[last]
        if begins_statement and not (word[0].isalnum() or word[0] == "'"):
            return (last, word) != (";", "/")
        is_incomplete_quote = last in ("q", "nq") and word[0] == "'"
        return is_incomplete_quote or _is_foreign(word)

    def statemachine_before_return(self):
        if self.is_file_in_doubt or not self.context.fileinfo.filename.lower().endswith(".pkb"):
            return
        for function, depth in self.deepest.items():
            for metric in _METRICS:
                # The metric of an extension that is not loaded stays 0.
                if self.open_ifs[function] == 0 < getattr(function, metric, 0) < depth:
                    setattr(function, metric, depth)


def _is_foreign(word):
    is_misread = word[0] == "#" or word[0] in "'\"" and (
        len(word) == 1 or "\\" + word[0] in word)
    return is_misread or word[0] in _FOREIGN_SYMBOLS and word not in _OPERATORS
