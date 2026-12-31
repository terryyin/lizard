"""
Nesting of IF inside IF in PL/SQL packages.

The nesting metrics close every level at a semicolon, so an IF loses its level
after its first statement. This state counts each IF until its END IF.

SQL*Plus can replace a name after a symbol with any text, such as an END IF or
the start of a comment. The symbol is & unless a script selects another one. So
the state stops at the first symbol before a name that plain PL/SQL does not
explain, and the rest of the file keeps the values of the nesting metrics. It
also stops at text that is not a package or that the tokenizer can misread.
"""

import re

from .code_reader import CodeStateMachine

_METRICS = ("max_nesting_depth", "max_nested_structures")
_STATEMENT_STARTS = (";", "then", "else", "begin", "loop")
_ALLOWED_AFTER = {
    "create": ("or", "package", "editionable", "noneditionable"),
    "replace": ("package", "editionable", "noneditionable", "("),
    "editionable": ("package",),
    "noneditionable": ("package",),
    "%": ("found", "notfound", "isopen", "rowcount", "bulk_rowcount",
          "bulk_exceptions"),
}
_BEFORE_TABLE = {"update": _STATEMENT_STARTS, "into": ("insert", "merge")}
_FOREIGN_SYMBOLS = "$^~!?@\\{}`|[]:_#"
_TYPE_ATTRIBUTES = ("type", "rowtype")
_OPERATORS = (":=", "||", "!=", "^=")
_BEFORE_PARENTHESIS = ("and", "by", "elsif", "if", "in", "into", "not", "on", "or", "return", "using",
                       "values", "when", "where", "while")
_NOT_NAMES = frozenset("""
all alter and any as asc at begin between by case check create cursor declare default desc
distinct drop else elsif end end_case end_if end_loop exception exit false fetch for from
function goto grant group having if in index insert intersect into is like lock loop minus
not null of on or order procedure raise return revoke select share size start subtype table
then to true type union unique update values view when where while with""".split())
# Ordinary text has quotes, brackets, URLs and hyphens inside or before words, and
# a space after a comma, a colon or the + of a hint.
_SUBSTITUTION_IN_TEXT = re.compile(
    r"&|[^\w\s(\"'./-](?=\w)|(?:^|\s)[./-]+(?=\w)|[^\w\s(\"'./,:+-][ \t]+(?=\w)")


class PLSQLOpenIfs(CodeStateMachine):

    def __init__(self, context):
        super().__init__(context)
        self.is_in_doubt = False
        self.words = (";", ";", ";", "/")  # A file begins like the code after a unit.
        self.is_touching = False  # No space or line break before the next word
        self.line = 0
        self.parentheses = 0
        self.blocks = 0
        self.has_value = False  # A value follows := or DEFAULT in this statement.
        self.function = None
        self.open_ifs = 0

    def _state_global(self, token):
        if self.is_in_doubt:
            return
        if not token.strip():
            self.is_touching = False
            return
        word = token.lower()
        line, self.line = self.line, getattr(self.context, "current_line", 0)
        self.is_touching = self.is_touching and line == self.line
        self.is_in_doubt = self._is_misplaced(word) or not self._is_balanced(word)
        self.words = self.words[1:] + (word,)
        self.has_value = word != ";" and (self.has_value or word in (":=", "default"))
        self.is_touching = True
        if self.is_in_doubt:
            return
        if word == "if":
            self._open_if()
        elif word == "then":
            self._raise_metrics()
        elif word == "end_if":
            self.open_ifs -= 1

    def read_comment(self, token, comment):
        # 5//* is a division before a block comment. A carriage return can end
        # a line comment before the tokenizer ends it.
        if (token.startswith("//") or token.startswith("--") and "\r" in comment.rstrip()
                or _is_name(comment[:1] or " ") or _SUBSTITUTION_IN_TEXT.search(comment)):
            self.is_in_doubt = True

    def _open_if(self):
        function = getattr(self.context, "current_function", None)
        if function is not self.function:
            self.function, self.open_ifs = function, 0
        self.open_ifs += 1

    def _raise_metrics(self):
        if not any(getattr(self.function, metric, 0) for metric in _METRICS):
            self.is_in_doubt = True  # The extensions are not loaded.
        for metric in _METRICS:
            # The metric of an extension that is not loaded stays 0.
            if 0 < getattr(self.function, metric, 0) < self.open_ifs:
                setattr(self.function, metric, self.open_ifs)

    def _is_balanced(self, word):
        """The reader ends the function at the END of a CASE or an inner block."""
        if word in ("(", ")"):
            self.parentheses += 1 if word == "(" else -1
        elif word in ("begin", "case"):
            self.blocks += 1
        elif word == "end":
            self.blocks = max(self.blocks - 1, 0)
            return self.blocks == 0
        elif word == "end_case":
            self.blocks -= 1
            return self.blocks > 0
        return self.parentheses == 0 if word == ";" else self.parentheses >= 0

    def _is_misplaced(self, word):
        before, last = self.words[-2:]
        if (before, last) == (";", "/"):
            return word != "create"
        if last == "%" and word in _TYPE_ATTRIBUTES:
            return self.blocks > 0 or self.has_value  # Only a declaration has a type.
        if last in _ALLOWED_AFTER:
            return word not in _ALLOWED_AFTER[last]
        if last in _STATEMENT_STARTS:
            return not (word[0].isalpha() or (last, word) == (";", "/"))
        if word == "if":
            return True
        if last in ("&", "&&"):
            return not (self.is_touching and _is_name(word)
                        and self.words[-3] in _BEFORE_TABLE.get(before, ()))
        if self.words[0][0] == "&":
            return not (self.is_touching and word[0].isalpha())
        if "&" in (before[0], self.words[-3][0]):
            return not (self.is_touching and word == ".")
        if "'" in word or word[0] == '"':
            return self.is_touching and _is_name(last) or _is_text_in_doubt(word)
        if word == "%":
            return last != "sql" and not _is_plain_name(last)
        if word[0] in _FOREIGN_SYMBOLS:
            return word not in _OPERATORS
        return self.is_touching and _is_name(word) and not _can_touch_a_name(before, last)


def _can_touch_a_name(before, last):
    if last == ".":
        return _is_plain_name(before) or before == ")"
    if last == "(":
        return (_is_plain_name(before) or before in _BEFORE_PARENTHESIS
                or not _is_operand(before) and before != ".")
    return last == ":=" and _is_operand(before)


def _is_name(word):
    return word[-1].isalnum() or word[-1] == "_"


def _is_plain_name(word):
    return word[0].isalpha() and word not in _NOT_NAMES and "'" not in word


def _is_operand(word):
    return _is_name(word) or word[-1] in ")'\""


def _is_text_in_doubt(word):
    # The tokenizer can end a q'[...]' string too early.
    text = word[1:]
    return word[0] not in "'\"" or not text or "\\" in text or bool(_SUBSTITUTION_IN_TEXT.search(text))

