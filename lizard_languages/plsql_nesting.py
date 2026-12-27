"""
The nesting metrics of PL/SQL code. A block ends at its END IF, END LOOP or
END, so a semicolon inside it does not end its level.
"""

from collections import defaultdict

from .code_reader import CodeStateMachine


class PLSQLNesting(CodeStateMachine):
    """One nesting metric of every function in a file."""

    def __init__(self, context, metric):
        super().__init__(context)
        self.metric = metric
        self.last_word = None
        # A CASE is a level of the nesting depth, but not a nested structure.
        case_levels = int(metric == "max_nesting_depth")
        self.blocks = defaultdict(lambda: _OpenBlocks(case_levels))

    def _state_global(self, token):
        if token.isspace():
            return
        word = token.lower()
        if word in _BLOCK_WORDS and self._is_control_word(word):
            function = self.context.current_function
            depth = self.blocks[function].read(word)
            if depth > getattr(function, self.metric):
                setattr(function, self.metric, depth)
        self.last_word = word

    def _is_control_word(self, word):
        if word == "for":
            # OPEN jobs FOR and FOR UPDATE do not start a loop.
            return self.last_word in _STATEMENT_STARTS
        return self.last_word != "$"  # $IF selects code for the compiler


class _OpenBlocks:
    """The open blocks of one function."""

    def __init__(self, case_levels):
        self.case_levels = case_levels
        self.depth = 0
        self.headers = 0  # Levels that wait for their THEN or LOOP
        self.enclosing = []  # The depth and headers to restore at each END

    def read(self, word):
        """Return the depth after the word."""
        if word in _HEADERS:
            self._open_header()
        elif word == "case":
            self.enclosing.append((self.depth, self.headers))
            self.headers = 0
            self.depth += self.case_levels
        elif word == "loop":
            if not self.headers:
                self._open_header()
            self._open_block()
        elif word == "begin" or word == "then" and self.headers:
            self._open_block()
        elif word == ";":
            self.depth -= self.headers
            self.headers = 0
        elif word in _BLOCK_ENDS and self.enclosing:
            self.depth, self.headers = self.enclosing.pop()
        return self.depth

    def _open_header(self):
        self.headers += 1
        self.depth += 1

    def _open_block(self):
        """The block takes over the levels of its header."""
        self.enclosing.append((self.depth - self.headers, 0))
        self.headers = 0


_HEADERS = frozenset(("if", "while", "for"))
_BLOCK_ENDS = frozenset(("end", "end_if", "end_loop", "end_case"))
_BLOCK_WORDS = _HEADERS | _BLOCK_ENDS | frozenset(("then", "loop", "case", "begin", ";"))
_STATEMENT_STARTS = frozenset((";", "begin", "then", "else", "loop", ">"))
