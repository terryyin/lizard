'''
Statement ends and indented blocks of Scala, for the nesting extensions
'''
from .scala_states import (
    LeadingInfixName, CONDITION_KEYWORDS, CONTINUES_AT_LINE_END, CONTINUES_FROM_LINE_START)

_CLOSERS = frozenset(')]}')
# The lines of `cases` have the indentation of the `match` before them.
# A `head` has the condition or the generators of a structure.
_BLOCKS = ('block', 'cases', 'head')
_STATEMENT_GROUPS = ('{',) + _BLOCKS
# An indented block can start after these, at a line end.
_BLOCK_OPENERS = frozenset((
    'then', 'else', 'do', 'yield', 'try', 'catch', 'finally', 'match', 'with', '=>', '?=>', '=', ':'))
_CONTINUES = CONTINUES_FROM_LINE_START | {'then', 'do'}


class _Group:  # pylint: disable=R0903
    """An open bracket or indented block, and the indentation of its lines.
    None: no line has started in it yet."""

    __slots__ = ('kind', 'indent', 'is_head', 'function')

    def __init__(self, kind, indent, is_head=False, function=None):
        self.kind = kind
        self.indent = indent
        self.is_head = is_head
        self.function = function


class Layout:
    """Finds the `;`, `{` and `}` that a Scala source implies by its lines.

    read(tokens) passes each token on, in order. While a token is passed
    on, before_token tells whether the source implies marks before it, and
    in_file holds them, such as `;}` where an indented block ends. The
    function of a block can end before its last line: in_function leaves
    out the marks of a function that has ended. Only in_function has the
    marks of an indented head, which starts with `(`."""

    def __init__(self, context, lines):
        self.before_token = False
        self.in_file = self.in_function = ''
        self._context = context
        self._lines = lines
        self._line = 0
        self._previous = '{'
        self._groups = [_Group('{', None)]
        self._head = False      # the head of a structure comes next
        self._waits = False     # the head of a structure has ended
        self._in_extension = False  # the last statement started with `extension`

    def read(self, tokens):
        for token in tokens:
            self.before_token = False
            self.in_file = self.in_function = ''
            if (self._context.current_line != self._line
                    and self._context.current_line - token.count('\n') != self._line):
                self._start_line(token)
            if token in _CLOSERS:
                self._close_blocks()
                if token == '}':
                    self._imply(';')
            self._read(token)
            self._previous = token
            self._line = self._context.current_line
            yield token

    def _start_line(self, token):
        indent = self._lines.indent
        while self._ends_block(token, indent):
            self._close_block()
            self._previous = '}'
        group = self._groups[-1]
        if token == 'case' and indent == group.indent and self._previous in ('match', 'catch'):
            self._open_block(indent, 'cases')
        elif group.indent is None and self._previous == '{':
            group.indent = indent
        elif (group.indent is None or indent > group.indent) and self._opens_block(token):
            self._open_block(indent, 'head' if self._head else 'block')
        else:
            if group.indent is None:
                # Code follows the brace on its line.
                group.indent = indent
            if group.kind in _STATEMENT_GROUPS and indent <= group.indent and self._starts_statement(token):
                self._imply(';')
        if self._groups[-1].kind in _STATEMENT_GROUPS:
            self._in_extension = token == 'extension'

    def _ends_block(self, token, indent):
        group = self._groups[-1]
        return group.kind in _BLOCKS and (
            indent < group.indent or group.kind == 'cases' and indent == group.indent and token != 'case')

    def _opens_block(self, token):
        return (self._waits and token not in ('&&', '||') or self._head or self._previous in _BLOCK_OPENERS
                or self._in_extension and self._groups[-1].kind in _STATEMENT_GROUPS)

    def _starts_statement(self, token):
        # An empty case can come before the next one.
        return token == 'case' or not (
            self._waits or self._head or self._previous in CONTINUES_AT_LINE_END
            or token in _CONTINUES or isinstance(token, LeadingInfixName) or token[0] in '&|*/%<>=^:#\\'
            or len(token) > 1 and token[0] in '+-!')

    def _open_block(self, indent, kind='block'):
        self._groups.append(_Group(kind, indent, function=self._context.current_function))
        self._imply('{')

    def _close_blocks(self):
        while self._groups[-1].kind in _BLOCKS:
            self._close_block()

    def _close_block(self):
        self._imply(';}', self._groups[-1].function)
        self._groups.pop()

    def _imply(self, marks, function=None):
        self.before_token = True
        if self._groups[-1].kind == 'head':
            # The statements of a head do not end its structure.
            marks = marks.replace('{', '(')
        else:
            self.in_file += marks
        if function is None or function is self._context.current_function:
            self.in_function += marks

    def _read(self, token):
        self._waits = False
        if token in ('(', '[', '{'):
            self._groups.append(_Group(token, None, self._head))
        elif token in _CLOSERS and len(self._groups) > 1:
            self._waits = self._groups.pop().is_head
        self._head = token in CONDITION_KEYWORDS and self._previous != 'end'
