"""Keep the level of an "if" or "while" across the braces in its condition.

Rust blocks and Swift closures can precede the statement body. The body must
own the level, so the condition suspends it at each of those braces.
"""
from .swift_conditions import _EXPRESSION_CONTINUATIONS, _brace_is_body

_STARTS = frozenset(('if', 'while'))
_CLOSERS = {')': '(', ']': '[', '}': '{'}
_RUST_BLOCK_PREFIX = _STARTS | frozenset((
    'else', '&&', '||', '!', '=', '==', '!=', '<', '<=', '>', '>=',
    '+', '-', '*', '/', '%', '|', '&', '^', ':',
    'unsafe', 'const', 'async', 'loop'))
_SWIFT_TAIL_PREFIX = _EXPRESSION_CONTINUATIONS | {'while', 'as', 'is', 'try', 'await'}
_SWIFT_STATEMENT_STARTS = frozenset((
    'if', 'while', 'repeat', 'let', 'var', 'guard', 'switch', 'return', 'throw',
    'for', 'do', 'defer', 'break', 'continue'))


class _Header:  # pylint: disable=too-few-public-methods
    """A condition that has not reached its body."""

    opener = None
    pattern = False
    match = False
    closing_line = None
    tail_line = None    # the last line read of a "while" after a Swift "repeat" body

    def __init__(self, nested):
        self.nested = nested


class _Group:  # pylint: disable=too-few-public-methods

    repeats = False

    def __init__(self, opener, suspends):
        self.opener = opener
        self.suspends = suspends


class RustConditionNesting:
    """A brace after an operator, in a pattern or after a match value is part of the condition."""

    _starts = _STARTS

    def __init__(self, context):
        self.context = context
        self._open = []

    def read(self, tokens):
        previous = None
        starts = self._starts
        for token in tokens:
            if token == '\n' or not self._open and token not in starts:
                closed = None
            else:
                closed = self._read(token, previous)
            if token != '\n':
                previous = token
            yield token
            if closed is not None:
                # The shared depth code has released the levels inside the group.
                self._close(closed)

    def _read(self, token, previous):
        header = self._header()
        if token in _CLOSERS:
            return self._pop_group(_CLOSERS[token])
        if token in _STARTS and not getattr(token, 'is_member_name', False):
            if header:
                self.context.open_expression(None)
            self._open.append(_Header(nested=header is not None))
        elif token in ('(', '['):
            self._open_group(token)
        elif token == '{':
            self._open_brace(header, previous)
        elif header:
            self._read_condition(header, token)
        return None

    def _header(self):
        return self._open[-1] if self._open and self._open[-1].opener is None else None

    def _open_group(self, opener):
        self.context.open_expression(None)
        self._open.append(_Group(opener, suspends=True))

    def _open_brace(self, header, previous):
        if header is None:
            self._open.append(_Group('{', suspends=False))
        elif self._in_condition(header, previous):
            self._open_group('{')
        else:
            self._open.pop()
            if self._open:
                self._open.append(_Group('{', suspends=header.nested))

    def _pop_group(self, opener):
        while self._header() or opener == '{' and self._open and self._open[-1].opener != '{':
            self._open.pop()
        if self._open and self._open[-1].opener == opener:
            return self._open.pop()
        return None

    def _close(self, group):
        if group.suspends:
            self.context.close_expression()

    def _in_condition(self, header, previous):
        if header.match:
            header.match = False
            return True
        return header.pattern or previous in _RUST_BLOCK_PREFIX

    def _read_condition(self, header, token):
        if token == 'let':
            header.pattern = True
        elif token == '=':
            header.pattern = False
        elif token == 'match':
            header.match = True
        elif token in (';', '=>'):
            self._open.pop()


class SwiftConditionNesting(RustConditionNesting):
    """The token after a closing brace tells a trailing closure from the body.

    A "repeat" body owns a level. The "while" after it has no body, so its
    level ends with the expression.
    """

    _starts = _STARTS | {'repeat'}
    _repeated = False

    def _read(self, token, previous):
        header = self._header()
        if header and self._ends_condition(header, token, previous):
            self._open.pop()
            self.context.end_statement()
        if self._open and self._open[-1].opener == 'repeat':
            self._open.pop()
            if token == '{':
                self.context.open_level()
                body = _Group('{', suspends=False)
                body.repeats = True
                self._open.append(body)
                return None
        if token == 'repeat':
            if not getattr(token, 'is_member_name', False):
                self._open.append(_Group('repeat', suspends=False))
            return None
        closed = super()._read(token, previous)
        if token == 'while' and self._repeated and previous == '}':
            self._open[-1].tail_line = self.context.current_line
        self._repeated = False
        return closed

    def _ends_condition(self, header, token, previous):
        line = self.context.current_line
        if header.tail_line is not None:
            starts_statement = token in _SWIFT_STATEMENT_STARTS and not getattr(token, 'is_member_name', False)
            # A comma at the depth of the condition can separate generic arguments.
            ends = token in (';', '}', ')', ']') or line != header.tail_line and (
                starts_statement or previous not in _SWIFT_TAIL_PREFIX and token not in ('.', '>', ','))
            header.tail_line = line
            return ends
        closing_line, header.closing_line = header.closing_line, None
        return closing_line is not None and (closing_line != line or _brace_is_body('if', token))

    def _in_condition(self, header, previous):
        return True

    def _close(self, group):
        super()._close(group)
        self._repeated = group.repeats
        header = self._header()
        if header and group.opener == '{':
            if header.tail_line is None:
                header.closing_line = self.context.current_line
            else:
                header.tail_line = self.context.current_line

    def _read_condition(self, header, token):
        if token == ';':
            self._open.pop()
