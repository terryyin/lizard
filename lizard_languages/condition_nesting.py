"""Keep the level of an "if" or "while" across the braces in its condition.

Rust blocks and Swift closures can precede the statement body. The body must
own the level, so the condition suspends it at each of those braces.
"""
from .swift_conditions import _brace_is_body

_STARTS = frozenset(('if', 'while'))
_CLOSERS = {')': '(', ']': '[', '}': '{'}
_BRACKETS = frozenset('()[]{}')
_RUST_BLOCK_PREFIX = _STARTS | frozenset((
    'else', '&&', '||', '!', '=', '==', '!=', '<', '<=', '>', '>=',
    '+', '-', '*', '/', '%', '|', '&', '^', ':',
    'unsafe', 'const', 'async', 'loop'))


class _Header:  # pylint: disable=too-few-public-methods
    """A condition that has not reached its body."""

    opener = None
    pattern = False
    match = False
    closing_line = None

    def __init__(self, nested):
        self.nested = nested


class _Group:  # pylint: disable=too-few-public-methods

    def __init__(self, opener, suspends, repeats=False):
        self.opener = opener
        self.suspends = suspends
        self.repeats = repeats


class RustConditionNesting:
    """A brace after an operator, in a pattern or after a match value is part of the condition."""

    # The tokens to read outside a condition. A "}" ends the level of a match guard.
    _reads = _STARTS | {'}'}
    # The tokens to read inside a condition or a group.
    _condition_reads = _STARTS | _BRACKETS | {'let', '=', 'match', ';', '=>'}
    # Whether the next token decides something, whatever it is.
    _pending = False

    def __init__(self, context):
        self.context = context
        self._open = []

    def read(self, tokens):
        previous = None
        reads = self._reads
        condition_reads = self._condition_reads
        opened = self._open
        for token in tokens:
            if not (opened or token in reads) or token == '\n':
                yield token
                continue
            if token not in condition_reads and not self._pending:
                previous = token
                yield token
                continue
            closed = self._read(token, previous)
            previous = token
            yield token
            if closed is not None:
                # The shared depth code has released the levels inside the group.
                self._close(closed)

    def _read(self, token, previous):
        header = self._header()
        if token in _CLOSERS:
            if token == '}':
                self.context.end_statement()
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

    The "while" after a "repeat" body has no body of its own.
    """

    _reads = _STARTS | {'repeat'}
    _condition_reads = _STARTS | _BRACKETS | {'repeat', ';'}
    _repeated = False

    def _read(self, token, previous):
        self._pending = False
        header = self._header()
        if header and header.closing_line is not None:
            if header.closing_line != self.context.current_line or _brace_is_body('if', token):
                self._open.pop()
                self.context.end_statement()
            header.closing_line = None
        repeated, self._repeated = self._repeated, False
        if self._open and self._open[-1].opener == 'repeat':
            self._open.pop()
            if token == '{':
                self._open.append(_Group('{', suspends=False, repeats=True))
                return None
        if token == 'repeat':
            if not getattr(token, 'is_member_name', False):
                self._open.append(_Group('repeat', suspends=False))
                self._pending = True
            return None
        if repeated and token == 'while':
            return None
        return super()._read(token, previous)

    def _in_condition(self, header, previous):
        return True

    def _close(self, group):
        super()._close(group)
        self._repeated = self._pending = group.repeats
        header = self._header()
        if header and group.opener == '{':
            header.closing_line = self.context.current_line
            self._pending = True

    def _read_condition(self, header, token):
        if token == ';':
            self._open.pop()
