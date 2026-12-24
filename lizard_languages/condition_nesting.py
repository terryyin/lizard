"""Keep the level of an "if" or "while" across the braces in its condition.

Rust blocks and Swift closures can precede the statement body. The body must
own the level, so the condition suspends it at each of those braces.
"""
from .swift_conditions import _EXPRESSION_CONTINUATIONS, _brace_is_body

_STARTS = frozenset(('if', 'while'))
_CLOSERS = {')': '(', ']': '[', '}': '{'}
_BRACKETS = frozenset('()[]{}')
_RUST_BLOCK_PREFIX = _STARTS | frozenset((
    'else', '&&', '||', '!', '=', '==', '!=', '<', '<=', '>', '>=',
    '+', '-', '*', '/', '%', '|', '&', '^', ':',
    'unsafe', 'const', 'async', 'loop'))
_SWIFT_OPERATORS = _EXPRESSION_CONTINUATIONS | {'&', '|', '^', '~', '===', '!==', ':', 'as', 'as?', 'as!', 'is'}
_SWIFT_TAIL_PREFIX = _SWIFT_OPERATORS | {'while', 'try', 'try!', 'try?', 'await'}
# At the start of a line, an infix operator or a trailing closure continues the expression.
_SWIFT_INFIX = _SWIFT_OPERATORS - {'(', '[', '!'}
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

    def __init__(self, opener, suspends, repeats=False):
        self.opener = opener
        self.suspends = suspends
        self.repeats = repeats


_EXPRESSION_GROUPS = {opener: _Group(opener, suspends=True) for opener in '([{'}
_REPEAT = _Group('repeat', suspends=False)
_REPEAT_BODY = _Group('{', suspends=False, repeats=True)
_BLOCK = _Group('{', suspends=False)


class _EveryToken:  # pylint: disable=too-few-public-methods

    def __contains__(self, token):
        return True


_EVERY_TOKEN = _EveryToken()


class RustConditionNesting:
    """A brace after an operator, in a pattern or after a match value is part of the condition."""

    # The tokens to read outside a condition. A "}" ends the level of a match guard.
    reads = _STARTS | {'}'}
    # The tokens to read inside a condition or a group.
    _condition_reads = _STARTS | _BRACKETS | {'let', '=', 'match', ';', '=>'}
    # Whether _read_pending needs the next token, whatever it is.
    _pending = False

    def __init__(self, context, depth_tokens):
        self.context = context
        self._outside = depth_tokens | self.reads
        self._inside = depth_tokens | self._condition_reads | {'\n'}
        self.opened = []
        # The group that the current token closes.
        self.closing = None

    def before_token(self, token, previous):
        """Read the token before the shared depth code. Return the tokens to read next.

        Outside a condition, only the tokens in "reads" need this.
        """
        if token == '}' and not self.opened:
            self.context.end_statement()
            return self._outside
        if token in self._condition_reads or self._pending:
            if not (self._pending and self._read_pending(token, previous)):
                self.closing = self._read(token, previous)
        return self.next_tokens()

    def after_closing(self):
        """Close the group after the shared depth code has released the levels inside it."""
        group, self.closing = self.closing, None
        self._close(group)
        return self.next_tokens()

    def next_tokens(self):
        """Return the tokens that the shared depth code cannot skip."""
        if not self.opened:
            return self._outside
        return _EVERY_TOKEN if self._pending else self._inside

    def _read_pending(self, token, previous):
        """Return whether the token has no other meaning."""
        raise NotImplementedError

    def _read(self, token, previous):
        if token in _CLOSERS:
            if token == '}':
                self.context.end_statement()
            return self._pop_group(_CLOSERS[token])
        if token in ('(', '['):
            self._open_group(token)
            return None
        header = self._header()
        if token in _STARTS and not getattr(token, 'is_member_name', False):
            if header:
                self.context.open_expression(None)
            self.opened.append(_Header(nested=header is not None))
        elif token == '{':
            self._open_brace(header, previous)
        else:
            self._read_word(header, token)
        return None

    def _header(self):
        return self.opened[-1] if self.opened and self.opened[-1].opener is None else None

    def _open_group(self, opener):
        self.context.open_expression(None)
        self.opened.append(_EXPRESSION_GROUPS[opener])

    def _open_brace(self, header, previous):
        if header is None:
            self.opened.append(_BLOCK)
        elif self._in_condition(header, previous):
            self._open_group('{')
        else:
            self.opened.pop()
            if self.opened:
                self.opened.append(_Group('{', suspends=header.nested))

    def _pop_group(self, opener):
        opened = self.opened
        while opened and opened[-1].opener != opener and (opened[-1].opener is None or opener == '{'):
            opened.pop()
        if opened and opened[-1].opener == opener:
            return opened.pop()
        return None

    def _close(self, group):
        if group.suspends:
            self.context.close_expression()

    def _in_condition(self, header, previous):
        if header.match:
            header.match = False
            return True
        return header.pattern or previous in _RUST_BLOCK_PREFIX

    def _read_word(self, header, token):
        if header is None:
            return
        if token == 'let':
            header.pattern = True
        elif token == '=':
            header.pattern = False
        elif token == 'match':
            header.match = True
        elif token in (';', '=>'):
            self.opened.pop()


class SwiftConditionNesting(RustConditionNesting):
    """The token after a closing brace tells a trailing closure from the body.

    A "repeat" body owns a level. The "while" after it has no body, so its
    level ends with the expression.
    """

    reads = _STARTS | {'repeat'}
    _condition_reads = _STARTS | _BRACKETS | {'repeat', ';'}
    _repeated = False

    def _read_pending(self, token, previous):
        self._pending = False
        header = self._header()
        if header and self._ends_condition(header, token, previous):
            self.opened.pop()
            self.context.end_statement()
        repeated, self._repeated = self._repeated, False
        if self.opened and self.opened[-1] is _REPEAT:
            self.opened.pop()
            if token == '{':
                self.context.open_level()
                self.opened.append(_REPEAT_BODY)
                return True
        if repeated and token == 'while':
            self._read(token, previous)
            self.opened[-1].tail_line = self.context.current_line
            self._pending = True
            return True
        return False

    def _ends_condition(self, header, token, previous):
        line = self.context.current_line
        if header.tail_line is not None:
            starts_statement = token in _SWIFT_STATEMENT_STARTS and not getattr(token, 'is_member_name', False)
            # A comma at the depth of the condition can separate generic arguments.
            ends = token in (';', '}', ')', ']') or line != header.tail_line and (
                starts_statement or previous not in _SWIFT_TAIL_PREFIX and token not in _SWIFT_INFIX)
            header.tail_line = line
            self._pending = not ends
            return ends
        closing_line, header.closing_line = header.closing_line, None
        return closing_line is not None and (closing_line != line or _brace_is_body('if', token))

    def _in_condition(self, header, previous):
        return True

    def _close(self, group):
        super()._close(group)
        closes_brace = group.opener == '{'
        if closes_brace:
            self._repeated = self._pending = group.repeats
        header = self._header()
        if not header:
            return
        if header.tail_line is not None:
            self._pending = True
            if closes_brace:
                header.tail_line = self.context.current_line
        elif closes_brace:
            self._pending = True
            header.closing_line = self.context.current_line

    def _read_word(self, header, token):
        if token == 'repeat':
            if not getattr(token, 'is_member_name', False):
                self.opened.append(_REPEAT)
                self._pending = True
        elif token == ';' and header:
            self.opened.pop()
