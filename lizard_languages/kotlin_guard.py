"""Find where a Kotlin guard such as `if (closed) return port` ends."""

import re

_JUMPS = frozenset(('return', 'throw', 'break', 'continue'))
# These are never names. `return in ports` tests a `return` without a value.
_KEYWORDS = _JUMPS | {'in', 'is', 'as', 'if', 'else', 'for', 'while', 'do', 'try', 'when'}
_MEMBER_ACCESS = frozenset(('.', '?.'))
_BEFORE_OPERAND = _MEMBER_ACCESS | {
    'return', 'throw', '=', '==', '!=', '===', '!==', '<', '<=', '>=',
    '+', '-', '*', '/', '%', '&&', '||', '?:'}
_OPERANDS = frozenset((')', ']', 'break', 'continue'))
_QUOTES = ('"', "'")
# The tokenizer keeps `1or` as one token.
_NUMBER = re.compile(r'0[xX][\da-fA-F_]+[uU]?L?|\d[\d_]*(?:[eE]\d+)?[fFuU]?L?')
_BRACKETS = {'(': 1, '[': 1, ')': -1, ']': -1}


class KotlinGuard:
    """The jump after the condition of an `if` without braces.

    No expression goes on with an `if` directly after a complete operand,
    so such an `if` on a later line starts the next statement. After
    anything else, the guard may not be over: `return port or` with an
    `if` on the next line, or `return` in brackets, where a line break
    does not end it."""

    def __init__(self, context, stops):
        self._context = context
        self._stops = stops  # The tokens that open, start or end a structure.
        self._previous = None
        self._line = 0
        self._depth = 0
        self._complete = False

    def reads(self, token):
        """Whether this token goes on with the guard. If not, stop reading it."""
        if self._previous is None:
            if token not in _JUMPS:
                return False
        elif token == '@':
            return False
        elif self._previous in _MEMBER_ACCESS and token.isalpha():
            if token in _KEYWORDS:  # The end of `1..if (b) 2` is unknown.
                self._depth = float('inf')
        elif token in self._stops and token not in _MEMBER_ACCESS:
            return False
        self._depth += _BRACKETS.get(token, 0)
        self._complete = self._completes_operand(token)
        self._previous = token
        self._line = self._context.current_line
        return self._depth >= 0

    def ends_before(self, token):
        """Whether the token that stopped the guard starts the next statement."""
        return (token == 'if' and self._complete and not self._depth
                and self._context.current_line != self._line)

    def _completes_operand(self, token):
        if token in _OPERANDS or token.startswith(_QUOTES) or _NUMBER.fullmatch(token):
            return True
        # Elsewhere, a name can be an infix function or a type after `as`.
        return (self._previous in _BEFORE_OPERAND and token not in _KEYWORDS
                and (token.isidentifier() or token.startswith('`')))
