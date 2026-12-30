"""Find where a Kotlin guard such as `if (closed) return port` ends."""

_JUMPS = frozenset(('return', 'throw', 'break', 'continue'))
_NON_OPERANDS = _JUMPS | {'in', 'is', 'as'}  # `return in ports` tests a `return` without a value.
_MEMBER_ACCESS = frozenset(('.', '?.'))
_BEFORE_OPERAND = _MEMBER_ACCESS | {
    'return', 'throw', '=', '==', '!=', '===', '!==', '<', '<=', '>=',
    '+', '-', '*', '/', '%', '&&', '||', '?:'}
_OPERANDS = frozenset((')', ']', 'break', 'continue'))
_LITERAL_STARTS = tuple('"\'0123456789')
_BRACKETS = {'(': 1, '[': 1, ')': -1, ']': -1}


class KotlinGuard:
    """The jump after the condition of an `if` without braces.

    No expression goes on with an `if` directly after a complete operand,
    so such an `if` starts the next statement. After anything else, the
    guard may not be over: `return port or` with an `if` on the next line,
    or `return` in brackets, where a line break does not end it."""

    def __init__(self, stops):
        self._stops = stops  # The tokens that open, start or end a structure.
        self._previous = None
        self._depth = 0
        self._complete = False

    def reads(self, token):
        """Whether this token goes on with the guard. If not, stop reading it."""
        previous = self._previous
        if previous is None:
            if token not in _JUMPS:
                return False
        elif token == '@' or token == previous == '.':
            return False  # The tokens of a range are two dots: `1..if (b) 2 else 3`.
        elif (token in self._stops and token not in _MEMBER_ACCESS
              and not (previous in _MEMBER_ACCESS and token.isalpha())):
            return False
        self._depth += _BRACKETS.get(token, 0)
        self._complete = self._completes_operand(token)
        self._previous = token
        return self._depth >= 0

    def ends_before(self, token):
        """Whether the token that stopped the guard starts the next statement."""
        return token == 'if' and self._complete and not self._depth

    def _completes_operand(self, token):
        if token in _OPERANDS or token.startswith(_LITERAL_STARTS):
            return True
        # Elsewhere, a name can be an infix function or a type after `as`.
        return (self._previous in _BEFORE_OPERAND and token not in _NON_OPERANDS
                and (token.isidentifier() or token.startswith('`')))
