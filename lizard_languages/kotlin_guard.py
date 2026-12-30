"""Find where a Kotlin guard such as `if (closed) return port` ends."""

_JUMPS = frozenset(('return', 'throw', 'break', 'continue'))
_MEMBER_ACCESS = frozenset(('.', '?.'))
_BEFORE_OPERAND = _MEMBER_ACCESS | {
    'return', 'throw', '=', '==', '!=', '===', '!==', '<', '<=', '>=',
    '+', '-', '*', '/', '%', '&&', '||', '?:', '..', '..<'}
_OPERANDS = frozenset((')', ']', 'break', 'continue'))
_BRACKETS = {'(': 1, '[': 1, ')': -1, ']': -1}


class KotlinGuard:
    """The jump after the condition of an `if` without braces.

    No expression goes on with an `if` directly after a complete operand,
    so such an `if` starts the next statement. After anything else, as in
    `return port or` with an `if` on the next line, the guard is not over."""

    def __init__(self, reader, stops):
        self._reader = reader
        self._stops = stops  # The tokens that open, start or end a structure.
        self._previous = None
        self._line = 0
        self._depth = 0
        self._complete = False

    def reads(self, token):
        """Whether this token goes on with the guard. If not, stop reading it."""
        previous = self._previous
        if previous is None:
            if token not in _JUMPS:
                return False
        elif token == '@' or (token in self._stops and token not in _MEMBER_ACCESS
                              and previous not in _MEMBER_ACCESS):
            return False
        self._depth += _BRACKETS.get(token, 0)
        self._complete = self._completes_operand(token)
        self._previous = token
        self._line = self._reader.context.current_line
        return self._depth >= 0

    def ends_before(self, token):
        """Whether the token that stopped the guard starts the next statement."""
        if token != 'if' or self._depth:
            return False
        if self._previous == 'return':  # Its value starts on the same line.
            return (self._reader.context.current_line != self._line
                    and self._reader.starts_statement(token, self._line))
        return self._complete

    def _completes_operand(self, token):
        if token in _OPERANDS or token[0] in '"\'0123456789':
            return True
        # Elsewhere, a name can be an infix function or a type after `as`.
        return (self._previous in _BEFORE_OPERAND and token not in _JUMPS
                and (token.isidentifier() or token[0] == '`'))
