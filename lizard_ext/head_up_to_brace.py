"""Find where the head of a structure without parentheses ends."""


class HeadUpToBrace:
    """Finds the brace of the body after the head of a Go structure.

    The other braces of the head are inside brackets, or belong to an
    explicit type or to its literal, which the Go reader marks.
    """

    _DEPTH = {'(': 1, '[': 1, '{': 1, ')': -1, ']': -1, '}': -1}

    def __init__(self, function):
        self._function = function
        self._depth = 0
        self._last_token = None

    def opens_function_literal(self, token, function):
        """The body of a literal has structures of its own, as in
        "if err := walk(func() { ... }); err != nil {"."""
        if (token != '{' or function is self._function
                or self._last_token in ('struct', 'interface')):
            return False
        self._last_token = '}'
        return True

    def is_outside_brackets(self):
        return self._depth == 0

    def ends_with(self, token):
        last_token, self._last_token = self._last_token, token
        if (token == '{' and self._depth == 0
                and last_token not in ('struct', 'interface')
                and not getattr(token, 'is_header_brace', False)):
            return True
        self._depth += self._DEPTH.get(token, 0)
        return False
