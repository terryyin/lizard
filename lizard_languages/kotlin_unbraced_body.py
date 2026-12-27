"""Find where a Kotlin body without braces ends."""

# A label after these belongs to them. Before a statement, it stands alone.
_LABELED = frozenset(('return', 'break', 'continue', 'this', 'super'))


class UnbracedBody:  # pylint: disable=R0902
    """The body of an `if`, an `else` or a loop, read token by token.

    The nested structures extension uses it for these bodies only."""

    def __init__(self, context, is_infix_receiver, breaks_statement_between):
        self._context = context
        self._is_infix_receiver = is_infix_receiver
        self._breaks_statement_between = breaks_statement_between
        self.start()

    def start(self, previous=None):
        """Read the first token of the body next, or go on after `previous`."""
        self._previous = previous
        self._line = self._context.current_line
        self._needs_operand = False
        self._in_label = False
        self._in_type_arguments = False

    def ends_before(self, token):
        """Whether the body ends here, unless a bracket in it is still open."""
        starts_line = self._context.current_line - token.count('\n') != self._line
        ends = (token in (')', ']') or token == ',' and not self._in_type_arguments
                or starts_line and self._line_break_ends_before(token))
        self._read(token)
        return ends

    def _line_break_ends_before(self, token):
        previous = self._previous
        # The text after `${host}` continues a string that is still open.
        return (not self._needs_operand and token != 'else' and getattr(previous, 'literal', previous) is not None
                and self._breaks_statement_between(previous, token))

    def _read(self, token):
        self._line = self._context.current_line
        previous = self._previous
        if self._in_label:
            self._in_label = False
            return
        if token == '@' and previous in _LABELED:
            # `return@map null` is a `return` with a value.
            self._in_label = True
            return
        if token in ('<', '>'):
            self._in_type_arguments = token == '<'
        # In `mask and bits`, only `and` needs another operand.
        self._needs_operand = (token.isidentifier() and not self._needs_operand
                               and self._is_infix_receiver(previous))
        self._previous = token
