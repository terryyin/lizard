"""Find where a Kotlin body without braces ends."""

from .kotlin_expression_body import _type_token

# A label after these belongs to them. Before a statement, it stands alone.
_LABELED = frozenset(('return', 'break', 'continue', 'this', 'super'))
# The reader's shared rule for line breaks does not know these.
_CONTINUES_AT_LINE_END = frozenset(('!', '::', '*=', '/=', '%=', 'when'))
_CONTINUES_AT_LINE_START = frozenset(('else', '{', ':', '=', '>'))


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
        self._previous = self._last = previous
        self._line = self._context.current_line
        self._needs_operand = self._in_label = self._in_annotation = self._in_supertypes = False
        self._angles = 0
        self._comma_in_angles = False

    def skip_lines(self, count):
        """A line break inside a comment does not end a statement."""
        self._line += count

    def ends_before(self, token, in_group):
        """Whether the body ends here. In a group, only its current item ends."""
        starts_line = self._context.current_line - token.count('\n') != self._line
        ends = (token in (')', ']') or self._ends_item(token) and (in_group or not self._in_supertypes)
                or starts_line and not in_group and self._line_break_ends_before(token))
        self._read(token, in_group)
        return ends

    def _ends_item(self, token):
        """A comma can separate type arguments, as in `mapOf<List<K>, V>()`.
        In `a < b, if (c) d else e`, only the `if` shows that it does not."""
        if self._angles and not _type_token(token):
            self._angles = 0
            return self._comma_in_angles
        return token == ',' and not self._angles

    def _line_break_ends_before(self, token):
        previous = self._previous
        # The text after `${host}` continues a string that is still open.
        return (not self._needs_operand and getattr(previous, 'literal', previous) is not None
                and previous not in _CONTINUES_AT_LINE_END and token not in _CONTINUES_AT_LINE_START
                and self._breaks_statement_between(previous, token))

    def _read(self, token, in_group):
        self._line = self._context.current_line
        previous, last = self._previous, self._last
        self._last = token
        if self._in_label:
            self._in_label = False
            return
        if self._in_annotation:
            self._in_annotation = (in_group or last in ('@', '.') or token == '.'
                                   or token == '(' and last not in (')', ']'))
            if self._in_annotation:
                return
        if token == '@':
            # `return@map null` is a `return` with a value.
            self._in_label = previous in _LABELED
            self._in_annotation = not self._in_label and not self._is_operand(previous)
            if self._in_label or self._in_annotation:
                return
        if token == '!' and self._is_operand(previous):
            return  # In `port()!! or`, the operand is `port()`.
        if token == 'object':
            self._in_supertypes = True  # Up to its brace, as in `object : Closer(), Runnable {`.
        if token == '<':
            self._angles += 1
            self._comma_in_angles = False
        elif token == ',':
            self._comma_in_angles = True
        elif token == '>' and self._angles:
            self._angles -= 1
            token = ')'  # Unlike a comparison, `List<*>` is complete.
        # In `mask and bits`, only `and` needs another operand.
        self._needs_operand = (not self._needs_operand and (token.isidentifier() or token[0] == '`')
                               and self._is_operand(previous))
        self._previous = token

    def _is_operand(self, token):
        return token is not None and self._is_infix_receiver(token.rstrip('!') or token)
