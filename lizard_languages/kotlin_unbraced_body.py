"""Find where a Kotlin body without braces ends."""

from .kotlin_expression_body import _type_token

# A label after these belongs to them. Before a statement, it stands alone.
_LABELED = frozenset(('return', 'break', 'continue', 'this', 'super'))
# The reader's shared rule for line breaks does not know these.
_CONTINUES_AT_LINE_END = frozenset(('!', '::', '*=', '/=', '%=', 'when'))
_CONTINUES_AT_LINE_START = frozenset(('else', '{', ':', '=', '>'))
_POSTFIXES = frozenset(('!', '?', '++', '--'))
_BRACKETS = {'(': 1, '[': 1, ')': -1, ']': -1}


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
        self._needs_operand = self._in_label = self.in_supertypes = False
        self.undecided = False  # The next tokens show whether the body ends.
        self._annotation = None  # The number of open brackets in it.
        self._angles = 0
        self._comma_in_angles = False

    def skip_lines(self, count):
        """A line break inside a comment does not end a statement."""
        self._line += count

    def ends_before(self, token, in_group):
        """Whether the body ends here. In a group, only its current item ends."""
        starts_line = self._context.current_line - token.count('\n') != self._line
        if self.undecided:
            previous = self._previous
            self._read(token, starts_line)
            self.undecided = (self._annotation is not None or token == '@'
                              or previous is None and _is_name(token))  # A label can follow an annotation.
            return not (self.undecided or token == '{' and previous in (None, '@'))
        ends_line = starts_line and not in_group and self._line_break_ends_before(token)
        # Only what follows a label or an annotation shows whether it starts
        # a statement or the trailing lambda of the call before it.
        self.undecided = ends_line and self._is_operand(self._previous) and (token == '@' or _is_name(token))
        ends = (ends_line or token in (')', ']') or self._ends_item(token)
                or token == 'while' and self._previous not in (None, '@'))  # The end of a `do`.
        self._read(token, starts_line)
        return ends

    @staticmethod
    def starts_arm(token):
        """Whether the `else` before this token is the last arm of a `when`."""
        return token == '->'

    def _ends_item(self, token):
        """A comma can separate type arguments, as in `mapOf<List<K>, V>()`.
        In `a < b, if (c) d else e`, only the `if` shows that it does not."""
        if self.in_supertypes or self._annotation is not None:
            return False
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

    def _read(self, token, starts_line):
        self._line = self._context.current_line
        previous, last = self._previous, self._last
        self._last = token
        if self._in_label:
            self._in_label = False
            return
        if self._annotation is not None:
            if self._annotation or last in ('@', '.') or token == '.' or token == '(' and last not in (')', ']'):
                self._annotation += _BRACKETS.get(token, 0)
                return
            self._annotation = None
        if token == '@':
            if starts_line:
                previous = self._previous = None
            # `return@map null` is a `return` with a value.
            self._in_label = previous in _LABELED
            if self._in_label:
                return
            if not self._is_operand(previous):
                self._annotation = 0
                return
        if token in _POSTFIXES and self._is_operand(previous):
            return  # In `port()!! or`, the operand is `port()`.
        if token == 'object':
            self.in_supertypes = True  # Up to its brace, as in `object : Closer(), Runnable {`.
        if token == '<':
            self._angles += 1
            self._comma_in_angles = False
        elif token == ',':
            self._comma_in_angles = True
        elif token == '>' and self._angles:
            self._angles -= 1
            token = ')'  # Unlike a comparison, `List<*>` is complete.
        # In `mask and bits`, only `and` needs another operand.
        self._needs_operand = not self._needs_operand and _is_name(token) and self._is_operand(previous)
        self._previous = token

    def _is_operand(self, token):
        return token is not None and self._is_infix_receiver(token.rstrip('!?') or token)


def _is_name(token):
    return token.isidentifier() or token[0] == '`'
