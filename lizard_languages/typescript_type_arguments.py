"""Recognize type argument lists and the operands that can take them."""

from .javascript_expression import (
    JSXMarkup, OPERAND_WORDS, ends_expression, starts_statement)
from .typescript_type_annotation import TypeScriptTypeAnnotationStates


# These words introduce an expression. A following '<' starts an angle
# assertion or a generic arrow rather than specializing that word.
_EXPRESSION_PREFIXES = OPERAND_WORDS | frozenset((
    'return', 'throw', 'case', 'default', 'else', 'do', 'function',
    'const', 'let', 'var', 'export', 'async', 'extends'))
_NON_TYPE_OPERATORS = frozenset((
    '+', '*', '/', '%', '**', '&&', '||', '??', '++', '--', '!',
    '==', '!=', '===', '!==', '<=', '>=', '<<=', '>>=', '^', '?.'))
_TYPE_SEPARATORS = frozenset(('<', '>', ',', '|', '&'))
_TYPE_PREFIXES = frozenset(('<', ',', '.', '|', '&', 'keyof', 'readonly'))
# A type in parentheses can follow these words.
_TYPE_GROUP_PREFIXES = frozenset(('extends', 'readonly', 'is', 'import'))
# These tokens cannot be operands of a greater-than comparison.
_STATEMENTS_ONLY = frozenset((
    'if', 'else', 'for', 'while', 'do', 'switch', 'case', 'default', 'try',
    'catch', 'finally', 'break', 'continue', 'return', 'throw', 'debugger',
    'const', 'var', 'export', ')', ']', '}'))


def can_take_type_arguments(previous):
    """Whether '<' can specialize the value or type before it."""
    return previous and (previous in (')', ']', '!') or
                         (previous not in _EXPRESSION_PREFIXES
                          and (previous[0].isalpha() or previous[0] in '_$#')
                          and not isinstance(previous, JSXMarkup)))


def packed_type_arguments(token):
    """TSX can supply a simple '<Name>' as one token."""
    return (len(token) > 2 and token[1].isalpha() and token.endswith('>')
            and not isinstance(token, JSXMarkup))


def followed_by_new_statement(tokens, simple_type_arguments):
    """Check only the gap after '>', plus the first following code token."""
    newline = False
    for token in tokens:
        if token.isspace() or token.startswith(('//', '/*')):
            newline |= '\n' in token
        else:
            if not newline:
                return False
            # A balanced group may look like a type to the annotation
            # reader. Require a real statement boundary in that case.
            if not simple_type_arguments:
                return token in _STATEMENTS_ONLY
            return starts_statement(token)
    return False


class TypeArgumentContextMixin:  # pylint: disable=too-few-public-methods
    """Whether the runtime state is at an operand that '<' can specialize."""

    def type_argument_context(self):
        if isinstance(self._state, TypeArgumentContextMixin):
            return self._state.type_argument_context()
        previous = self.last_token
        if self._class_body_pending or self.started_function and not self._expression_body:
            return False
        if self.as_object and not self.holds_members:
            return False
        if self._state == self._field:
            return previous == '?.'
        if self._state != self._state_global and not (
                isinstance(self._state, TypeScriptTypeAnnotationStates)
                and self._state.runtime_assertion and self._state.accepts_type_arguments()):
            return False
        if previous == '!':
            return getattr(self, '_postfix_operand', False)
        return can_take_type_arguments(previous) or previous and (
            self.last_tokens.endswith(('.' + previous)))   # `api.default<K, V>()`


class TypeArguments:  # pylint: disable=too-few-public-methods
    """Follow a possible '<...>' while its tokens pass through the reader."""

    def __init__(self, *, qualify_query_operand=False):
        self._argument = TypeScriptTypeAnnotationStates(None)
        self._previous = '<'
        self.simple = True
        self.several = False
        self.holds_function_type = False
        # Whether '(' after the previous token starts a call. For each open
        # '<' whether it came after such a token, and for each open '('
        # whether it came after type parameters.
        self._callable = self._generic_signature = False
        self._open = []
        # Call lookahead only: `typeof this.min` stays a qualified reference.
        self._qualify_query_operand = qualify_query_operand
        self._query_operand = False

    def __call__(self, token):
        """Return the next state and whether this token closes the list."""
        if token.startswith(('//', '/*')):
            return self, False
        if token in _NON_TYPE_OPERATORS or isinstance(token, JSXMarkup):
            return None, False
        if self.simple:
            # A query operand is a qualified reference only for call lookahead.
            qualified_query = (
                self._query_operand and token == '.'
                and self._previous.replace('$', '_').isidentifier())
            if not qualified_query:
                self.simple = _simple_type_token(self._previous, token)
        self._query_operand = (
            self._qualify_query_operand and self._previous == 'typeof'
            and token not in _EXPRESSION_PREFIXES
            and token.replace('$', '_').isidentifier())
        argument = self._argument
        previous, self._previous = self._previous, token
        if argument is None:
            if token == '>':  # An optional trailing comma.
                return None, True
            if token == '...':  # `{ low: a < b, ...rest }`
                return None, False
            argument = self._argument = TypeScriptTypeAnnotationStates(None)
        if self._has_runtime_code(previous, token, argument):
            return None, False
        # `check(a < b, () => { return c; }, d > (e))` has a callback.
        if token == '=>' and not self.several:
            self.holds_function_type = True
        if argument.mismatched_closer(token):
            return None, False
        if argument(token):
            if token == ',' and argument.has_complete_type():
                self._argument = None
                self.several = True
            else:
                return None, token == '>' and argument.has_complete_type()
        return self, False

    def _has_runtime_code(self, previous, token, argument):
        """Whether these two tokens cannot be neighbors in a type."""
        after_callable = self._callable
        after_signature, self._generic_signature = self._generic_signature, False
        after_parameters = previous[-1] == '>' and previous != '=>' and not after_callable
        self._callable = (previous == '.' or token not in _TYPE_GROUP_PREFIXES
                          and ends_expression(token))
        if token[0] == '<':
            self._open.append(after_callable)
        elif token == '(':
            self._open.append(after_parameters)
        if token[-1] == '>' and token != '=>' and self._open:
            self._callable = self._open.pop()
        elif token == ')' and self._open:
            self._generic_signature = self._open.pop()
        if after_signature and token not in ('=>', ':'):
            return True     # `1 << size` and later `size > (0)`
        if token == '(':    # `sizes.filter((item) => item.ok)`
            return after_callable and not argument.in_type_literal
        if token == '=>':   # `item => item.ok`
            return previous != ')'
        # `1 << size` and a later `>>`, but not `<T>(value: T) => T`
        return after_parameters


def _simple_type_token(previous, token):
    """Recognize reference types without ambiguous expression groups."""
    if token == 'super':
        return False
    if previous == '[':
        return token == ']'  # An array suffix, but not a value subscript.
    if token in _TYPE_SEPARATORS or token == '[':
        return True
    if token == '.':
        return (previous.replace('$', '_').isidentifier()
                and previous not in TypeScriptTypeAnnotationStates.NON_GENERIC_TYPES)
    first = token[0]
    if first == '<' and packed_type_arguments(token):
        return True
    if previous == 'typeof':
        return token not in _EXPRESSION_PREFIXES and token.replace('$', '_').isidentifier()
    # TSX keeps a whole template in one token, including any expressions.
    return (previous == '-' and first.isdigit()
            or previous in _TYPE_PREFIXES
            and (first in "'\"-" or first.isdigit()
                 or first == '`' and '${' not in token
                 or token.replace('$', '_').isidentifier()))


def _read_type_arguments(arguments, token, state):
    if arguments is not None:
        remaining, closed = arguments(token)
        return remaining, closed, arguments.simple
    if token == '<':
        return (TypeArguments() if state.type_argument_context() else None), False, False
    return None, packed_type_arguments(token) and state.type_argument_context(), True
