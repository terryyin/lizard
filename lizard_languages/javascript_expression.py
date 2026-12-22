"""JavaScript / TypeScript expression and ASI predicates, and JSX token types."""

# Words that still need an operand, so a line break after them continues.
OPERAND_WORDS = frozenset((
    'in', 'instanceof', 'typeof', 'new', 'await', 'void', 'delete', 'yield',
    'of', 'as', 'satisfies', 'keyof'))


class FunctionCallParen(str):
    """A call-like parenthesis that can prove to be part of a declaration."""

    starts_function = False


class JSXChildBrace(str):
    """The '{' of a JSX child expression, `<p>{x && <a/>}</p>`: an
    expression container, never an object literal or a block."""


class JSXMarkup(str):
    """The tags and the text of a JSX element, `<p>{name}({count})</p>`:
    never code, also when the text is a bracket or a keyword."""

    is_jsx_markup = True


class TypeArgumentEnd(str):
    """The end of TypeScript type arguments at a statement boundary."""


_OPERAND_STARTS = frozenset(('_', '$', '#', "'", '"', '`'))
_STATEMENT_STARTS = frozenset(('_', '$', '#', "'", '"', '\\'))
_EXPRESSION_ENDS = frozenset((')', ']', '}', '++', '--'))
_LINE_START_OPERATORS = frozenset((
    '++', '--', '!', '~', '{', '@', '}', ')', ']'))


class ClassFieldBoundary(str):
    """An explicit semicolon or the first token after an implicit one."""

    is_class_field_boundary = True


class _ClassArrowFieldSemicolon(ClassFieldBoundary):
    """A class field separator that also ends its expression arrow."""

    ends_class_arrow_field = True


_CLASS_FIELD_SEMICOLON = ClassFieldBoundary(';')
_CLASS_ARROW_FIELD_SEMICOLON = _ClassArrowFieldSemicolon(';')


def ends_expression(token):
    """Whether an expression may end with this token (JavaScript ASI)."""
    first = token[:1]
    if first.isalnum() or first in _OPERAND_STARTS:
        return token not in OPERAND_WORDS
    return (token in _EXPRESSION_ENDS
            or (first == '/' and len(token) > 2)  # regular expression literal
            or (first == '>' and isinstance(token, TypeArgumentEnd))
            or (first == '<' and token.endswith('>')  # JSX element end
                and ('</' in token or token.endswith('/>')
                     or isinstance(token, TypeArgumentEnd))))


def starts_statement(token):
    """Whether this line-start token cannot continue the previous line."""
    first = token[0]
    if first.isalnum() or first in _STATEMENT_STARTS:
        # TypeScript reads `as`/`satisfies` after a line break as a statement.
        return token not in ('in', 'instanceof')
    # Restricted ++/--, prefix-only operators, blocks, decorators and closers.
    return token in _LINE_START_OPERATORS


def awaiting_class_field(state):
    return (not state.context.class_field_annotations
            and _in_javascript_class_field(active_js_state(state)))


def mark_class_field_start(state, token):
    active = active_js_state(state)
    if (_in_javascript_class_field(active)
            and active._state == active._state_global
            and (token[0].isalnum() or token[0] in _STATEMENT_STARTS or token[0] == '@')
            and starts_statement(token)
            and ends_expression(active.last_token or '')):
        return ClassFieldBoundary(token)
    return token


def mark_class_field_semicolon(state, token):
    active = active_js_state(state)
    if active._state == active._state_global and _in_javascript_class_field(active):
        if active._expression_body:
            return _CLASS_ARROW_FIELD_SEMICOLON
        return _CLASS_FIELD_SEMICOLON
    return token


def _in_javascript_class_field(state):
    return (state.as_class and state._in_prop_value
            and not state.context.class_field_annotations)


def parameter_group(prefix):
    return (prefix is None or prefix in ('return', 'yield', 'await', 'async')
            or (not ends_expression(prefix) and prefix not in ('.', '?.', 'new')))


def active_js_state(state):
    while isinstance(state._state, state.__class__):
        state = state._state
    return state


def awaiting_function_body(state):
    active = active_js_state(state)
    return active._state == active._expecting_func_opening_bracket


def end_before_line_token(state, arrows, token):
    """Offer a line's first token before counters charge it."""
    if arrows:
        arrows[-1].end_expression_before(token)
    else:
        active = active_js_state(state)
        if active._state == active._expecting_func_opening_bracket:
            active.end_expression_before(token)


def is_identifier(token):
    """Recognize a word token or a Unicode fragment of an identifier."""
    first = token[0]
    return first.isalpha() or first in '_$' or (not first.isascii() and not first.isspace())
