"""Look ahead after '<', `using` and a mapped type's '?' while preprocessing."""

from itertools import islice, tee

from .javascript_expression import active_js_state
from .javascript_optional_recursion import UsingDeclaration
from .typescript_signatures import (
    ArrowParameterOpen, ArrowTypeParameter, arrow_type_parameter_bounds)
from .typescript_tokens import CallTypeArgument, _COMMENT_STARTS
from .typescript_type_arguments import TypeArguments, _read_type_arguments
from .typescript_type_grammar import KEYWORD_TYPES, is_type_list


_GENERIC_ARROW_PREFIXES = frozenset((
    None, '(', '[', ',', '=', 'async', 'return', 'default', '?', ':'))


def _marked_type_list(tokens, length, mark):
    """Mark the '<' already read and the next tokens, without their spaces.
    Line breaks and comments pass unmarked to their counters."""
    yield mark('<')
    for token in islice(tokens, length):
        if token == '\n' or token.startswith(_COMMENT_STARTS):
            yield token
        elif not token.isspace():
            yield mark(token)


def generic_arrow_markup(tokens, state):
    """Mark a constrained arrow's type parameters, including '<'.

    None means this angle is not a candidate. A candidate that is not a
    constrained arrow returns the plain angle so the caller stops.
    """
    if state.last_token not in _GENERIC_ARROW_PREFIXES:
        return None
    active = active_js_state(state)
    initializer = (state.parameter_initializer_arrow('=')
                   if state.last_token == '=' else None)
    if initializer is None and active._state != active._state_global:
        return None
    tokens, lookahead = tee(tokens)
    bounds = arrow_type_parameter_bounds(
        lookahead, (initializer or active)._ternary_depth,
        require_type_syntax=True)
    del lookahead
    if bounds is None:
        return tokens, ['<']
    type_close, formal_open = bounds
    marked = [*_marked_type_list(tokens, type_close, ArrowTypeParameter)]
    marked.extend(token for token in islice(tokens, formal_open - type_close)
                  if token == '\n' or not token.isspace())
    # Only parameter initializers need an explicit formal-list marker.
    if initializer is not None:
        marked.append(ArrowParameterOpen(next(tokens)))
    return tokens, marked


def confirmed_call_type_list(tokens, state):
    """Look ahead after '<' for a call type list.

    Return the iterator to resume, whether a list of plain references
    follows, and the marked tokens of any other list."""
    if not state.type_argument_context():
        return tokens, False, None
    tokens, lookahead = tee(tokens)
    # A comma cannot continue a comparison in a property value.
    property_value = state.property_value_context()
    length, simple = call_type_argument_list(lookahead, state, property_value)
    del lookahead
    if not length or simple:
        return tokens, bool(length), None
    return tokens, False, _marked_type_list(tokens, length, CallTypeArgument)


def _names_a_callee(state):
    """Whether '<' can only specialize the token before it when types follow.
    `size as number < limit` compares, and so does `size as Size` when '<' is
    on the next line. The states read `static` as a modifier. Only code that is
    surely TypeScript has type arguments."""
    callee, context = state.last_token, state.context
    return context.surely_typescript and (callee == '?.' or (
        callee not in KEYWORD_TYPES and callee not in (')', ']', '!', 'static')
        and context.fileinfo.token_count != context.tokens_before_break
        and context.current_function.end_line == context.current_line))


def call_type_argument_list(tokens, state, property_value=False):
    """The length of the type arguments after an accepted '<' and before '('
    or a template, or 0, and whether they are plain references. A property
    value also accepts other types. After a name, a list with a function type
    is accepted when all of it can only be types."""
    arguments = TypeArguments(qualify_query_operand=True)
    previous = before = None
    import_specifier_depth = 0
    function_type = False
    code = []
    for token in tokens:
        code.append(token)
        if token.isspace():
            continue
        if import_specifier_depth:
            if token == '(':
                import_specifier_depth += 1
            elif token == ')':
                import_specifier_depth -= 1
            continue
        if not token.startswith(_COMMENT_STARTS):
            # `typeof import.meta` is a value; `typeof import("./m")` is a type.
            if previous == 'import' and token == '.':
                return 0, False
            if before == 'typeof' and previous == 'import' and token == '(':
                import_specifier_depth = 1
                continue
        several = arguments.several
        function_type = function_type or token == '=>'
        arguments, closed, simple = _read_type_arguments(arguments, token, state)
        if closed:
            # `this.score < this.min, other > (` is a comparison, not a call.
            accepted = simple or property_value and several
            if not (accepted or function_type):
                break
            for follower in tokens:
                if follower.isspace() or follower.startswith(_COMMENT_STARTS):
                    continue
                takes_types = (accepted and follower == '('
                               or function_type and follower[0] in '(`'
                               and _names_a_callee(state) and is_type_list(code))
                return (len(code) if takes_types else 0), simple
            break
        if arguments is None:
            break
        if not token.startswith(_COMMENT_STARTS):
            before, previous = previous, token
    return 0, False


def _closes_with_call(tokens):
    """Whether a type list ends at '>' and the next group is a call, not '=>'."""
    # '<' was already consumed. The first '>' at this depth closes it.
    depth = 1
    closed = False
    for token in tokens:
        if token.isspace() or token.startswith(_COMMENT_STARTS):
            continue
        if not closed:
            if token == '<':
                depth += 1
            elif token == '>':
                depth -= 1
                closed = depth == 0
            elif depth == 0:
                return False
            continue
        if token != '(':
            return False
        groups = 1
        for token in tokens:
            if token == '(':
                groups += 1
            elif token == ')':
                groups -= 1
                if groups == 0:
                    break
        else:
            return False
        for token in tokens:
            if token.isspace() or token.startswith(_COMMENT_STARTS):
                continue
            return token != '=>'
        return False
    return False


def read_call_angle(tokens, state, arguments, member_access):
    """Read '<' after async or where a call's type list can open.

    Return the iterator to resume, the type arguments to follow, whether
    their commas should be marked, and any marked tokens that replace '<'."""
    if state.last_token == 'async':
        tokens, marked, confirmed = _read_async_angle(tokens, state, member_access)
    else:
        tokens, confirmed, marked = confirmed_call_type_list(tokens, state)
        if marked is not None:
            arguments = None
    if confirmed:
        arguments = TypeArguments(qualify_query_operand=True)
    return tokens, arguments, confirmed, marked


def _read_async_angle(tokens, state, member_access):
    """Read '<' after async: a generic arrow first, otherwise a named call.

    Return the iterator to resume, tokens that follow '<' inside a confirmed
    arrow, and whether a call's type-argument commas should be marked.
    """
    # A member named async is a call, not a generic arrow.
    arrow_state = (None if getattr(state.last_token, 'is_member_name', False)
                   else state.generic_async_arrow())
    depth_state = arrow_state or active_js_state(state)
    if arrow_state is None:
        # The open ternary is on the parameter initializer, not its owner.
        initializer = getattr(depth_state, '_initializer_reader', None)
        if initializer is not None:
            depth_state = active_js_state(initializer)
    tokens, lookahead = tee(tokens)
    bounds = arrow_type_parameter_bounds(lookahead, depth_state._ternary_depth)
    del lookahead
    if bounds is not None and arrow_state is not None:
        # '<' itself is a type-parameter token, as is every token
        # through the formal list. A return annotation may sit between
        # ')' and '=>', so this does not wait for an immediate arrow.
        _, formal_open = bounds
        marked = [*_marked_type_list(tokens, formal_open, ArrowTypeParameter)]
        marked.append(ArrowParameterOpen(next(tokens)))
        return tokens, marked, False
    if bounds is not None:
        # Depth 0 can accept a later '=>' as an arrow return. A call's
        # own group is still '(...)' followed by an expression.
        tokens, lookahead = tee(tokens)
        call = _closes_with_call(lookahead)
        del lookahead
        if not call or member_access:
            return tokens, [], False
    confirmed = False
    if not member_access:
        tokens, lookahead = tee(tokens)
        length, simple = call_type_argument_list(lookahead, state)
        # Only the commas get a mark here, so a function type stays code.
        confirmed = bool(length and simple)
        del lookahead
    return tokens, [], confirmed


def starts_using_declaration(tokens, state):
    """Whether tokens after `using` name a resource on the same line."""
    for binding in tokens:
        if any(line_break in binding for line_break in ('\n', '\r', '\u2028', '\u2029')):
            return False
        if not binding.isspace() and not binding.startswith(_COMMENT_STARTS):
            break
    else:
        return False
    if not binding.replace('$', '_').isidentifier():
        return False
    follower = next((token for token in tokens
                     if not token.isspace() and not token.startswith(_COMMENT_STARTS)), '')
    if follower != 'of' or binding == 'of':
        return follower in ('=', ':')
    return state.starts_for_binding()


def using_declaration(token, tokens, state):
    """Mark a `using` that declares a resource, and keep the tokens after it."""
    tokens, lookahead = tee(tokens)
    if starts_using_declaration(lookahead, state):
        token = UsingDeclaration(token)
    del lookahead
    return token, tokens


def _mapped_type_modifier(tokens):
    # A ternary must have an operand before its colon or closing delimiter.
    for token in tokens:
        if not token.isspace() and not token.startswith(_COMMENT_STARTS):
            return token in (':', ';', '}')
    return False
