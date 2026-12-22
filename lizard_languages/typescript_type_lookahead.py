"""Step through type arguments and aliases while preprocessing tokens."""

from itertools import islice, tee

from .javascript_expression import active_js_state
from .typescript_signatures import (
    ArrowParameterOpen, ArrowTypeParameter, arrow_type_parameter_bounds)
from .typescript_tokens import _COMMENT_STARTS
from .typescript_type_annotation import (
    TypeArguments, TypeScriptTypeAnnotationStates, packed_type_arguments)


def _read_type_arguments(arguments, token, state):
    if arguments is not None:
        remaining, closed = arguments(token)
        return remaining, closed, arguments.simple
    if token == '<':
        return (TypeArguments() if state.type_argument_context() else None), False, False
    return None, packed_type_arguments(token) and state.type_argument_context(), True


_GENERIC_ARROW_PREFIXES = frozenset((
    None, '(', '[', ',', '=', 'async', 'return', 'default', '?', ':'))


def _arrow_type_parameter_tokens(tokens, bounds, initializer):
    """Tokens through a confirmed generic arrow's formal list."""
    type_close, formal_open = bounds
    marked = []
    for index, item in enumerate(islice(tokens, formal_open)):
        if item == '\n' or item.startswith(_COMMENT_STARTS):
            marked.append(item)
        elif not item.isspace():
            marked.append(
                ArrowTypeParameter(item) if index < type_close else item)
    # Only parameter initializers need an explicit formal-list marker.
    if initializer is not None:
        marked.append(ArrowParameterOpen(next(tokens)))
    return tokens, marked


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
    tokens, rest = _arrow_type_parameter_tokens(tokens, bounds, initializer)
    return tokens, [ArrowTypeParameter('<'), *rest]


def confirmed_call_type_list(tokens, state):
    """Look ahead after '<' and report whether a call type list follows."""
    if not state.type_argument_context():
        return tokens, False
    tokens, lookahead = tee(tokens)
    confirmed = call_type_argument_list(lookahead, state)
    del lookahead
    return tokens, confirmed


def call_type_argument_list(tokens, state):
    """Whether tokens after an accepted '<' are type arguments and then '('."""
    arguments = TypeArguments(qualify_query_operand=True)
    previous = before = None
    import_specifier_depth = 0
    for token in tokens:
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
                return False
            if before == 'typeof' and previous == 'import' and token == '(':
                import_specifier_depth = 1
                continue
        arguments, closed, simple = _read_type_arguments(arguments, token, state)
        if closed:
            # `this.score < this.min, other > (` is a comparison, not a call.
            if not simple:
                return False
            for follower in tokens:
                if follower.isspace() or follower.startswith(_COMMENT_STARTS):
                    continue
                return follower == '('
            return False
        if arguments is None:
            return False
        if not token.startswith(_COMMENT_STARTS):
            before, previous = previous, token
    return False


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


def _read_async_angle(tokens, state, arrow_state, member_access):
    """Read '<' after async: a generic arrow first, otherwise a named call.

    Return the iterator to resume, tokens that follow '<' inside a confirmed
    arrow, and whether a call's type-argument commas should be marked.
    """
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
        marked = [ArrowTypeParameter('<')]
        for item in islice(tokens, formal_open):
            if item == '\n' or item.startswith(_COMMENT_STARTS):
                marked.append(item)
            elif not item.isspace():
                marked.append(ArrowTypeParameter(item))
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
        confirmed = call_type_argument_list(lookahead, state)
        del lookahead
    return tokens, [], confirmed


def optional_type_argument_call(tokens):
    """After `?.`, check that the type arguments end at a call."""
    code = (token for token in tokens
            if not token.isspace() and not token.startswith(_COMMENT_STARTS))
    first = next(code, '')
    if first != '<':
        # TSX can tokenize a simple type argument as a single token.
        return first.startswith('<') and first.endswith('>') and next(code, '') == '('

    pairs = TypeScriptTypeAnnotationStates.BRACKETS
    closing = ['>']
    for token in code:
        if token in pairs:
            closing.append(pairs[token])
        elif token == closing[-1]:
            closing.pop()
            if not closing:
                return next(code, '') == '('
        elif token in (')', ']', '}', '>') or (token == ';' and len(closing) == 1):
            break
    return False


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


def _mapped_type_modifier(tokens):
    # A ternary must have an operand before its colon or closing delimiter.
    for token in tokens:
        if not token.isspace() and not token.startswith(_COMMENT_STARTS):
            return token in (':', ';', '}')
    return False
