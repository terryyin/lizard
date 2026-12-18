"""Step through type arguments and aliases while preprocessing tokens."""

from .typescript_tokens import _COMMENT_STARTS
from .typescript_type_annotation import (
    TypeArguments, packed_type_arguments)


def _read_type_arguments(arguments, token, state):
    if arguments is not None:
        remaining, closed = arguments(token)
        return remaining, closed, arguments.simple
    if token == '<':
        return (TypeArguments() if state.type_argument_context() else None), False, False
    return None, packed_type_arguments(token) and state.type_argument_context(), True


def _read_type_alias(alias, token):
    if token.startswith(_COMMENT_STARTS):
        if '\n' not in token:
            return alias
        token = '\n'
    return None if alias(token) else alias


def _mapped_type_modifier(tokens):
    # A ternary must have an operand before its colon or closing delimiter.
    for token in tokens:
        if not token.isspace() and not token.startswith(_COMMENT_STARTS):
            return token in (':', ';', '}')
    return False
