'''
generate token with javascript style regular expression.
'''

import re
from functools import wraps

from .js_style_regex_context import (
    REGEX_LITERAL,
    REGEX_START_MARKER,
    REGEX_TOKEN,
    REGEX_TOKEN_JSX,
    REGEX_TOKEN_PUNCT,
    REGEX_TOKEN_PUNCT_JSX,
    mark_regex_literal_starts,
)

__all__ = (
    'REGEX_LITERAL',
    'REGEX_TOKEN',
    'js_style_regex_expression',
    'mark_regex_literal_starts',
)


def _unmark_regex_token(token):
    if REGEX_START_MARKER not in token:
        return token
    cleaned = token.replace(REGEX_START_MARKER, '/')
    if type(token) is str:
        return cleaned
    begin = getattr(token, 'begin', 0)
    replacement = type(token)(cleaned)
    replacement.begin = begin
    return replacement


def _plain_parts(_token, texts):
    return texts


def js_style_regex_expression(func=None, *, language='js', parts_of=_plain_parts):
    jsx = language == 'jsx'
    token_punct = REGEX_TOKEN_PUNCT_JSX if jsx else REGEX_TOKEN_PUNCT
    token = REGEX_TOKEN_JSX if jsx else REGEX_TOKEN

    def decorator(generate_tokens):
        @wraps(generate_tokens)
        def generate_tokens_with_regex(source_code, addition='', token_class=None):
            # Recognize literals before strings or JSX can consume their contents.
            marked = mark_regex_literal_starts(source_code, language=language)
            if marked is source_code:
                addition += r"|" + token_punct
                return generate_tokens(marked, addition, token_class)
            addition += r"|" + token
            return _yield_unmarked(generate_tokens(marked, addition, token_class), parts_of)
        return generate_tokens_with_regex

    if func is not None:
        return decorator(func)
    return decorator


def _yield_unmarked(tokens, parts_of=_plain_parts):
    """Call `parts_of` with a token to change and its new texts, in order."""
    marker = REGEX_START_MARKER
    findall = re.findall
    for token in tokens:
        if not isinstance(token, str):
            yield _unmark_regex_token(token)
            continue
        text = token.replace(marker, '/') if marker in token else token
        stripped = text.lstrip()
        if stripped.startswith('/') and not text.startswith('/'):
            prefix = text[:len(text) - len(stripped)]
            yield from parts_of(token, findall(r"\n|[^\S\n]+", prefix) + [stripped])
        elif text is token:
            yield token
        else:
            yield from parts_of(token, [text])
