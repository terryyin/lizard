"""Compatibility scanner for caller-defined patterns and token factories."""

from .code_reader import CodeReader
from .python_token_syntax import (
    FSTRING_PREFIXES, PYTHON_TOKEN_ADDITION, STRING_PREFIXES,
    FStringExpressionToken, FStringLiteralToken, PrefixedStringToken,
)


def generate_legacy_tokens(source, addition, token_class, interpolate=True):
    tokens = CodeReader.generate_tokens(source, PYTHON_TOKEN_ADDITION + addition, token_class)
    prefix = None
    for token in tokens:
        if prefix is not None:
            held, prefix = prefix, None
            if isinstance(token, str) and token[:1] in ('"', "'"):
                yield held
                string = PrefixedStringToken(token)
                if interpolate and held.lower() in FSTRING_PREFIXES:
                    yield from _legacy_fstring_body(string, token_class)
                else:
                    yield string
                continue
            yield held
        if isinstance(token, str) and token.lower() in STRING_PREFIXES:
            prefix = token
        else:
            yield token
    if prefix is not None:
        yield prefix


def _legacy_fstring_body(token, token_class):
    """Split an f-string body into literal chunks (kept as string tokens)
    and interpolation expressions (re-tokenized so inner keywords count).

    '{{' and '}}' are literal braces, not interpolations. Brace matching
    inside an interpolation skips string literals so a '}' nested in quotes
    does not end the expression early. If the body has no interpolation,
    the original token is yielded unchanged.
    """
    quote = token[:3] if token[:3] in ('"""', "'''") else token[:1]
    body = token[len(quote):len(token) - len(quote)]
    literal = []
    produced = []
    i, n = 0, len(body)
    while i < n:
        if body[i:i + 2] in ('{{', '}}'):
            literal.append(body[i])
            i += 2
            continue
        if body[i] == '{':
            j = _find_interpolation_end(body, i)
            if literal:
                produced.append(FStringLiteralToken(quote + ''.join(literal) + quote))
                literal = []
            # The interpolation is Python code: tokenize it as such, which
            # also expands any nested f-string (recursion terminates on the
            # ever-shorter interpolation body).
            produced.extend(
                FStringExpressionToken(tok)
                for tok in generate_legacy_tokens(body[i + 1:j - 1], '', token_class))
            i = j
            continue
        literal.append(body[i])
        i += 1
    if not produced:
        yield token
        return
    if literal:
        produced.append(FStringLiteralToken(quote + ''.join(literal) + quote))
    for tok in produced:
        yield tok


def _find_interpolation_end(body, start):
    """Return index after the closing '}' of an interpolation opened at start."""
    depth = 1
    j = start + 1
    n = len(body)
    while j < n and depth:
        if body[j] in '"\'':
            j = _skip_quoted_literal(body, j)
            continue
        if body[j] == '{':
            depth += 1
        elif body[j] == '}':
            depth -= 1
        j += 1
    return j


def _skip_quoted_literal(body, pos):
    """Advance past a Python string literal in body; return new position."""
    n = len(body)
    if pos + 2 < n and body[pos:pos + 3] in ('"""', "'''"):
        quote = body[pos:pos + 3]
        pos += 3
        while pos < n:
            if body[pos:pos + 3] == quote:
                return pos + 3
            if body[pos] == '\\':
                pos += 2
                continue
            pos += 1
        return n
    if pos < n and body[pos] in '"\'':
        quote = body[pos]
        pos += 1
        while pos < n:
            if body[pos] == '\\':
                pos += 2
                continue
            if body[pos] == quote:
                return pos + 1
            pos += 1
        return n
    return pos
