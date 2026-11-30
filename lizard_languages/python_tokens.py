"""Default Python tokenizer and dispatch for explicit tokenizer hooks."""

from .python_legacy_tokens import generate_legacy_tokens
from .python_token_syntax import (
    INTERPOLATED_PREFIXES, PYTHON_LITERAL_ADDITION, PYTHON_TOKEN_ADDITION, STRING_PREFIXES,
    FStringExpressionToken, FStringLiteralToken, PrefixedStringToken,
)
from .token_pattern import compiled_token_pattern


# String prefixes have one or two ASCII letters.
_CASED_STRING_PREFIXES = frozenset(
    spelling
    for prefix in STRING_PREFIXES
    for spelling in (prefix, prefix.upper(), prefix.capitalize(), prefix[0] + prefix[1:].upper())
)


# Match at the start of a word token, before the common pattern reads \w+.
_INTERPOLATED_START = (
    rf"""|(?P<interpolated>(?i:{'|'.join(sorted(INTERPOLATED_PREFIXES))}))(?=['"])"""
)
_CRLF_JOIN = r"|(?P<crlf_join>\\\r\n)"
_FIELD_ADDITION = (
    r"|\#[^\r\n]*|(?P<field_newline>\r\n?)|[^\S\r\n]+"
    + PYTHON_LITERAL_ADDITION + _INTERPOLATED_START + _CRLF_JOIN
)
_CLOSERS = {'(': ')', '[': ']', '{': '}'}


def generate_tokens(source_code, addition='', token_class=None, *, interpolate=True):
    # Custom patterns and factories use the legacy regex match boundaries.
    if not interpolate or addition or token_class is not None:
        return generate_legacy_tokens(source_code, addition, token_class, interpolate)
    pattern = compiled_token_pattern(PYTHON_TOKEN_ADDITION + _CRLF_JOIN)
    return _source_tokens(source_code, pattern)


def _source_tokens(source, pattern):
    start = 0
    field_pattern = None
    while True:
        matches = pattern.finditer(source, start)
        for match in matches:
            token = match[0]
            if token not in _CASED_STRING_PREFIXES:
                yield '\\\n' if token == '\\\r\n' else token
                continue
            quote_start = match.end()
            if source[quote_start:quote_start + 1] not in ('"', "'"):
                yield token
                continue
            prefix = token.lower()
            if prefix in INTERPOLATED_PREFIXES:
                if field_pattern is None:
                    field_pattern = compiled_token_pattern(_FIELD_ADDITION)
                string = _read_string(source, quote_start, prefix, field_pattern)
                if string is not None:
                    start, parts = string
                    yield token
                    yield from parts
                    break
            quoted = next(matches)[0]
            yield token
            yield PrefixedStringToken(quoted)
        else:
            return


def _read_string(source, start, prefix, pattern):
    quote = source[start:start + 3]
    if quote not in ('"""', "'" * 3):
        quote = quote[0]
    pos = literal_start = start + len(quote)
    parts = []
    raw = 'r' in prefix
    template = 't' in prefix
    while pos < len(source):
        if source.startswith(quote, pos):
            end = pos + len(quote)
            if not parts or template:
                return end, [PrefixedStringToken(source[start:end])]
            _append_literal(parts, source, literal_start, pos, quote)
            return end, parts
        char = source[pos]
        if source[pos:pos + 2] in ('{{', '}}'):
            pos += 2
        elif char == '{':
            field = _read_field(source, pos + 1, quote, raw, pattern)
            if field is None:
                return None
            _append_literal(parts, source, literal_start, pos, quote)
            pos, tokens = field
            parts.extend(FStringExpressionToken(token) for token in tokens)
            literal_start = pos
        elif char == '\\':
            pos = _after_escape(source, pos, raw)
        elif char in '\r\n' and len(quote) == 1:
            return None
        else:
            pos += 1
    return None


def _append_literal(parts, source, start, end, quote):
    if start < end:
        text = source[start:end].replace('{{', '{').replace('}}', '}')
        parts.append(FStringLiteralToken(quote + text + quote))


def _read_field(source, pos, quote, raw, pattern):
    parts = []
    closers = []
    while pos < len(source):
        match = pattern.match(source, pos)
        token = match[0]
        pos = match.end()
        kind = match.lastgroup
        if kind == 'interpolated':
            result = _read_string(source, pos, token.lower(), pattern)
            if result is None:
                return None
            pos, tokens = result
            parts.append(token)
            parts.extend(tokens)
            continue
        if not closers:
            if token == '}':
                return pos, parts
            if token.startswith(':'):
                result = _read_format(source, match.start() + 1, quote, raw, pattern)
                if result is None:
                    return None
                pos, tokens = result
                parts.append(':')
                parts.extend(tokens)
                return pos, parts
        if token in _CLOSERS:
            closers.append(_CLOSERS[token])
        elif token in (')', ']', '}'):
            if not closers or token != closers.pop():
                return None
        if kind == 'field_newline':
            token = '\n'
        elif kind == 'crlf_join':
            token = '\\\n'
        parts.append(token)
    return None


def _read_format(source, pos, quote, raw, pattern):
    # '#' and quotes are ordinary format text. Only '{' opens a field here.
    literal_start = pos
    parts = []
    while pos < len(source):
        char = source[pos]
        if char in '{}':
            _append_literal(parts, source, literal_start, pos, quote)
            if char == '}':
                return pos + 1, parts
            field = _read_field(source, pos + 1, quote, raw, pattern)
            if field is None:
                return None
            pos, tokens = field
            parts.append('{')
            parts.extend(tokens)
            parts.append('}')
            literal_start = pos
        elif char == '\\':
            pos = _after_escape(source, pos, raw)
        else:
            pos += 1
    return None


def _after_escape(source, pos, raw):
    if not raw and source.startswith(r'\N{', pos):
        end = source.find('}', pos + 3)
        if end != -1:
            return end + 1
    if source.startswith('\r\n', pos + 1):
        return pos + 3
    if source[pos + 1:pos + 2] in ('\\', "'", '"', '\r', '\n'):
        return pos + 2
    # A backslash does not escape a replacement field's opening brace.
    return pos + 1
