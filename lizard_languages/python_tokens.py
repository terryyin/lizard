"""Python tokens and f-string interpolation expressions."""

from .code_reader import CodeReader
from .token_pattern import compiled_token_pattern


class FStringExpressionToken(str):
    '''An f-string token whose delimiters belong to the interpolation.'''

    is_interpolation_expression = True


class PrefixedStringToken(str):
    '''A string written directly after its prefix token (f, r, b, ...).'''


class FStringLiteralToken(str):
    '''A literal chunk of an f-string split by its interpolations: part of
    the f-string expression, never a standalone string.'''


# Triple-quoted string patterns for the common tokenizer, so a whole
# triple-quoted string is matched as a single token.
_PY_TRIPLE_QUOTE = (
    r"|(?:\"\"\"(?:\\.|[^\"]|\"(?!\"\")|\"\"(?!\"))*\"\"\")"
    r"|(?:\'\'\'(?:\\.|[^\']|\'(?!\'\')|\'\'(?!\'))*\'\'\')"
)


# str/bytes f-string prefixes (any case). Excludes bare b/rb (not f-strings).
_FSTRING_PREFIXES = frozenset(('f', 'rf', 'fr', 'bf', 'fb'))
# All string prefixes (any case), which the tokenizer emits apart from the string.
_INTERPOLATED_PREFIXES = _FSTRING_PREFIXES | frozenset(('t', 'tr', 'rt'))
_STRING_PREFIXES = _INTERPOLATED_PREFIXES | frozenset(('r', 'u', 'b', 'br', 'rb'))
# String prefixes have one or two ASCII letters.
_CASED_STRING_PREFIXES = frozenset(
    spelling
    for prefix in _STRING_PREFIXES
    for spelling in (prefix, prefix.upper(), prefix.capitalize(), prefix[0] + prefix[1:].upper())
)


# Match at the start of a word token, before the common pattern reads \w+.
_INTERPOLATED_START = r"""|(?P<interpolated>(?i:fr|rf|bf|fb|f|tr|rt|t))(?=['"])"""
_CRLF_JOIN = r"|(?P<crlf_join>\\\r\n)"
_PY_LITERALS = r"|//=?" + _PY_TRIPLE_QUOTE
_PY_ADDITION = r"|\#[^\n]*" + _PY_LITERALS
_FIELD_ADDITION = (
    r"|\#[^\r\n]*|(?P<field_newline>\r\n?)|[^\S\r\n]+"
    + _PY_LITERALS + _INTERPOLATED_START + _CRLF_JOIN
)
_CLOSERS = {'(': ')', '[': ']', '{': '}'}


def generate_tokens(source_code, addition='', token_class=None, *, interpolate=True):
    # Custom patterns and factories use the legacy regex match boundaries.
    if not interpolate or addition or token_class is not None:
        return _legacy_tokens(source_code, addition, token_class, interpolate)
    pattern = compiled_token_pattern(_PY_ADDITION + _CRLF_JOIN)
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
            if prefix in _INTERPOLATED_PREFIXES:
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


def _legacy_tokens(source, addition, token_class, interpolate=True):
    tokens = CodeReader.generate_tokens(source, _PY_ADDITION + addition, token_class)
    prefix = None
    for token in tokens:
        if prefix is not None:
            held, prefix = prefix, None
            if isinstance(token, str) and token[:1] in ('"', "'"):
                yield held
                string = PrefixedStringToken(token)
                if interpolate and held.lower() in _FSTRING_PREFIXES:
                    yield from _legacy_fstring_body(string, token_class)
                else:
                    yield string
                continue
            yield held
        if isinstance(token, str) and token.lower() in _STRING_PREFIXES:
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
                for tok in _legacy_tokens(body[i + 1:j - 1], '', token_class))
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
