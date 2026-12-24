"""Token types and lexical rules shared by the Python scanners."""


class FStringExpressionToken(str):
    '''An f-string token whose delimiters belong to the interpolation.'''

    fields = 1  # the number of interpolations around the token


class FStringFieldStart(FStringExpressionToken):
    '''The first token of an interpolation. Its braces are not in the stream.'''


def mark_field(tokens):
    '''Give the tokens of one interpolation their type.'''
    started = False
    for token in tokens:
        inner_fields = getattr(token, 'fields', 0)
        kind = type(token) if inner_fields else FStringExpressionToken
        if not started and not token.isspace() and not token.startswith(('#', '\\')):
            kind = FStringFieldStart
            started = True
        marked = kind(token)
        if inner_fields:
            marked.fields = inner_fields + 1
        yield marked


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
FSTRING_PREFIXES = frozenset(('f', 'rf', 'fr', 'bf', 'fb'))
# All string prefixes (any case), which the tokenizer emits apart from the string.
INTERPOLATED_PREFIXES = FSTRING_PREFIXES | frozenset(('t', 'tr', 'rt'))
STRING_PREFIXES = INTERPOLATED_PREFIXES | frozenset(('r', 'u', 'b', 'br', 'rb'))

PYTHON_LITERAL_ADDITION = r"|//=?" + _PY_TRIPLE_QUOTE
PYTHON_TOKEN_ADDITION = r"|\#[^\n]*" + PYTHON_LITERAL_ADDITION
