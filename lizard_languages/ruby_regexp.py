"""Ruby slash literals that use the shared forward scan."""

import re

from .js_style_regex_context import REGEX_LITERAL, REGEX_START_MARKER, REGEX_TOKEN as _SHARED_TOKEN


_EMPTY_SUFFIX = r"/[imxounes]*(?![\w/])"
_MULTILINE_SUFFIX = (
    r"(?![/*])(?=[^/\r\n]*\r?\n)"
    r"(?:\\[\s\S]|[^/\\[#]|#(?!\{)|\[(?:\\[\s\S]|[^\\\]#]|#(?!\{))*\])+"
    r"/[imounes]*x[imxounes]*(?!\w)"
)
_SUFFIX = r"(?:" + _EMPTY_SUFFIX + "|" + _MULTILINE_SUFFIX + ")"
LITERAL = re.compile(REGEX_LITERAL + r"|/" + _SUFFIX)
REGEX_TOKEN = _SHARED_TOKEN + "|" + REGEX_START_MARKER + _SUFFIX
_COMPLETE_INTERPOLATION = re.compile(r"#\{[^{}\/]*\}")


def starts_statement(source, slash):
    """True if only space comes before `slash` on its line, and no
    backslash continues the line before it."""
    start = slash
    while start and source[start - 1] in ' \t':
        start -= 1
    return not start or source[start - 1] == '\n' and not source[max(0, start - 3):start - 1].endswith(('\\', '\\\r'))


def statement_literal(source, slash):
    literal = LITERAL.match(source, slash)
    # An inner slash may end the pattern before the interpolation.
    if literal and '#{' in _COMPLETE_INTERPOLATION.sub('', literal[0]):
        return None
    return literal
