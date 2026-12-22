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
COMPLETE_INTERPOLATION = re.compile(r"#\{[^{}\/]*\}")
