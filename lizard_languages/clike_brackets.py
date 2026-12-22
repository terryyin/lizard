"""C bracket digraphs and the scope punctuation that resembles them."""

BRACKET_DIGRAPHS = {'<:': '[', ':>': ']'}
# Any other spelling is spliced: it starts like a digraph and is longer.
BRACKET_DIGRAPH_STARTS = '<:'
SPLICED_DIGRAPH_LENGTH = 4   # the shortest: '<', '\\', newline, ':'

_LINE_SPLICES = r'(?:(?:\\|\?\?/)[^\S\r\n]*\r?\n)*'
# C++ lex.pptoken: <:: starts with a lone < unless followed by : or >.
# Keep a spliced :: together too, so neither colon ends a ternary arm.
COLON_PUNCTUATION = (
    rf'|<{_LINE_SPLICES}:(?!{_LINE_SPLICES}:(?!{_LINE_SPLICES}[:>]))'
    rf'|:{_LINE_SPLICES}[:>]')


def bracket_spelling(token):
    """Return the bracket a C digraph spells, even across a line splice."""
    if len(token) == 2:
        return BRACKET_DIGRAPHS.get(token)
    if token.startswith(('<\\', '<??/')) and token.endswith(':'):
        return '['
    if token.startswith((':\\', ':??/')) and token.endswith('>'):
        return ']'
    return None
