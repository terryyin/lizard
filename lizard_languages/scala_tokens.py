'''
Source tokenizing for Scala string interpolation and nested comments
'''
import re

from .interpolation_braces import INTERPOLATION_CLOSE, INTERPOLATION_OPEN
from .token_pattern import compiled_token_pattern, tokens_in_span

_OPERATOR_CHARACTER = r'(?:(?!/[*/])[!#%&*+\-/:<=>?@\\^|~])'
# A type operator can contain '='. An identifier can end in an operator
# after an underscore, as in `is_<:`. Keep hash operators such as #&& whole.
SIGNATURE_TOKENS = (
    r'|=:=|<:<|=>>|\?=>'
    r'|(?:#|[^\W\d][\w$]*_)' + _OPERATOR_CHARACTER + '+')
# `|||` and `<||>` are no logical operators. `a ||= b` means `a = a || b`.
# A `>` directly before `||`, and the one in `-->` and `?>`, can end an XML
# literal. A comment cannot end in `--->`. `<:<` and `<?>` stay whole.
# The limit of the prefix keeps a long run of these characters linear.
LOGICAL_NAMES = (
    r'|(?!(?:&&|\|\|)=?(?!' + _OPERATOR_CHARACTER + '))'
    r'(?:(?:(?!#)' + _OPERATOR_CHARACTER + r'){1,9}?(?<!>))?(?:&&|\|\|)'
    r'(?:<:<|#' + _OPERATOR_CHARACTER + r'+|(?!<\?>|(?<=[^-]--)>|(?<=\?)>|\\\n)' + _OPERATOR_CHARACTER + ')*')
_COMMENT_BRACKETS = re.compile(r'/\*|\*/')
_STRING_OPENERS = frozenset(('"', '"""'))
STRING_DELIMITERS = r'|"""|(?<=[\w$`])"'
_RAW_END = re.compile(r'"""+')
_RAW_INTERPOLATION = re.compile(r'\$\$|\$"|\$\{|"""+')
# In source text, `re` finds these faster than `in` does.
SUBSTITUTION = re.compile(r'\$[{"]')
RAW_QUOTES = re.compile('"""')
_INTERPOLATION = re.compile(r'\\[\\"]|\$\$|\$"|\$\{|"|\n')
# Without a closing triple quote, any quote or line break ends the text.
_UNCLOSED_RAW = re.compile(r'\\[\\"]|\$\$|\$\{|"|\n')


def operator_parts(token):
    """Split a name such as `|||` at its `||`. The last part decides whether
    the code continues on the next line."""
    if ('&&' in token or '||' in token) and re.match(_OPERATOR_CHARACTER, token):
        return compiled_token_pattern(SIGNATURE_TOKENS).findall(token)
    return [token]


def tokens_with_interpolation(pattern, source):
    """Suspend each string at a substitution and resume it at the matching brace."""
    strings = []
    depth = pos = 0
    comments_nest = True
    last_raw_end = source.rfind('"""')
    last_ends = {_RAW_END: last_raw_end,
                 _RAW_INTERPOLATION: _last_interpolation_end(source, last_raw_end)}
    while pos < len(source):
        for match in pattern.finditer(source, pos):
            token = match[0]
            if token[0] not in '"/{}':
                yield token
                continue
            if comments_nest and token.startswith('/*') and token.find('/*', 2) != -1:
                end = _nested_comment_end(source, match.start())
                if end is None:
                    # As in tokens_with_nested_comments, scan the rest only once.
                    comments_nest = False
                    yield token
                    continue
                pos = end
                yield source[match.start():pos]
                break
            if token in _STRING_OPENERS:
                special = _string_pattern(source, match.start(), token)
            elif token == '}' and strings and depth == strings[-1][0]:
                yield INTERPOLATION_CLOSE
                _, special = strings.pop()
            else:
                if token == '{':
                    depth += 1
                elif token == '}':
                    depth -= 1
                yield token
                continue
            text, pos, substitution = _string_part(source, match, special, last_ends)
            yield text
            if substitution:
                strings.append((depth, special))
                yield INTERPOLATION_OPEN
            break
        else:
            return


def _string_pattern(source, start, opener):
    if opener == '"':
        return _INTERPOLATION
    if start and (source[start - 1].isalnum() or source[start - 1] in '_$`'):
        return _RAW_INTERPOLATION
    return _RAW_END


def _last_interpolation_end(source, end):
    """Step back from the last triple quote over those that `$"` escapes."""
    while end > 0:
        dollars = end
        while dollars and source[dollars - 1] == '$':
            dollars -= 1
        if (end - dollars) % 2 == 0:
            break
        end = source.rfind('"""', 0, dollars)
    return end


def _string_part(source, delimiter, special, last_ends):
    """Return literal text, the next offset and whether Scala code follows."""
    if last_ends.get(special, len(source)) < delimiter.end():
        special = _UNCLOSED_RAW
    resumed = delimiter[0] == '}'
    start = delimiter.end() if resumed else delimiter.start()
    prefix = '"' if resumed else ''
    for match in special.finditer(source, delimiter.end()):
        marker = match[0]
        if marker == '${':
            return prefix + source[start:match.start()] + '$', match.end(), True
        if marker[0] == '"' or marker == '\n':
            end = match.start() if marker == '\n' else match.end()
            return prefix + source[start:end], end, False
    return '"' + source[start:] + '"', len(source), False


def tokens_with_nested_comments(pattern, source):
    """The shared pattern stops at the first closing delimiter."""
    pos = 0
    while True:
        for match in pattern.finditer(source, pos):
            text = match[0]
            if text.startswith('/*') and text.find('/*', 2) != -1:
                pos = _nested_comment_end(source, match.start())
                if pos is None:
                    # No outer close. Keep the original boundary and scan the rest only once.
                    yield text
                    yield from tokens_in_span(pattern, source, match.end(), len(source), macros=False)
                    return
                yield source[match.start():pos]
                break
            yield text
        else:
            return


def _nested_comment_end(source, start):
    depth = 1
    for marker in _COMMENT_BRACKETS.finditer(source, start + 2):
        depth += 1 if marker.group() == '/*' else -1
        if not depth:
            return marker.end()
    return None
