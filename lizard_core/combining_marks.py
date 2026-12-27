"""
Names that hold combining marks, such as the vowel signs of Hindi and Thai.

Languages allow a combining mark inside a name, but `\\w` does not match one.
A source with marks needs a pattern that reads them as part of a word.
"""
import re
from functools import lru_cache
from itertools import chain
from unicodedata import category

_FIRST_MARK = 0x300
_ASCII = bytes(range(128))
_PATTERN_PARTS = re.compile(r'\\.|\[\^?\]?|\]', re.S)
# A custom pattern can hold a comment, or limit `\w` to ASCII.
_CUSTOM_GROUP = re.compile(r'\(\?(?:#|[a-zL]*[axL])')


def reading_marks(pattern, source):
    """The compiled pattern, or one that reads the marks in this source."""
    if source.isascii() or not any(map(_is_mark, _other_characters(source))):
        return pattern
    return _with_marks(pattern)


def _other_characters(source):
    """The distinct characters outside ASCII. Dropping bytes is the fastest way."""
    other = source.encode('utf-8', 'surrogatepass').translate(None, _ASCII)
    return set(other.decode('utf-8', 'surrogatepass'))


def _is_mark(character):
    return category(character)[0] == 'M'


@lru_cache(maxsize=None)
def _with_marks(pattern):
    """Add the marks to each `\\w`."""
    if pattern.flags & (re.A | re.L | re.X) or _CUSTOM_GROUP.search(pattern.pattern):
        return pattern
    marks = _mark_ranges()
    word = r'[\w' + marks + ']'
    boundary = rf'(?:(?<!{word})(?={word})|(?<={word})(?!{word}))'
    in_set = False

    def replace(match):
        nonlocal in_set
        part = match[0]
        if part[0] != '\\':
            # `[]` opens a set that holds a bracket, or closes one that does.
            in_set = part[-1] != ']' if in_set else part[0] == '['
        elif part == r'\w':
            return part + marks if in_set else word
        elif part == r'\b' and not in_set:
            return boundary
        return part

    return re.compile(_PATTERN_PARTS.sub(replace, pattern.pattern), pattern.flags)


@lru_cache(maxsize=None)
def _mark_ranges():
    ranges = []
    for code in chain(range(_FIRST_MARK, 0x20000), range(0xe0000, 0xe0200)):
        if _is_mark(chr(code)):
            if ranges and ranges[-1][1] == code - 1:
                ranges[-1][1] = code
            else:
                ranges.append([code, code])
    return ''.join(f'{chr(first)}-{chr(last)}' for first, last in ranges)
