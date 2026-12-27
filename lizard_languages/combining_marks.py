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
_NOT_LATIN = re.compile('[^\x00-\u02ff]')
_PATTERN_PARTS = re.compile(r'\\w([*+]?)|\\b|\\.|\[\^?\]?|\]', re.S)


def reading_marks(pattern, source):
    """The compiled pattern, or one that reads the marks in this source."""
    if source.isascii() or not any(map(_is_mark, set(_NOT_LATIN.findall(source)))):
        return pattern
    return _with_marks(pattern)


def _is_mark(character):
    return category(character)[0] == 'M'


@lru_cache(maxsize=None)
def _with_marks(pattern):
    """Add the marks to each `\\w`. A mark cannot start a word."""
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
        elif in_set:
            return r'\w' + marks + match[1] if part[1] == 'w' else part
        elif part[1] == 'w':
            return rf'\w{word}*' if match[1] == '+' else word + match[1]
        elif part == r'\b':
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
