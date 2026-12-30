"""
Names that hold combining marks, such as the vowel signs of Hindi and Thai.

Languages allow a combining mark inside a name, but `\\w` does not match one.
A source with marks needs a pattern that reads them as part of a word.
"""
import re
from functools import lru_cache
from unicodedata import category

_ASCII = bytes(range(128))
_PATTERN_PARTS = re.compile(r'\\.|\[\^?\]?|\]', re.S)
# A custom pattern can hold a comment, or limit `\w` to ASCII.
_CUSTOM_GROUP = re.compile(r'\(\?(?:#|[a-zL]*[axL])')


def reading_marks(pattern, source):
    """The compiled pattern, or one that reads the marks in this source."""
    if source.isascii():
        return pattern
    marks = _ranges_around(filter(_is_mark, _other_characters(source)))
    return _with_marks(pattern, marks) if marks else pattern


def _other_characters(source):
    """The distinct characters outside ASCII. Dropping bytes is the fastest way."""
    other = source.encode('utf-8', 'surrogatepass').translate(None, _ASCII)
    return set(other.decode('utf-8', 'surrogatepass'))


def _is_mark(character):
    return category(character)[0] == 'M'


def _ranges_around(marks):
    """The ranges that hold these marks. A pattern with every mark takes long
    to compile, so a source gets only the ranges of its own marks."""
    return ''.join(sorted(set(map(_range_around, marks))))


@lru_cache(maxsize=None)
def _range_around(mark):
    """The marks and word characters next to a mark, as a range for a set."""
    first = last = ord(mark)
    while _is_in_word(chr(first - 1)):
        first -= 1
    while _is_in_word(chr(last + 1)):
        last += 1
    return f'{chr(first)}-{chr(last)}'


def _is_in_word(character):
    return character.isalnum() or _is_mark(character)


@lru_cache(maxsize=None)
def _with_marks(pattern, marks):
    """Add the marks to each `\\w`."""
    if pattern.flags & (re.A | re.L | re.X) or _CUSTOM_GROUP.search(pattern.pattern):
        return pattern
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
