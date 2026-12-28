"""
The rules of one .gitignore file (https://git-scm.com/docs/gitignore).
Git is the reference, also where it differs from its documentation.
"""
import re
import sys
from functools import lru_cache
from itertools import groupby

_NOTHING = '(?!)'
_PLAIN = r"[^*?\[\\]+"
_GLOB_PART = re.compile(
    r"(?P<plain>" + _PLAIN + r")|\\(?P<escaped>.)|(?P<any>\?)|(?P<set>\[)"
    r"|(?P<directories>(?:^|(?<=/))(?:\*\*+/)+)"
    r"|(?P<everything>(?:^|(?<=/))\*\*+(?=\\/|\Z))"
    r"|(?P<stars>\*+)", re.S)
_SET_MEMBER = re.compile(
    r"\[:(?P<kind>[^\]]*):\]"
    r"|(?P<low>\\.|[^\\])-(?P<high>\\.|[^\]\\])"
    r"|\\?(?P<one>.)", re.S)
_CHARACTER_KINDS = {
    'alnum': 'a-zA-Z0-9', 'alpha': 'a-zA-Z', 'blank': r' \t',
    'cntrl': r'\x00-\x1f\x7f', 'digit': '0-9', 'graph': '!-~',
    'lower': 'a-z', 'print': ' -~', 'punct': r'!-/:-@\[-`{-~',
    'space': r' \t\n\r', 'upper': 'A-Z', 'xdigit': '0-9a-fA-F'}


class GitignoreRules:
    def __init__(self, lines):
        rules = [_rule(_as_bytes(line)) for line in lines
                 if line and not line.startswith('#')]
        # The last rule that matches decides. Neighbours that agree share
        # one regex, because their order makes no difference.
        self._groups = [
            (ignores, re.compile('|'.join(regex for _, regex in group), re.S))
            for ignores, group in groupby(rules, key=lambda rule: rule[0])
        ][::-1]
        self._ignores_directory = lru_cache(maxsize=None)(
            lambda directory: self._ignores([directory]))

    def match_file(self, path):
        '''A file is ignored when it or one of its directories is.'''
        path = _as_bytes(path)
        directories = [
            path[:i + 1] for i, char in enumerate(path) if char == '/']
        if path.startswith('../'):
            # Git has no answer outside the directory of the .gitignore.
            # There the last rule that matches the file or a directory decides.
            return self._ignores(directories + [path])
        return any(map(self._ignores_directory, directories)) \
            or self._ignores([path])

    def _ignores(self, levels):
        for ignores, regex in self._groups:
            if any(map(regex.fullmatch, levels)):
                return ignores
        return False


def _as_bytes(text):
    '''One character for each byte, because git compares bytes.'''
    return text.encode(
        'utf-8', sys.getfilesystemencodeerrors()).decode('latin-1')


def _rule(line):
    '''Returns if the rule ignores, and a regex. Directories end with "/".'''
    line = line[:-1] if line.endswith('\r') else line
    glob = line.rstrip(' ')
    if (len(glob) - len(glob.rstrip('\\'))) % 2:
        glob = line[:len(glob) + 1]  # The backslash keeps one space.
    ignores = not glob.startswith('!')
    glob = glob if ignores else glob[1:]
    end = '(?<!/)/?'
    if glob.endswith('/'):
        glob, end = glob[:-1], '(?<!/)/'
    start = '(?:.*/)?'
    if '/' in glob:
        # Git compares the plain start of a path first, and then the rest as
        # its own glob. So "**" crosses directories in "build**/a.py".
        plain, glob = re.match(r"/?((?:%s)?)(.*)" % _PLAIN, glob, re.S).groups()
        start = re.escape(plain)
    return ignores, start + _glob_regex(glob) + end


def _glob_regex(glob):
    regex = ''
    position = 0
    while position < len(glob):
        part = _GLOB_PART.match(glob, position)
        if not part:
            return _NOTHING  # A backslash at the end.
        position = part.end()
        kind = part.lastgroup
        if kind == 'set':
            characters, position = _character_set(glob, position)
            regex += characters
        else:
            regex += {'directories': '(?:.*/)?', 'everything': '.*',
                      'stars': '[^/]*', 'any': '[^/]'
                      }.get(kind) or re.escape(part[kind])
    return regex


def _character_set(glob, start):
    '''Returns the regex of the set, and the position after it.'''
    negated = glob.startswith(('!', '^'), start)
    first = position = start + negated
    characters = '/'
    while position == first or not glob.startswith(']', position):
        member = _SET_MEMBER.match(glob, position)
        if not member:
            return _NOTHING, len(glob)
        position = member.end()
        if member['one']:
            characters += re.escape(member['one'])
        elif member['low']:
            low, high = member['low'][-1], member['high'][-1]
            # The first character counts in a reversed range too.
            characters += re.escape(low) + '-' + re.escape(max(low, high))
        elif member['kind'] in _CHARACTER_KINDS:
            characters += _CHARACTER_KINDS[member['kind']]
        else:
            return _NOTHING, len(glob)
    return '(?!/)[%s%s]' % ('^' if negated else '', characters), position + 1
