"""
The rules of one .gitignore file (https://git-scm.com/docs/gitignore).
Git is the reference, also where it differs from its documentation.
"""
import os
import re
from functools import lru_cache
from itertools import groupby
from operator import itemgetter

_NOTHING = '(?!)'
_PLAIN = r"[^*?\[\\]+"
_GLOB_PART = re.compile(
    r"(?P<plain>" + _PLAIN + r")|\\(?P<escaped>.)|(?P<any>\?)|(?P<set>\[)"
    r"|(?P<directories>(?:^|(?<=/))(?:\*\*+/)+)"
    r"|(?P<everything>(?:^|(?<=/))\*\*+(?=\\/|\Z))"
    r"|(?P<stars>\*+)", re.S)
_SET_MEMBER = re.compile(
    r"(?P<low>\\.|[^\\])-(?P<high>\\.|[^\]\\])"
    r"|\\?(?P<one>.)", re.S)
_ONE_STEP = {'[^/]*': '[^/]', '(?:.*/)?': '[^/]*/', '.*': '.'}
_CHARACTER_KINDS = {
    'alnum': 'a-zA-Z0-9', 'alpha': 'a-zA-Z', 'blank': r' \t',
    'cntrl': r'\x00-\x1f\x7f', 'digit': '0-9', 'graph': '!-~',
    'lower': 'a-z', 'print': ' -~', 'punct': r'!-/:-@\[-`{-~',
    'space': r' \t\n\r', 'upper': 'A-Z', 'xdigit': '0-9a-fA-F'}


class GitignoreRules:
    '''
    Takes lines that were read as UTF-8 with "surrogateescape". Git compares
    bytes, so rules and paths get one character for each byte.
    '''
    def __init__(self, lines):
        rules = [
            _rule(line.encode('utf-8', 'surrogateescape').decode('latin-1'))
            for line in lines if line and not line.startswith('#')]
        # The last rule that matches decides. Neighbours that agree share
        # regexes, because their order makes no difference.
        self._groups = [
            (ignores, is_name,
             re.compile('|'.join(rule[2] for rule in group), re.S))
            for _, neighbours in groupby(rules, key=itemgetter(0))
            for (ignores, is_name), group in groupby(
                sorted(neighbours), key=itemgetter(0, 1))
        ][::-1]
        self._ignores_directory = lru_cache(maxsize=None)(
            lambda directory: self._ignores([directory]))

    def match_file(self, path):
        '''A file is ignored when it or one of its directories is.'''
        path = os.fsencode(path).decode('latin-1')
        directories = [
            path[:i + 1] for i, char in enumerate(path) if char == '/']
        if path.startswith('../'):
            # Git has no answer outside the directory of the .gitignore.
            # There the last rule that matches the file or a directory decides.
            return self._ignores(directories + [path])
        return any(map(self._ignores_directory, directories)) \
            or self._ignores([path])

    def _ignores(self, levels):
        for ignores, is_name, regex in self._groups:
            for level in levels:
                start = level.rfind('/', 0, -1) + 1 if is_name else 0
                if regex.fullmatch(level, start):
                    return ignores
        return False


def _rule(line):
    '''
    Returns if the rule ignores, if it is for the last name of a path only,
    and its regex. Directories end with "/".
    '''
    line = line[:-1] if line.endswith('\r') else line
    glob = line.rstrip(' ')
    if (len(glob) - len(glob.rstrip('\\'))) % 2:
        glob = line[:len(glob) + 1]  # The backslash keeps one space.
    ignores = not glob.startswith('!')
    glob = glob if ignores else glob[1:]
    end = '(?<!/)/?'
    if glob.endswith('/'):
        glob, end = glob[:-1], '(?<!/)/'
    if '/' in glob:
        # Git compares the plain start of a path first, and then the rest as
        # its own glob. So "**" crosses directories in "build**/a.py".
        plain, glob = re.match(r"/?((?:%s)?)(.*)" % _PLAIN, glob, re.S).groups()
        return ignores, False, re.escape(plain) + _glob_regex(glob) + end
    return ignores, True, _glob_regex(glob) + end


def _glob_regex(glob):
    # Each "**" starts a section, and each "*" starts a piece of a section.
    sections = [('', [['']])]
    position = 0
    while position < len(glob):
        part = _GLOB_PART.match(glob, position)
        if not part:
            return _NOTHING  # A backslash at the end.
        position = part.end()
        kind = part.lastgroup
        if kind == 'stars':
            sections[-1][1].append(['[^/]*'])
        elif kind in ('directories', 'everything'):
            wildcard = '(?:.*/)?' if kind == 'directories' else '.*'
            sections.append((wildcard, [['']]))
        else:
            if kind == 'set':
                regex, position = _character_set(glob, position)
                if not regex:
                    return _NOTHING
            else:
                regex = '[^/]' if kind == 'any' else re.escape(part[kind])
            sections[-1][1][-1].append(regex)
    return _join([(wildcard, _join(pieces)) for wildcard, pieces in sections])


def _join(pieces):
    '''
    Joins pieces of a wildcard and the regexes after it. A piece between two
    wildcards keeps its first match, because the next wildcard reaches all
    that follows a later match. This prevents exponential time.
    '''
    regex = ''.join(pieces[0])
    for wildcard, *rest in pieces[1:-1]:
        regex += '(?:(?!{1}){0})*{1}'.format(
            _ONE_STEP[wildcard], ''.join(rest))
    return regex + ''.join(pieces[-1] if pieces[1:] else ())


def _character_set(glob, start):
    '''Returns the regex of the set or None, and the position after it.'''
    negated = glob.startswith(('!', '^'), start)
    first = position = start + negated
    end = start
    characters = '/'
    while position == first or not glob.startswith(']', position):
        if glob.startswith('[:', position):
            if end < position + 2:
                end = glob.find(']', position + 2)
            if end < 0:
                return None, len(glob)
            if end > position + 2 and glob[end - 1] == ':':
                kind = glob[position + 2:end - 1]
                if kind not in _CHARACTER_KINDS:
                    return None, len(glob)
                characters += _CHARACTER_KINDS[kind]
                position = end + 1
                continue
        member = _SET_MEMBER.match(glob, position)
        if not member:
            return None, len(glob)
        position = member.end()
        if member['one']:
            characters += re.escape(member['one'])
        else:
            low, high = member['low'][-1], member['high'][-1]
            # The first character counts in a reversed range too.
            characters += re.escape(low) + '-' + re.escape(max(low, high))
    return '(?!/)[%s%s]' % ('^' if negated else '', characters), position + 1
