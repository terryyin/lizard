"""Tokenize Perl's slash operators and quote-like literals."""

import re
from itertools import repeat
from typing import NamedTuple

from .token_pattern import compiled_token_pattern


_REGEX_FLAGS = {
    '/': re.compile(r'[msixpodualngc]*'),
    'm': re.compile(r'[msixpodualngc]*'),
    'qr': re.compile(r'[msixpodualn]*'),
    's': re.compile(r'[msixpodualngcer]*'),
    'tr': re.compile(r'[cdsr]*'),
    'y': re.compile(r'[cdsr]*'),
}
_PAIRED_DELIMITERS = {'(': ')', '[': ']', '{': '}', '<': '>'}
_TWO_PART_QUOTES = frozenset(('s', 'tr', 'y'))
_SPACE = re.compile(r'\s*')
_COMMENT_SPACE = re.compile(r'\s+(?:#[^\n]*\s*)*')
_LITERAL = re.compile(r'.+', re.DOTALL)
_HEREDOC = re.compile(
    r"""<<(?P<indent>~?)(?:(?P<bare>\\?\w+)|[ \t]*(?P<quote>['"`])(?P<quoted>[^\n]*?)(?P=quote))""")
# Perl reads `print $fh <<A` as a heredoc, but `print $n<<A` and `print $n << 'A'` as shifts.
_PRINT_TO_SCALAR = re.compile(r'\$[^\W\d]\w*[ \t]+<<(?=\S)')
_GLOB_OR_READLINE = re.compile(r'\*\w+|<<>>|<(?:\\[^\n]|[^<>\\\n])*>')
_FORMAT_SPACE = r'\s*(?:\#[^\n]*\n\s*)*'
_FORMAT_NAME = r"(?:::|')?(?:\w+(?:::|'))*\w+"
_FORMAT_HEADER = re.compile(
    rf"format(?:(?=[\s#]){_FORMAT_SPACE}{_FORMAT_NAME})?{_FORMAT_SPACE}=[ \t\r]*(?:\#[^\n]*)?\n")
_FORMAT_LINE = re.compile(r'[^\n]*')
_FORMAT_END = re.compile(r'\.[ \t\r]*')
_FORMAT_FIELD = re.compile(r'[@^]')
_FORMAT_STATEMENT_START = frozenset(('', ';', '{', '}', ':'))
# `$::print` is read as `$:`, `:` and `print`, so a ':' does not show that `print` starts a statement.
_PRINT_STATEMENT_START = _FORMAT_STATEMENT_START - {':'}
# Remembered instead of '$' after a `print` that starts a statement. `my print $n` declares $n.
_PRINT_SIGIL = '$ '
_SIGILS = frozenset(('$', '@', '%', '&', '$#', _PRINT_SIGIL))
NAME_PREFIXES = _SIGILS | frozenset(('->', '::'))
# Remembered instead of '::' so that Carp::croak still takes a term. $Carp::croak does not.
_CARP_PREFIX = 'Carp::'
_TERM_PREFIX = frozenset((
    'if', 'elsif', 'unless', 'while', 'until', 'for', 'foreach', 'when', 'given',
    'and', 'or', 'xor', 'not', 'return', 'split', 'grep', 'map', 'print', 'say',
    'die', 'warn', 'croak', 'confess', 'carp', 'cluck', 'defined', 'length', 'scalar', 'eval', 'push', 'unshift',
))
_TERM_END = frozenset((')', ']', '}', '++', '--'))
_TOKEN_ADDITION = (
    r"|[^\S\n]+|[\n(){}\[\],;]"
    r"|\#[^\n]*"
    r"|\$\#(?=\$|\w|\{)|\$\$(?=[\[\]])|\$(?:\^[A-Z]|[\[\]!@?/'\"`\\<>|&+.,;:\-=~*%])"
    r"|`(?:\\.|[^`\\])*`"
    r"|(?P<perl_quote>(?<!<)<(?!=|<=)|\*(?=\w)|//=?|/=?|(?:q[qwxr]?|tr|[msy])\b)"
    r"|(?P<perl_format>format\b)"
)


class FormatBoundary(str):
    """Opaque picture text next to a value expression or the closing dot."""

    def __new__(cls, text, after_value):
        token = super().__new__(cls, text)
        token.after_value = after_value
        return token


class FormatValue(FormatBoundary):
    """A picture followed by an executable value expression."""


class FormatEnd(FormatBoundary):
    """The closing dot of a format declaration."""


class _EvaluatedReplacement(NamedTuple):
    start: int
    stop: int
    quote_end: int


def perl_tokens(source, addition, token_class, documentation):
    pattern = compiled_token_pattern(
        r'|(?P<perl_documentation>' + documentation + ')' + addition + _TOKEN_ADDITION, source)
    return _tokens_in_span(source, pattern, token_class, 0, len(source))


def _tokens_in_span(source, pattern, token_class, start, stop, *, value_depth=None):  # pylint: disable=R0912
    previous = before_previous = ''
    heredocs = []
    while True:
        for match in pattern.finditer(source, start, stop):
            group = match.lastgroup
            token = match[0]
            if heredocs and token == '\n':
                # Keep the body and terminator as a multiline literal for NLOC.
                start = match.start()
                for label, indented in heredocs:
                    start = _heredoc_end(source, start + 1, stop, label, indented)
                yield _literal_token(source, match.start(), start, token_class)
                heredocs.clear()
                break
            if value_depth is not None:
                # A picture resumes at a newline outside braces and brackets.
                if token == '\n' and value_depth == 0:
                    yield token_class(match) if token_class else token
                    return match.end()
                value_depth += (token in ('{', '[')) - (token in ('}', ']'))
            literal_end = None
            if group is None:
                pass    # Most tokens need no further reading.
            elif group == 'perl_documentation':
                yield from repeat('\n', token.count('\n'))
                continue
            elif group == 'perl_format':
                if previous in _FORMAT_STATEMENT_START and (
                        header := _FORMAT_HEADER.match(source, match.start(), stop)):
                    start = yield from _format_tokens(source, pattern, token_class, header)
                    before_previous, previous = previous, ';'
                    break
            elif group == 'perl_quote':
                literal_end = _quote_end(source, match, previous, before_previous, heredocs)
                if isinstance(literal_end, _EvaluatedReplacement):
                    yield from _evaluated_tokens(source, pattern, token_class, match.start(), literal_end)
                    before_previous, previous = previous, None
                    start = literal_end.quote_end
                    break
                if literal_end is not None and literal_end != match.end():
                    # The pattern matched only the opener. Resume after the literal.
                    start = literal_end
                    yield _literal_token(source, match.start(), start, token_class)
                    before_previous, previous = previous, None
                    break
            yield token_class(match) if token_class else token
            if not (token.isspace() or token and token[0] == '#'):
                if token == '::' and previous == 'Carp' and before_previous not in NAME_PREFIXES:
                    token = _CARP_PREFIX
                elif token == '$' and previous == 'print' and before_previous in _PRINT_STATEMENT_START:
                    token = _PRINT_SIGIL
                before_previous, previous = previous, token if literal_end is None else None
        else:
            return stop


def _format_tokens(source, pattern, token_class, header):
    start, picture, stop = header.start(), header.end(), header.endpos
    after_value = False
    while picture < stop:
        end = _FORMAT_LINE.match(source, picture, stop).end()
        next_line = min(end + 1, stop)
        if _FORMAT_END.fullmatch(source, picture, end):
            yield _format_text(source, token_class, (start, end), FormatEnd, after_value=after_value)
            return end
        if source[picture] == '#':
            # A picture comment at the start of a span must stay out of the
            # Perl comment processor, which also handles Lizard directives.
            if start == picture:
                yield '\n'
                start = next_line
        elif _FORMAT_FIELD.search(source, picture, end):
            yield _format_text(source, token_class, (start, end), FormatValue, after_value=after_value)
            after_value = True
            yield '\n'
            next_line = yield from _tokens_in_span(source, pattern, token_class, next_line, stop, value_depth=0)
            start = next_line
        picture = next_line
    if start < stop:
        yield _format_text(source, token_class, (start, stop))
    return stop


def _format_text(source, token_class, span, boundary=None, *, after_value=False):
    if token_class:
        return token_class(_LITERAL.match(source, *span))
    start, end = span
    text = source[start:end]
    return boundary(text, after_value) if boundary else text


def _evaluated_tokens(source, pattern, token_class, start, replacement):
    # Emit one token for the substitution itself, then lex only the /e code.
    yield _literal_token(source, start, replacement.start, token_class)
    yield from _tokens_in_span(source, pattern, token_class, replacement.start, replacement.stop)


def _literal_token(source, start, end, token_class):
    if token_class:
        return token_class(_LITERAL.match(source, start, end))
    return source[start:end]


def _quote_end(source, match, previous, before_previous, heredocs):
    token = match[0]
    if token[0].isalpha():
        return _quote_operator_end(source, match, previous)
    if not _expects_term_after(previous, before_previous):
        if token == '<' and before_previous == _PRINT_SIGIL and _prints_to_scalar(source, match.start()):
            return _heredoc_opener_end(source, match.start(), match.endpos, heredocs)
        return None
    if token.startswith('/'):
        return _delimited_quote_end(source, '/', match.start(), match.endpos)
    term = _GLOB_OR_READLINE.match(source, match.start(), match.endpos)
    if term:
        return term.end()
    return _heredoc_opener_end(source, match.start(), match.endpos, heredocs)


def _prints_to_scalar(source, start):
    opener = _PRINT_TO_SCALAR.match(source, source.rfind('$', 0, start))
    return opener is not None and opener.end() == start + 2


def _heredoc_opener_end(source, start, stop, heredocs):
    heredoc = _HEREDOC.match(source, start, stop)
    if heredoc:
        label = heredoc['bare'].lstrip('\\') if heredoc['bare'] else heredoc['quoted']
        heredocs.append((label, bool(heredoc['indent'])))
        return heredoc.end()
    return None


def _quote_operator_end(source, match, previous):
    if previous in NAME_PREFIXES or previous in ('package', 'sub'):
        return None
    if match[0] == 's' and previous == '-' and source[match.start() - 1] == '-':
        return None  # The -s file test.

    stop = match.endpos
    start = _SPACE.match(source, match.end(), stop).end()
    delimiter = source[start:min(start + 1, stop)]
    if not delimiter or delimiter.isalnum() or delimiter in '_)]}':
        return None
    if source.startswith('=>', start) or (delimiter == '#' and start != match.end()):
        return None
    return _delimited_quote_end(source, match[0], start, stop)


def _expects_term_after(token, previous):
    if token is None:
        return False
    if not token:
        return True
    if token[0].isalnum() or token[0] == '_':
        return token in _TERM_PREFIX and previous not in NAME_PREFIXES
    return token not in _TERM_END and token[0] not in "\"'`" and not (
        token.startswith('$') and token not in _SIGILS)


def _delimited_quote_end(source, operator, start, stop):
    end = _skip_delimited(source, start, stop)
    if end is None:
        return None
    if operator in _TWO_PART_QUOTES:
        if source[start] in _PAIRED_DELIMITERS:
            # Whitespace before a hash makes it a comment. An adjacent
            # hash can still be the replacement delimiter.
            spacing = _COMMENT_SPACE.match(source, end, stop)
            replacement = spacing.end() if spacing else end
        else:
            replacement = end - 1
        end = _skip_delimited(source, replacement, stop)
        if end is None:
            return None

    flags = _REGEX_FLAGS.get(operator)
    quote_end = flags.match(source, end, stop).end() if flags else end
    if operator == 's' and 'e' in source[end:quote_end]:
        return _EvaluatedReplacement(replacement + 1, end - 1, quote_end)
    return quote_end


def _skip_delimited(source, start, stop):
    if start == stop:
        return None
    opening = source[start]
    closing = _PAIRED_DELIMITERS.get(opening, opening)
    depth = 1
    index = start + 1
    while index < stop:
        char = source[index]
        if char == closing:
            depth -= 1
            if depth == 0:
                return index + 1
        elif char == '\\':
            index += 1
        elif char == opening:
            depth += 1
        index += 1
    return None


def _heredoc_end(source, start, stop, label, indented):
    while start < stop:
        newline = source.find('\n', start, stop)
        end = stop if newline == -1 else newline
        line = source[start:end].rstrip('\r')
        if (line.lstrip(' \t') if indented else line) == label:
            return end
        start = end + 1
    return stop
