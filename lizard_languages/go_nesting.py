'''
Nesting depth of Go headers and clauses
'''

import re

from .go_function import SIGNATURE_KEYWORDS, explicit_type_braces, signature_token


# An if or for header keeps its nesting level until its body brace.
HEADER_KEYWORDS = ('if', 'for')
# A clause of a switch or select. Only a case opens a level.
_CLAUSE_KEYWORDS = ('case', 'default')
# A bracket after an operand can index it. After these tokens a new
# operand can start with an explicit type. An element type follows 'chan'.
# The shared pattern splits '&^', '<<', '>>' and '<-'. A custom tokenizer
# can add them as single tokens.
_OPERAND_STARTS = frozenset((
    'if', 'for', 'range', 'chan', ';', '(', '[', '{', ',', ':', '=', ':=',
    '&&', '||', '==', '!=', '<', '<=', '>', '>=',
    '+', '-', '*', '/', '%', '&', '|', '^', '&^', '<<', '>>', '<-', '!',
    '+=', '-=', '&=', '|=', '^=', '<<=', '>>=',
))
_LOOKAHEAD_WORDS = SIGNATURE_KEYWORDS + ('map', 'struct', 'interface')
_LOOKAHEAD_TOKENS = frozenset(_LOOKAHEAD_WORDS + ('[',))
# This also finds a word inside a longer name. That only costs the shortcut.
_ANY_LOOKAHEAD_WORD = re.compile('|'.join(_LOOKAHEAD_WORDS))


def _plain_header_pattern():
    """Match up to the first brace of a header, if that is outside parentheses.

    Parentheses can nest two deep. Brackets, strings and comments do not match.
    The parts start with different characters, so a failing match takes time in
    proportion to its length.
    """
    plain = r'''[^{}()\[\]"'`/]*'''
    text = plain
    for _ in range(2):
        text = plain + r'(?:\(' + text + r'\)' + plain + ')*'
    return re.compile(text + r'\{')


_PLAIN_HEADER = _plain_header_pattern()


class _HeaderBrace(str):
    """A brace that cannot open the body of an if or for header around it."""

    is_header_brace = True


class GoNestingDepthMixin:  # pylint: disable=R0903
    """The part of the Go reader that the nesting depth extension uses."""

    # The words that the extension must see. 'while' or 'def' is a plain name in Go.
    loops = frozenset(HEADER_KEYWORDS + _CLAUSE_KEYWORDS)

    def handle_nesting_boundary(self, token):
        """Keep a header open until its body, and a clause until it ends.

        Semicolons and literal braces inside an if or for header belong to
        the header. A clause ends at the next clause or with its switch.
        """
        # Most of the depth tokens are parentheses.
        if token in ('(', ')'):
            return False
        function = self.context.current_function
        if token in HEADER_KEYWORDS:
            function.go_header_braces = 0
        elif token in ('{', '}', ';'):
            braces = getattr(function, 'go_header_braces', None)
            if braces is None:
                return False
            if token == ';':
                return True
            if token == '}':
                function.go_header_braces -= 1
                return True
            if braces or function.condition_depth or getattr(token, 'is_header_brace', False):
                function.go_header_braces += 1
                return True
            # The body brace takes ownership of the pending level of the header.
            function.go_header_braces = None
        elif token in _CLAUSE_KEYWORDS:
            blocks = function.block_levels
            if blocks:
                # The block of the switch owns the level of its open clause.
                level = int(token == 'case')
                self.context.add_nd_condition(level - blocks[-1])
                blocks[-1] = level
            return True
        return False


def first_brace_is_body(keyword, function):
    """Tell if the header after the matched keyword has no brace to mark."""
    if function.condition_depth:
        return False
    header = _PLAIN_HEADER.match(keyword.string, keyword.end())
    return header is not None and not _ANY_LOOKAHEAD_WORD.search(header[0])


def mark_header_braces(matches, token_class, last_token=None, header=None):
    """Mark the braces of explicit types, and those directly inside brackets.

    With a header, stop after the brace that takes its level. Function
    literals nested in the header are read through. Without one, read the
    rest of the source.
    """
    type_braces = set()
    # The open brackets and braces around the token. Only the nearest counts:
    # a function literal inside brackets has blocks of its own.
    enclosing = []
    for match in matches:
        token = token_class(match) if token_class else match[0]
        if token.isspace():
            # A line break can separate the initializer from the test.
            if token == '\n':
                last_token = ';'
            yield token
            continue
        if token and token[0] == '/' and token.startswith(('//', '/*')):
            if '\n' in token:
                last_token = ';'
            yield token
            continue
        if token in _LOOKAHEAD_TOKENS:
            if token in SIGNATURE_KEYWORDS:
                token = signature_token(token, match)
            else:
                if last_token in _OPERAND_STARTS:
                    type_braces.update(explicit_type_braces(
                        match.re.finditer(match.string, match.start())))
                if token == '[':
                    enclosing.append(token)
        elif token == '{':
            if match.start() in type_braces or enclosing[-1:] == ['[']:
                type_braces.discard(match.start())
                token = _HeaderBrace(token)
            enclosing.append(token)
        elif token in (']', '}') and enclosing:
            enclosing.pop()
        last_token = token
        yield token
        if header is not None and header.go_header_braces is None:
            return
