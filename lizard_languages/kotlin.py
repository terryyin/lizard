'''
Language parser for Apple Swift
'''

import re

from .clike import CCppCommentsMixin
from .code_reader import CodeReader
from .kotlin_states import KotlinExpressionBody, KotlinStates
from .swift import SwiftReplaceLabel


# Raw strings may end in extra quotes: `"""a""""` holds `a"`.
_RAW_STRING = r'""".*?""""*'
_QUOTED_NAME = r"`[^`\r\n]+`"
_KOTLIN_TRIVIA = re.compile(
    r'//[^\n]*|' + _RAW_STRING + r'|"(?:\\.|[^"\\])*"|'
    r"'(?:\\.|[^'\\])*'|" + _QUOTED_NAME + r"|/\*", re.S)
_COMMENT_DELIMITER = re.compile(r'/\*|\*/')


def _flatten_nested_comments(source):
    """Preserve positions while hiding inner closers from the shared lexer."""
    if '/*' not in source:
        return source
    pieces = []
    start = 0
    offset = 0
    while True:
        match = _KOTLIN_TRIVIA.search(source, offset)
        if match is None:
            break
        offset = match.end()
        if match.group() != '/*':
            continue
        depth = 1
        for delimiter in _COMMENT_DELIMITER.finditer(source, match.end()):
            depth += 1 if delimiter.group() == '/*' else -1
            if depth == 0:
                end = delimiter.end()
                pieces.append(source[start:match.end()])
                pieces.append(source[match.end():end - 2].replace('*/', '* '))
                pieces.append('*/')
                start = end
                offset = end
                break
        else:
            break
    pieces.append(source[start:])
    return ''.join(pieces)


class KotlinReader(CodeReader, CCppCommentsMixin, SwiftReplaceLabel):
    # pylint: disable=R0903

    ext = ['kt', 'kts']
    language_names = ['kotlin']
    reuse_if_for_plain_else = True

    # Separated condition categories
    _control_flow_keywords = {'if', 'for', 'while', 'catch'}
    _logical_operators = {'&&', '||'}
    _case_keywords = set()  # Kotlin uses 'when' expressions, not case
    _ternary_operators = {'?:'}  # Elvis operator
    # `flow.catch { }`, `Promise::catch`, `fun catch()` and
    # `fun <T> catch()` name a member, also across a line break.
    _BEFORE_MEMBER_NAME = frozenset(('.', '::', 'fun'))
    _MEMBER_ACCESS_SPANS_LINES = True
    _TYPE_PARAMETERS_BEFORE_NAME = True

    def __init__(self, context):
        super(KotlinReader, self).__init__(context)
        self._expression_bodies = []
        self._statement_ends = None
        self.parallel_states = [KotlinStates(context, expression_bodies=self._expression_bodies)]

    def preprocess(self, tokens):
        # Kotlin has optional semicolons, so the end of a line can end an
        # expression body. Ending it here, before the next token is counted,
        # counts that token in the enclosing scope.
        # A body starts after `=`, never at the start of a line, so lines
        # are tracked only while a body is open.
        bodies = self._expression_bodies
        line_start = False
        enders = KotlinExpressionBody.ENDERS
        statement_ends = self._statement_ends
        tokens = SwiftReplaceLabel.preprocess(self, tokens)
        for index, token in enumerate(tokens):
            if bodies:
                if token == '\n':
                    line_start = True
                elif ((line_start or token in enders)
                      and not (line_start and token[:2] in ('//', '/*'))):
                    ended = False
                    while bodies and bodies[-1].ends_before(token, line_start, tokens, index):
                        bodies[-1].end()
                        ended = True
                    line_start = False
                    # A body that ends at a bracket or a comma is part
                    # of a statement that goes on.
                    if ended and statement_ends is not None and token not in enders:
                        statement_ends.before_token = True
                        yield token
                        statement_ends.before_token = False
                        continue
            elif line_start:
                line_start = False
            yield token
        while bodies:
            bodies[-1].end()

    def implied_semicolons(self, tokens):
        if self._statement_ends is None:
            self._statement_ends = _ExpressionBodyEnds()
        return tokens, self._statement_ends

    @staticmethod
    def generate_tokens(source_code, addition='', token_class=None):
        return CodeReader.generate_tokens(
            _flatten_nested_comments(source_code),
            "|" + _RAW_STRING +
            "|" + _QUOTED_NAME +
            r"|\w+\?" +
            r"|\w+\!!" +
            r"|\?\?" +
            r"|\?:" +
            addition
        )


class _ExpressionBodyEnds:  # pylint: disable=R0903
    '''An expression body ends without a `;` or a `}`. The extensions that
    count nested structures and nesting depth read a `;` there.'''

    before_token = False
