'''
Language parser for Apple Swift
'''

import re

from .clike import CCppCommentsMixin
from .code_reader import CodeReader
from .kotlin_states import KotlinStates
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

    def nesting_depth_tokens(self, tokens):
        """Match else to the nearest if in this group, even after a braced arm."""
        context = self.context
        groups = []
        branches = previous = alternate = None
        after_header = False
        line = 0
        for token in tokens:
            if previous == 'else' and token != 'if':
                context.clear_prev_was_else()
            if branches is not None and (token == '}' or (
                    not after_header and line != context.current_line - token.count('\n')
                    and self._starts_statement(groups, previous, token))):
                context.end_statement()
                branches = None
            after_header = False
            if token in ('(', '[', '{'):
                levels = None
                if token == '(' and previous in self._control_flow_keywords:
                    levels = context.current_function.levels_awaiting_body
                groups.append((token, branches, levels))
                branches = None
            elif token in (')', ']', '}') and groups:
                _, branches, levels = groups.pop()
                after_header = levels is not None
                if after_header and branches:
                    # A lambda inside the condition can consume the pending levels.
                    context.resume_branch(levels)
            elif token == 'else':
                alternate = branches.pop() if branches else None
            elif token == 'if':
                if branches is None:
                    branches = []
                if previous == 'else' and alternate is not None:
                    context.resume_branch(alternate)
                    branches.append(alternate)
                else:
                    branches.append(context.current_function.levels_awaiting_body + 1)
            previous, line = token, context.current_line
            yield token

    @staticmethod
    def _starts_statement(groups, previous, token):
        return ((not groups or groups[-1][0] == '{')
                and previous not in ('if', 'while', 'for', 'catch', 'else', '=', '.', '?:', '&&', '||',
                                     '+', '-', '*', '/', '%', '==', '!=', '===', '!==', '<', '>', '<=',
                                     '>=', 'in', 'is', 'as', '->', 'throw', ',', ':')
                and token not in ('else', '.', '?', '?:', '&&', '||', 'as', 'catch', 'finally'))

    def __init__(self, context):
        super(KotlinReader, self).__init__(context)
        self.parallel_states = [KotlinStates(context)]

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
