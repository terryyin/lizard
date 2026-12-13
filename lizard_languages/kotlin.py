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

    def nesting_depth_tokens(self, tokens, loops):
        """An if body lasts until its else or the end of the statement."""
        context = self.context
        previous = None
        matched_if = False
        needs_operand = False
        delimiters = loops | {'do', 'else', '(', ')', '[', ']', '{', '}'}
        # Skip statement checks only while the same function has no pending body.
        idle = context.current_function
        for token in tokens:
            if context.current_function is idle and token not in delimiters:
                previous = token
                yield token
                continue
            function = context.current_function
            if token == 'else':
                # Only an "else if" reuses the matched decision.
                matched_if = bool(context.close_expression('branch'))
            elif function is not idle:
                if previous == 'else' and token != 'if' and matched_if:
                    context.close_level()
                if self._ends_body(previous, token, needs_operand):
                    while context.close_expression('branch'):
                        pass
                    if function.levels_awaiting_body:
                        context.end_statement()
                if previous == 'do' and token != 'while':
                    context.open_level()
                # In `mask and bits`, only `and` needs another operand.
                needs_operand = (not needs_operand and not context.newline
                                 and token.isidentifier() and self._is_infix_receiver(previous))
            if token in ('(', '['):
                context.open_expression(previous if previous in self._control_flow_keywords else None)
                idle = function
            elif token == '{':
                context.open_block()
                idle = function
            elif token == 'do':
                context.open_expression('do')
                idle = None
            elif token in loops and not getattr(token, 'is_member_name', False):
                if token != 'if' or previous != 'else':
                    context.open_level()
                idle = None
            else:
                if token in (')', ']'):
                    header = context.close_expression()
                    needs_operand = bool(header)
                    if header == 'if':
                        context.open_expression('branch')
                    elif header == 'while' and context.close_expression('do'):
                        needs_operand = False
                elif token == '}' and context.close_block() < 0:
                    context.reset_nd_complexity()
                if function.nesting_depth and (function.levels_awaiting_body or context.in_expression('branch')):
                    idle = None
                else:
                    idle = function
            previous = token
            yield token

    def _ends_body(self, previous, token, needs_operand):
        if token in ('}', ')', ']', ';') or (previous == 'else' and token == '->'):
            return True
        # A comma in mapOf<K, V> does not end the enclosing branch.
        if token == ',':
            return self.context.in_expression(None)
        return ((self.context.newline or token == 'while') and not needs_operand
                and self._starts_statement(previous, token))

    @staticmethod
    def _is_infix_receiver(token):
        # In `return and`, the name is the return value.
        return (token is not None and token not in ('return', 'throw', 'else', 'do', 'in', 'is', 'as')
                and (token.isidentifier() or token in (')', ']', '}')
                     or token[0] in '"\'0123456789`'))

    @staticmethod
    def _starts_statement(previous, token):
        return (previous not in ('if', 'while', 'for', 'catch', 'else', '=', '+=', '-=', '.', '?:', '&&', '||',
                                 '+', '-', '*', '/', '%', '==', '!=', '===', '!==', '<', '>', '<=',
                                 '>=', 'in', 'is', 'as', '->', 'throw', ',', ':', '@')
                and token not in (',', '.', '?', '?:', '&&', '||', 'as', 'catch', 'finally'))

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
