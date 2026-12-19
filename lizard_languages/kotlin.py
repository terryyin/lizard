'''
Language parser for Apple Swift
'''

import re

from .clike import CCppCommentsMixin
from .code_reader import CodeReader
from .kotlin_literals import (INTERPOLATION_CLOSE, INTERPOLATION_OPEN, TemplateText,
                              TemplateTokens, code_tokens, string_tokens)
from .kotlin_states import KotlinExpressionBody, KotlinStates, _code_tokens
from .swift import SwiftReplaceLabel
from .token_pattern import compiled_token_pattern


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
        if isinstance(tokens, TemplateTokens):
            self.interpolation_braces = INTERPOLATION_OPEN, INTERPOLATION_CLOSE
            self.parallel_states[0] = _TemplateStates(self.parallel_states[0])
        return self._read_expression_bodies(tokens)

    def _read_expression_bodies(self, tokens):
        """End a body before the next statement reaches the counters."""
        bodies = self._expression_bodies
        line_start = False
        enders = KotlinExpressionBody.ENDERS
        statement_ends = self._statement_ends
        tokens = SwiftReplaceLabel.preprocess(self, tokens)
        interpolation_scopes = []
        outer_bodies = 0
        next_code = 0
        indexed = enumerate(tokens)
        for index, token in indexed:
            if token is INTERPOLATION_OPEN:
                interpolation_scopes.append((outer_bodies, line_start))
                outer_bodies = len(bodies)
                line_start = False
                yield token
                continue
            if token is INTERPOLATION_CLOSE:
                while len(bodies) > outer_bodies:
                    bodies[-1].end()
                outer_bodies, line_start = interpolation_scopes.pop()
                yield token
                continue
            if bodies and len(bodies) > outer_bodies:
                if token == '\n':
                    line_start = True
                elif line_start or token in enders or token in ('@', '<'):
                    target = index
                    if token.startswith(('//', '/*')):
                        if index < next_code or not self._is_forgive_directive(token):
                            yield token
                            continue
                        # Scan a run of comments once, even at the end of the file.
                        next_code, word = next(_code_tokens(tokens, index + 1), (len(tokens), None))
                        target = next_code
                        if word not in KotlinStates._DECLARATION_STARTS:
                            yield token
                            continue
                    ended = False
                    while len(bodies) > outer_bodies and bodies[-1].end_body_before(tokens, target, line_start):
                        ended = True
                    if target != index:
                        if not ended:
                            yield token
                            continue
                        # Close the body before the directive reaches the comment counter.
                        yield token
                        for index, token in indexed:
                            if index == target:
                                break
                            yield token
                    line_start = False
                    # A bracket or comma ends the callback, but the
                    # enclosing statement continues.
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

    def _is_forgive_directive(self, token):
        if '#lizard forgive' not in token:
            return False
        comment = (self.get_comment_from_token(token) or '').strip()
        return (comment.startswith('#lizard forgive')
                and not comment.startswith(('#lizard forgive global', '#lizard forgives('))
                and 'GENERATED CODE' not in comment)

    def implied_semicolons(self, tokens):
        if self._statement_ends is None:
            self._statement_ends = _ExpressionBodyEnds()
        return tokens, self._statement_ends

    @staticmethod
    def generate_tokens(source_code, addition='', token_class=None):
        pattern = compiled_token_pattern(
            "|" + _QUOTED_NAME +
            r"|\w+(?:\?|!!)" +
            r"|\?\?" +
            r"|\?:" +
            addition
        )
        if '${' in source_code:
            return TemplateTokens(string_tokens(source_code, pattern))
        if '"""' in source_code or '$$"' in source_code:
            return string_tokens(source_code, pattern)
        return code_tokens(pattern, _flatten_nested_comments(source_code), 0, len(source_code))


class _TemplateStates:
    """Read each interpolation in its own state. Pass the whole string to its owner."""

    def __init__(self, state):
        self.states = [state]
        self.owners = []

    def __call__(self, token):
        state = self.states[-1]
        if token is INTERPOLATION_OPEN:
            self.owners.append(state.context.current_function)
            self.states.append(state.statemachine_clone())
        elif token is INTERPOLATION_CLOSE:
            self.states.pop().statemachine_before_return()
            owner = self.owners.pop()
            context = state.context
            if owner in context.stacked_functions:
                while context.current_function is not owner:
                    state.fold_into_enclosing_function()
        elif isinstance(token, TemplateText):
            if token.literal is not None:
                state(token.literal)
        else:
            state(token)

    def statemachine_before_return(self):
        for state in reversed(self.states):
            state.statemachine_before_return()


class _ExpressionBodyEnds:  # pylint: disable=R0903
    '''An expression body ends without a `;` or a `}`. The extensions that
    count nested structures and nesting depth read a `;` there.'''

    before_token = False
