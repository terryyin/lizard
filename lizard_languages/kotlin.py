'''
Language parser for Apple Swift
'''

from itertools import compress

from . import swift
from .clike import CCppCommentsMixin
from .code_reader import CodeReader, _previous_code
from .kotlin_literals import (INTERPOLATION_CLOSE, INTERPOLATION_OPEN, TemplateText,
                              TemplateTokens, literal_tokens, may_have_nested_comment)
from .kotlin_states import KotlinExpressionBody, KotlinStates
from .swift import SwiftReplaceLabel


_QUOTED_NAME = r"`[^`\r\n]+`"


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
        # Kotlin has optional semicolons, so the end of a line can end an
        # expression body. Ending it here, before the next token is counted,
        # counts that token in the enclosing scope.
        # A body starts after `=`, never at the start of a line, so lines
        # are tracked only while a body is open.
        bodies = self._expression_bodies
        line_start = False
        enders = KotlinExpressionBody.ENDERS
        statement_ends = self._statement_ends
        tokens = self._mark_labels(tokens)
        interpolation_scopes = []
        for index, token in enumerate(tokens):
            if token is INTERPOLATION_OPEN:
                interpolation_scopes.append((len(bodies), line_start))
                line_start = False
                yield token
                continue
            if token is INTERPOLATION_CLOSE:
                outer_bodies, line_start = interpolation_scopes.pop()
                while len(bodies) > outer_bodies:
                    bodies[-1].end()
                yield token
                continue
            outer_bodies = interpolation_scopes[-1][0] if interpolation_scopes else 0
            if len(bodies) > outer_bodies:
                if token == '\n':
                    line_start = True
                elif ((line_start or token in enders)
                      and not (line_start and token[:2] in ('//', '/*'))):
                    ended = False
                    while len(bodies) > outer_bodies and bodies[-1].ends_before(token, line_start, tokens, index):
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

    def _mark_labels(self, tokens):
        tokens = self.mark_member_names(
            tokens, self._BEFORE_MEMBER_NAME,
            line_breaks=self._MEMBER_ACCESS_SPANS_LINES,
            type_parameters=self._TYPE_PARAMETERS_BEFORE_NAME)
        labels = {token for token in self.conditions if token.isalpha()}
        labels.update(self._DECLARATION_LABELS)
        # Keyword labels are rare. Check their neighbors only at their positions.
        for index in compress(range(len(tokens)), map(labels.__contains__, tokens)):
            previous = _previous_code(tokens, index, line_breaks=True)
            if previous < 0 or tokens[previous] not in ('(', ','):
                continue
            colon = swift._next_significant(tokens, index + 1)
            if colon is not None and swift.is_identifier(tokens[colon]):
                colon = swift._next_significant(tokens, colon + 1)
            if colon is not None and tokens[colon] == ':':
                tokens[index] = '_' + tokens[index]
        return tokens

    def implied_semicolons(self, tokens):
        if self._statement_ends is None:
            self._statement_ends = _ExpressionBodyEnds()
        return tokens, self._statement_ends

    @staticmethod
    def generate_tokens(source_code, addition='', token_class=None):
        addition = (
            "|" + _QUOTED_NAME +
            r"|\w+\?" +
            r"|\w+\!!" +
            r"|\?\?" +
            r"|\?:" +
            addition
        )
        if '${' in source_code:
            return TemplateTokens(literal_tokens(source_code, addition))
        if '"""' in source_code or '$$"' in source_code or may_have_nested_comment(source_code):
            return literal_tokens(source_code, addition)
        return CodeReader.generate_tokens(source_code, addition)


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
