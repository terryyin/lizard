'''
Language parser for Apple Swift
'''

import re
from operator import itemgetter

from .clike import CCppCommentsMixin
from .code_reader import CodeReader
from .kotlin_expression_body import _code_tokens
from .kotlin_literals import (INTERPOLATION_CLOSE, INTERPOLATION_OPEN, TemplateText,
                              TemplateTokens, string_tokens)
from .kotlin_states import KotlinStates
from .swift import SwiftReplaceLabel
from .token_pattern import compiled_token_pattern, tokens_from_matches


# Raw strings may end in extra quotes: `"""a""""` holds `a"`.
_RAW_STRING = r'""".*?""""*'
_QUOTED_NAME = r"`[^`\r\n]+`"
_WORD_SUFFIX = r'(?:\?|!!)'
_KOTLIN_TOKENS = '|' + _QUOTED_NAME + r'|\w+' + _WORD_SUFFIX + r'|\?\?|\?:'
# Leave numbers and compound operators to the shared pattern. A name can
# include a nullable or non-null suffix, even before a member access.
_COMMON_TOKENS = r'|[(){}\[\],;\n]|[^\S\n]+|[^\W\d]\w*' + _WORD_SUFFIX + '?'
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


_BODY_TOKENS = frozenset(('else', 'do', 'while', '(', ')', '[', ']', '}', ';', ','))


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
        """Track groups and braceless bodies before shared depth handling."""
        context = self.context
        previous = None
        matched_if = False
        needs_operand = False
        for token in tokens:
            if token not in _BODY_TOKENS and previous not in ('else', 'do') and not context.newline:
                # No boundary or group: only the operand state can change.
                # A name after a separator cannot be an infix operator.
                needs_operand = (previous not in {'.', '::', '(', '[', '{', ',', ':', '=', '->'}
                                 and token.isidentifier() and not needs_operand
                                 and self._is_infix_receiver(previous))
                if token is INTERPOLATION_OPEN:
                    # Hold the levels around the template until it closes.
                    context.open_expression(None)
                previous = token
                yield token
                continue
            if previous == 'else' and token != 'if':
                context.clear_prev_was_else()
                if matched_if:
                    context.close_level()
            if token == 'else':
                # Only an "else if" reuses the matched decision.
                matched_if = bool(context.close_expression('branch'))
            # No body can end before the first decision. A later branch
            # can still be pending at depth zero after a semicolon.
            elif (context.current_function.max_nesting_depth and context.has_pending_body('branch')
                  and self._ends_body(previous, token, needs_operand)):
                while context.close_expression('branch'):
                    pass
                context.end_statement()
            if previous == 'do' and token != 'while':
                # Count the body until its closing brace or the trailing while.
                context.open_level()
            if token in ('(', '['):
                context.open_expression(previous if previous in self._control_flow_keywords else None)
                needs_operand = False
            elif token in (')', ']'):
                header = context.close_expression()
                needs_operand = bool(header)
                if header == 'if':
                    context.open_expression('branch')
                elif header == 'while' and context.close_expression('do'):
                    needs_operand = False
            else:
                if token == 'do':
                    context.open_expression('do')
                # A word can start a body, as in `return@run try`.
                # In `mask and bits`, only `and` needs another operand.
                needs_operand = (token.isidentifier() and not needs_operand and not context.newline
                                 and self._is_infix_receiver(previous))
            previous = token
            yield token
            if token is INTERPOLATION_CLOSE:
                context.close_expression()

    def _ends_body(self, previous, token, needs_operand):
        if token in ('}', ')', ']', ';') or (previous == 'else' and token == '->'):
            return True
        # A comma in mapOf<K, V> does not end the enclosing branch.
        if token == ',':
            return self.context.in_argument_group()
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
                                 '>=', 'in', 'is', 'as', 'as?', '->', 'throw', ',', ':', '@')
                and token not in (',', '.', '?', '?:', '&&', '||', 'as', 'as?', 'catch', 'finally'))

    def __init__(self, context):
        super(KotlinReader, self).__init__(context)
        self._expression_bodies = []
        self._statement_ends = None
        self._templates = None
        self.parallel_states = [KotlinStates(
            context, expression_bodies=self._expression_bodies)]

    def preprocess(self, tokens):
        if isinstance(tokens, TemplateTokens):
            # The extensions look for the braces before they read a token.
            self.interpolation_braces = INTERPOLATION_OPEN, INTERPOLATION_CLOSE
            self._templates = _TemplateStates(self.parallel_states[0], self._expression_bodies)
        return self._end_expression_bodies(tokens)

    def __call__(self, tokens, reader):
        if self._templates is None:
            return super().__call__(tokens, reader)
        return self._templates.read(tokens, self)

    def _end_expression_bodies(self, tokens):
        """Offer each significant token to the innermost open expression
        before the counters charge it. The body decides whether it ends."""
        bodies = self._expression_bodies
        line_start = ended_statement = False
        next_code = 0
        tokens = SwiftReplaceLabel.preprocess(self, tokens)
        for index, token in enumerate(tokens):
            if token == '\n':
                line_start = True
            elif not token.startswith(('//', '/*')):
                if bodies:
                    while bodies:
                        body = bodies[-1]
                        if not body.end_body_before(
                                tokens, index, line_start):
                            break
                        ended_statement = (
                            ended_statement or body.statement_ended)
                line_start = False
                if ended_statement:
                    ended_statement = False
                    statement_ends = self._statement_ends
                    if statement_ends is not None:
                        statement_ends.before_token = True
                        yield token
                        statement_ends.before_token = False
                        continue
            elif bodies and line_start and index >= next_code and self._is_forgive_directive(token):
                # The directive belongs to the declaration after it, so the
                # body ends before the comment counter reads the directive.
                # Scan a run of comments once, even at the end of the file.
                next_code, word = next(_code_tokens(tokens, index + 1), (len(tokens), None))
                if word in KotlinStates._DECLARATION_STARTS:
                    while bodies and bodies[-1].end_body_before(tokens, next_code, line_start):
                        ended_statement = True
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
        # Most files have no `$`, and one character is much cheaper to find.
        dollar = '$' in source_code
        template = dollar and '${' in source_code
        if template or '"""' in source_code or dollar and '$$"' in source_code:
            pattern = compiled_token_pattern(
                _KOTLIN_TOKENS + addition if addition else _COMMON_TOKENS + _KOTLIN_TOKENS)
            tokens = string_tokens(source_code, pattern)
            return TemplateTokens(tokens) if template else tokens
        source = _flatten_nested_comments(source_code)
        if not addition:
            matches = compiled_token_pattern(_COMMON_TOKENS + _KOTLIN_TOKENS).finditer(source)
            if '#' in source:
                return tokens_from_matches(matches, itemgetter(0))
            return (match[0] for match in matches)
        return CodeReader.generate_tokens(
            source,
            _KOTLIN_TOKENS + addition
        )


class _TemplateStates:
    """Read each interpolation in its own state. Pass the whole string to its owner."""

    def __init__(self, state, expression_bodies):
        self.state = state
        self.enclosing = []
        self.expression_bodies = expression_bodies

    def read(self, tokens, reader):
        states = reader.parallel_states
        for token in tokens:
            if type(token) is str:
                self.state(token)
            else:
                self._read_marked(token)
            if len(states) > 1:  # An extension can add its own.
                for state in states[1:]:
                    state(token)
            yield token
        for state in (self.state, *states[1:], *(outer[0] for outer in reversed(self.enclosing))):
            state.statemachine_before_return()
        reader.eof()

    def _read_marked(self, token):
        state = self.state
        if token is INTERPOLATION_OPEN:
            scope = _InterpolationScope(self.expression_bodies)
            self.enclosing.append((state, state.context.current_function, scope))
            self.state = state.statemachine_clone()
        elif token is INTERPOLATION_CLOSE:
            self.state, owner, scope = self.enclosing.pop()
            while self.expression_bodies[-1] is not scope:
                self.expression_bodies[-1].end()
            self.expression_bodies.pop()
            state.statemachine_before_return()
            context = state.context
            if owner in context.stacked_functions:
                while context.current_function is not owner:
                    state.fold_into_enclosing_function()
        elif isinstance(token, TemplateText):
            if token.literal is not None:
                state(token.literal)
        else:
            state(token)


class _InterpolationScope:
    """Keep the expression bodies around a template open while its code is read."""

    def __init__(self, expression_bodies):
        self._expression_bodies = expression_bodies
        expression_bodies.append(self)

    @staticmethod
    def end_body_before(*_):
        return False

    def end(self):
        self._expression_bodies.pop()


class _ExpressionBodyEnds:  # pylint: disable=R0903
    '''An expression body ends without a `;` or a `}`. The extensions that
    count nested structures and nesting depth read a `;` there.'''

    before_token = False
