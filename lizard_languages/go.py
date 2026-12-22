'''
Language parser for Go lang
'''

from .code_reader import CodeReader
from .clike import CCppCommentsMixin
from .golike import GoLikeStates
from .go_function import (
    GoToken, function_signature, starts_declaration, variable_declaration)
from .token_pattern import compiled_token_pattern

_LITERAL_TYPE_STARTS = ('map', 'struct', 'func')
_TYPE_PUNCTUATION = frozenset(('[', ']', '.', '*', ')'))
_STATEMENT_BOUNDARIES = frozenset(('(', ')', '{', '}', 'if'))
_HEADER_MARKERS = frozenset(('(', ')', '[', ']', '{', '}') + _LITERAL_TYPE_STARTS)


def _can_index(previous):
    """A "[" after an operand indexes it; any other "[" starts a type."""
    return previous in (')', ']', '}') or (
        previous != 'if' and (previous[0].isalnum() or previous[0] in '_"`\''))


def _continues_type(token, function_type):
    """A name or type punctuation continues a type. A "(" after a type
    converts, unless it lists a func's parameters."""
    if token == '(':
        return function_type
    return token in _TYPE_PUNCTUATION or token[0].isalpha() or token[0] == '_'


class GoReader(CodeReader, CCppCommentsMixin):
    # pylint: disable=R0903

    ext = ['go']
    language_names = ['go']

    def __init__(self, context):
        super(GoReader, self).__init__(context)
        self.parallel_states = [GoStates(context)]

    @staticmethod
    def generate_tokens(source_code, addition='', token_class=None):
        addition += r"|`[^`]*`"
        pattern = compiled_token_pattern(addition)

        for match in pattern.finditer(source_code):
            token = token_class(match) if token_class else match.group(0)
            if token == 'func':
                if not starts_declaration(source_code, match.end()):
                    signature = function_signature(
                        pattern.finditer(source_code, match.end()))
                    token = GoToken(token, signature)
            elif token == 'var':
                declaration = variable_declaration(
                    pattern.finditer(source_code, match.end()))
                token = GoToken(token, declaration)
            yield token

    def nesting_depth_tokens(self, tokens):
        """Keep the header of an if inside the level the if opened."""
        return self._statements(iter(tokens), float('inf'))

    def _statements(self, tokens, braces):
        """Read ordinary statements, up to the brace that closes them."""
        context = self.context
        boundaries = _STATEMENT_BOUNDARIES
        for token in tokens:
            if token not in boundaries:
                # Most tokens bound nothing: one lookup skips them.
                yield token
            elif token == 'if':
                yield token
                yield from self._if_header(tokens)
                braces += 1
            elif token == '}':
                braces -= 1
                if not context.get_condition_depth():
                    # The last case clause ends with its switch.
                    context.end_statement()
                yield token
                if not braces:
                    return
            else:
                if token == '(':
                    context.open_condition()
                elif token == ')':
                    context.close_condition()
                else:  # "{"
                    braces += 1
                yield token

    def _if_header(self, tokens):
        """Read up to the body brace: the first one outside every group
        that does not follow an explicit literal type."""
        context = self.context
        context.open_condition()
        groups = 0
        type_groups = None  # the group depth where a literal type started
        function_type = function_literal = False
        previous = 'if'
        for token in tokens:
            if type_groups is None and token not in _HEADER_MARKERS:
                # Outside a literal type, only a group or the start of a
                # literal type changes the reading.
                previous = token
                yield token
                continue
            if token == '{':
                if not groups and type_groups is None:
                    context.close_condition()
                    yield token
                    return
                if type_groups == groups and previous not in ('struct', 'interface'):
                    type_groups = None
                    if function_literal:
                        # Its body holds ordinary statements.
                        yield token
                        yield from self._statements(tokens, 1)
                        previous = '}'
                        continue
                # A brace in the header does not take the level.
                context.open_expression(None)
                groups += 1
                yield token
            elif token == '}':
                groups -= 1
                yield token
                context.close_expression()
            else:
                if token in (')', ']'):
                    groups -= 1
                if token in _LITERAL_TYPE_STARTS or (token == '[' and (
                        context.newline or not _can_index(previous))):
                    if type_groups is None:
                        type_groups = groups
                        function_type = False
                        function_literal = token == 'func'
                    function_type = function_type or token == 'func'
                elif type_groups is not None and (groups < type_groups or (
                        groups == type_groups
                        and not _continues_type(token, function_type))):
                    type_groups = None
                if token in ('(', '['):
                    groups += 1
                yield token
            previous = token

    def __call__(self, tokens, reader):
        self.context = reader.context
        state = self.parallel_states[0]
        consume = state.__call__
        for token in tokens:
            consume(token)
            yield token
        state.statemachine_before_return()
        self.eof()


class GoStates(GoLikeStates):  # pylint: disable=R0903
    """Distinguish declarations, literals and function types before opening one."""

    def _state_global(self, token):
        if token == 'func':
            self._start_function(token)
        elif token == 'type':
            if self.last_token != '(':
                self._state = self._type_definition
        elif token == 'var':
            self._var_name, self._signature_tokens = token.signature
            if self._signature_tokens:
                self._state = self._variable_declaration
        elif token == '{':
            self.sub_state(self.statemachine_clone())
        elif token == '}':
            self.statemachine_return()

    def _start_function(self, token, name=''):
        if isinstance(token, GoToken):
            kind, count, parameters = token.signature
        else:
            kind, count, parameters = 'declaration', 0, 0
        if kind == 'type' or (kind == 'literal' and
                              self.last_token in (']', 'chan', '*')):
            self._signature_tokens = count
            if count:
                self._state = self._function_type
        elif kind == 'literal':
            if not name:
                # Nested state machines share the per-file context.
                anonymous_count = getattr(self.context, 'go_anonymous_count', 0)
                self.context.go_anonymous_count = anonymous_count + 1
                name = f'anonymous__{anonymous_count}'
            self.context.push_new_function(name)
            self._signature_tokens = count
            self._parameter_tokens = parameters
            self._state = self._literal_signature
        elif kind == 'declaration':
            self.context.push_new_function('')
            self._state = self._function_name

    def _function_type(self, _):
        self._signature_tokens -= 1
        if not self._signature_tokens:
            self._state = self._state_global

    def _literal_signature(self, token):
        if self._parameter_tokens:
            self._parameter_tokens -= 1
            if token not in '()':
                self.context.parameter(token)
        self._signature_tokens -= 1
        if not self._signature_tokens:
            self._state = self._expect_function_impl

    def _variable_declaration(self, _):
        self._signature_tokens -= 1
        if not self._signature_tokens:
            self._state = (self._variable_initializer if self._var_name
                           else self._state_global)

    def _variable_initializer(self, token):
        self._state = self._state_global
        if token == 'func':
            self._start_function(token, self._var_name)
        else:
            self._state_global(token)

    def _expect_function_impl(self, token):
        if token == '{':
            if self.last_token in ('struct', 'interface'):
                self.next(self._inline_result_type, token)
            else:
                self.next(self._function_impl, token)

    @GoLikeStates.read_inside_brackets_then('{}', '_expect_function_impl')
    def _inline_result_type(self, token):
        pass
