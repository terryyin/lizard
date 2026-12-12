'''
Language parser for Go lang
'''

from .code_reader import CodeReader
from .clike import CCppCommentsMixin
from .golike import GoLikeStates
from .go_function import (
    CompositeLiteralBrace, GoToken, composite_literal_braces,
    function_signature, starts_declaration, variable_declaration)
from .token_pattern import compiled_token_pattern


# A bracket after an operand can index it. After these tokens a new
# operand can start with an explicit array, slice, map or struct type.
_OPERAND_STARTS = frozenset((
    'if', ';', '(', '[', '{', ',', ':', '=', ':=',
    '&&', '||', '==', '!=', '<', '<=', '>', '>=',
    '+', '-', '*', '/', '%', '&', '|', '^', '&^', '<<', '>>', '<-', '!',
))
_LOOKAHEAD_TOKENS = frozenset(('func', 'var', '[', 'map', 'struct'))


class GoReader(CodeReader, CCppCommentsMixin):
    # pylint: disable=R0903

    ext = ['go']
    language_names = ['go']

    def __init__(self, context):
        super(GoReader, self).__init__(context)
        self.parallel_states = [GoStates(context)]

    @staticmethod
    def generate_tokens(source_code, addition='', token_class=None):
        # Match common delimiters and whitespace before the shared operator list.
        addition += r"|`[^`]*`|[(){}\[\],;\n]|[^\S\n]+"
        pattern = compiled_token_pattern(addition)

        literal_braces = set()
        last_token = None
        for match in pattern.finditer(source_code):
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
                if token == 'func':
                    if not starts_declaration(source_code, match.end()):
                        signature = function_signature(
                            pattern.finditer(source_code, match.end()))
                        token = GoToken(token, signature)
                elif token == 'var':
                    declaration = variable_declaration(
                        pattern.finditer(source_code, match.end()))
                    token = GoToken(token, declaration)
                elif last_token in _OPERAND_STARTS:
                    literal_braces.update(composite_literal_braces(
                        pattern.finditer(source_code, match.start())))
            elif token == '{' and match.start() in literal_braces:
                literal_braces.remove(match.start())
                token = CompositeLiteralBrace(token)
            last_token = token
            yield token

    def handle_nesting_boundary(self, token):
        """Keep initializer semicolons and literal braces inside the if header."""
        function = self.context.current_function
        if token == 'if':
            function.go_if_braces = 0
        elif token in ('{', '}', ';'):
            braces = getattr(function, 'go_if_braces', None)
            if braces is None:
                # A case can end at a closing brace without a semicolon.
                if token == '}' and function.levels_awaiting_body and not function.condition_depth:
                    self.context.end_statement()
            elif token == ';':
                return True
            elif token == '}':
                function.go_if_braces -= 1
                return True
            elif braces or function.condition_depth or getattr(token, 'is_composite_literal_brace', False):
                function.go_if_braces += 1
                return True
            else:
                # The body brace takes ownership of the pending if level.
                function.go_if_braces = None
        return False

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
