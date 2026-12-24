'''
Language parser for Go lang
'''

from functools import partial

from .code_reader import CodeReader
from .clike import CCppCommentsMixin
from .golike import GoLikeStates
from .go_function import (
    GoToken, HeaderBrace, composite_literal_braces,
    function_signature, starts_declaration, variable_declaration)
from .token_pattern import compiled_token_pattern


# An if or for header keeps its nesting level until its body brace.
_HEADER_KEYWORDS = ('if', 'for')
# A bracket after an operand can index it. After these tokens a new
# operand can start with an explicit array, slice, map or struct type.
# The shared pattern splits '&^', '<<', '>>' and '<-'. A custom tokenizer
# can add them as single tokens.
_OPERAND_STARTS = frozenset((
    'if', 'for', 'range', ';', '(', '[', '{', ',', ':', '=', ':=',
    '&&', '||', '==', '!=', '<', '<=', '>', '>=',
    '+', '-', '*', '/', '%', '&', '|', '^', '&^', '<<', '>>', '<-', '!',
    '+=', '-=', '&=', '|=', '^=', '<<=', '>>=',
))
_LOOKAHEAD_TOKENS = frozenset(('func', 'var', '[', 'map', 'struct'))


class GoReader(CodeReader, CCppCommentsMixin):
    # pylint: disable=R0903

    ext = ['go']
    language_names = ['go']
    # The words that open a nesting level. 'while' or 'def' is a plain name in Go.
    loops = frozenset(('if', 'for', 'case'))

    def __init__(self, context):
        super(GoReader, self).__init__(context)
        state = GoStates(context)
        self.parallel_states = [state]
        state.reading_tokens = False
        # The analyzer consumes tokens lazily. It can tell us when a header
        # needs its braces marked. Standalone tokenizers mark all of them.
        if self.generate_tokens is GoReader.generate_tokens:
            self.generate_tokens = partial(self.generate_tokens, state=state)

    @staticmethod
    def generate_tokens(source_code, addition='', token_class=None, *, state=None):
        # Match common delimiters and whitespace before the shared operator list.
        pattern = compiled_token_pattern(addition + r"|`[^`]*`|[(){}\[\],;\n]|[^\S\n]+")
        matches = pattern.finditer(source_code)
        if state is None or not state.reading_tokens or addition or token_class is not None:
            yield from _mark_header_braces(matches, token_class)
            return

        for match in matches:
            token = match[0]
            if token in _HEADER_KEYWORDS:
                yield token
                # A processor that reads ahead has not passed this keyword
                # to the depth counter yet. Keep marking the remaining stream.
                if state.last_token is not token:
                    yield from _mark_header_braces(matches, None, token)
                    return
                function = state.context.current_function
                if getattr(function, 'go_header_braces', None) is not None:
                    yield from _mark_header_braces(matches, None, token, function)
                continue
            if token in ('func', 'var'):
                token = _signature_token(token, match)
            yield token

    def handle_nesting_boundary(self, token):
        """Keep initializer semicolons and literal braces inside an if or for header."""
        function = self.context.current_function
        if token in _HEADER_KEYWORDS:
            function.go_header_braces = 0
        elif token in ('{', '}', ';'):
            braces = getattr(function, 'go_header_braces', None)
            if braces is None:
                # A case can end at a closing brace without a semicolon.
                if token == '}' and function.levels_awaiting_body and not function.condition_depth:
                    self.context.end_statement()
            elif token == ';':
                return True
            elif token == '}':
                function.go_header_braces -= 1
                return True
            elif braces or function.condition_depth or getattr(token, 'is_header_brace', False):
                function.go_header_braces += 1
                return True
            else:
                # The body brace takes ownership of the pending level of the header.
                function.go_header_braces = None
        return False

    def __call__(self, tokens, reader):
        self.context = reader.context
        state = self.parallel_states[0]
        consume = state.__call__
        state.reading_tokens = True
        try:
            for token in tokens:
                consume(token)
                yield token
        finally:
            state.reading_tokens = False
        state.statemachine_before_return()
        self.eof()


def _mark_header_braces(matches, token_class, last_token=None, header=None):
    """Mark the braces of explicit types, and those directly inside brackets.

    With a header, stop after the brace that takes its level. Function
    literals nested in the header are read through. Without one, read the
    rest of the source.
    """
    literal_braces = set()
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
            if token in ('func', 'var'):
                token = _signature_token(token, match)
            else:
                if last_token in _OPERAND_STARTS:
                    literal_braces.update(composite_literal_braces(
                        match.re.finditer(match.string, match.start())))
                if token == '[':
                    enclosing.append(token)
        elif token == '{':
            if match.start() in literal_braces or enclosing[-1:] == ['[']:
                literal_braces.discard(match.start())
                token = HeaderBrace(token)
            enclosing.append(token)
        elif token in (']', '}') and enclosing:
            enclosing.pop()
        last_token = token
        yield token
        if header is not None and header.go_header_braces is None:
            return


def _signature_token(token, match):
    if token == 'func':
        if starts_declaration(match.string, match.end()):
            return token
        signature = function_signature(match.re.finditer(match.string, match.end()))
    else:
        signature = variable_declaration(match.re.finditer(match.string, match.end()))
    return GoToken(token, signature)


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
