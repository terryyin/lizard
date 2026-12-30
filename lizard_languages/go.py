'''
Language parser for Go lang
'''

from functools import partial

from .code_reader import CodeReader
from .clike import CCppCommentsMixin
from .golike import GoLikeStates
from .go_function import SIGNATURE_KEYWORDS, GoToken, signature_token
from .go_nesting import (
    HEADER_KEYWORDS, GoNestingDepthMixin, first_brace_is_body, mark_header_braces)
from .token_pattern import compiled_token_pattern

# One lookup passes most tokens on.
_LOOKAHEAD_KEYWORDS = frozenset(HEADER_KEYWORDS + SIGNATURE_KEYWORDS)


class GoReader(CodeReader, CCppCommentsMixin, GoNestingDepthMixin):
    # pylint: disable=R0903

    ext = ['go']
    language_names = ['go']

    def __init__(self, context):
        super(GoReader, self).__init__(context)
        state = GoStates(context)
        self.parallel_states = [state]
        state.reading_tokens = False
        # The position and the metrics of each directive that the state
        # machine has not reached yet.
        self._directives = []
        # The analyzer consumes tokens lazily. It can tell us when a header
        # needs its braces marked. Standalone tokenizers mark all of them.
        if self.generate_tokens is GoReader.generate_tokens:
            self.generate_tokens = partial(self.generate_tokens, state=state)

    @staticmethod
    def generate_tokens(source_code, addition='', token_class=None, *, state=None):
        # Match common delimiters and whitespace before the shared operator list.
        pattern = compiled_token_pattern(addition + r"|`[^`]*`|[(){}\[\],;\n]|[^\S\n]+", source_code)
        matches = pattern.finditer(source_code)
        if state is None or not state.reading_tokens or addition or token_class is not None:
            yield from mark_header_braces(matches, token_class)
            return

        lookahead_keywords = _LOOKAHEAD_KEYWORDS
        for match in matches:
            token = match[0]
            if token not in lookahead_keywords:
                yield token
                continue
            if token not in HEADER_KEYWORDS:
                yield signature_token(token, match)
                continue
            yield token
            # A processor that reads ahead has not passed this keyword
            # to the depth counter yet. Keep marking the remaining stream.
            if state.last_token is not token:
                yield from mark_header_braces(matches, None, token)
                return
            function = state.context.current_function
            if getattr(function, 'go_header_braces', None) is None:
                continue
            if first_brace_is_body(match, function):
                for header_match in matches:
                    token = header_match[0]
                    yield token
                    if token == '{':
                        break
            else:
                yield from mark_header_braces(matches, None, token, function)

    def preprocess(self, tokens):
        """Drop spaces. A line break can end an `array_literal` result with no body."""
        state = self.parallel_states[0]
        directives = self._directives
        for token in tokens:
            if not token.isspace():
                if directives:
                    if type(token) is str:  # pylint: disable=C0123
                        token = _PlacedToken(token)
                    token.position = self.context.fileinfo.token_count
                yield token
            elif token == '\n':
                if state.array_literal:
                    self.end_of_tokens()
                    state.statemachine_before_return()
                yield token

    def __call__(self, tokens, reader):
        self.context = reader.context
        state = self.parallel_states[0]
        consume = state.__call__
        directives = self._directives
        state.reading_tokens = True
        position = 0
        try:
            for token in tokens:
                if directives:
                    # An extension can drop tokens or replace them.
                    position = getattr(token, 'position', position)
                    self._apply_directives(position)
                consume(token)
                position += 1
                yield token
        finally:
            state.reading_tokens = False
        state.statemachine_before_return()
        self.eof()

    def forgive(self, metrics=None):
        """Wait for the state machine: an extension that reads ahead can hold
        tokens that come before the directive."""
        self._directives.append((self.context.fileinfo.token_count, metrics))

    def end_of_tokens(self):
        self._apply_directives(self.context.fileinfo.token_count)

    def _apply_directives(self, position):
        directives = self._directives
        while directives and directives[0][0] <= position:
            _, metrics = directives.pop(0)
            if metrics is None:
                self.context.forgive_next_function()
            else:
                self.context.forgive_metrics(metrics)


class _PlacedToken(str):
    """A token that knows how many tokens come before it."""


class GoStates(GoLikeStates):  # pylint: disable=R0903
    """Distinguish declarations, literals and function types before opening one."""

    _PARAMETER_BRACKETS = {'(': 1, ')': -1, '[': 1, ']': -1, '{': 1, '}': -1}
    # In a result such as `[size(Header{})]byte`. Every brace makes a new state.
    array_literal = False
    # None of these can continue a signature that waits for its body.
    _NEXT_ITEM_STARTS = frozenset((';', 'type', 'var', 'const', 'import'))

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

    @staticmethod
    def _func_signature(token):
        # The tokenizer leaves a `func` with a name after it plain.
        return token.signature if isinstance(token, GoToken) else ('declaration', 0, 0)

    def _start_function(self, token, name=''):
        kind, count, parameters = self._func_signature(token)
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

    def fold_into_enclosing_function(self):
        metrics = self.context.current_function.forgiven_metrics
        super().fold_into_enclosing_function()
        if metrics:
            # They were read after the declaration began.
            self.context.forgive_metrics(metrics)

    def _function_type(self, _):
        self._signature_tokens -= 1
        if not self._signature_tokens:
            self._state = self._state_global

    def _function_dec(self, token):
        self._go_parameter(token)
        if not self.br_count:
            self.next(self._expect_function_impl)

    def _go_parameter(self, token):
        self.br_count += self._PARAMETER_BRACKETS.get(token, 0)
        if token == ',' and self.br_count > 1:
            function = self.context.current_function
            function.add_to_long_name(' ,')
            function.full_parameters[-1] += ' ,'
        elif token == ')' and not self.br_count:
            self.context.current_function.explicit_parameter_slots = True
        elif token not in '()':
            self.context.parameter(token)

    def _literal_signature(self, token):
        if self._parameter_tokens:
            self._parameter_tokens -= 1
            self._go_parameter(token)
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
                if self.array_literal:
                    self.array_literal = False
                self.next(self._function_impl, token)
        elif token == '[':
            self.next(self._result_length, token)
        elif self.array_literal:
            if token == ';':
                self._finish_result()
        elif token in self._NEXT_ITEM_STARTS or (
                token == 'func' and self._func_signature(token)[0] == 'declaration'):
            self._abandon_bodyless_declaration(token)

    @GoLikeStates.read_inside_brackets_then('[]', '_expect_function_impl')
    def _result_length(self, token):
        if token == 'func':
            self.br_count = 0
            self.array_literal = False
        elif token == '{':
            self.array_literal = True
            self.sub_state(self.statemachine_clone())

    def statemachine_before_return(self):
        if self.array_literal and self._state == self._expect_function_impl:
            token = self.last_token
            if token in (')', ']', '}') or (
                    token.isidentifier() and token not in (
                        'chan', 'func', 'interface', 'map', 'struct')):
                self._finish_result()

    def _finish_result(self):
        self.array_literal = False
        self.context.end_of_function()
        self._state = self._state_global

    @GoLikeStates.read_inside_brackets_then('{}', '_expect_function_impl')
    def _inline_result_type(self, token):
        pass
