'''
Language parser for Go lang
'''

from .code_reader import CodeStateMachine


class GoLikeStates(CodeStateMachine):  # pylint: disable=R0903

    FUNC_KEYWORD = 'func'
    TYPE_KEYWORD = 'type'
    SPECIAL_FUNCTIONS = frozenset()

    def _state_global(self, token):
        if token == self.FUNC_KEYWORD:
            self._state = self._function_name
            self.context.push_new_function('')
        elif token == self.TYPE_KEYWORD:
            self._state = self._type_definition
        elif token in '{':
            self.sub_state(self.statemachine_clone())
        elif token in '}':
            self.statemachine_return()
        elif token in self.SPECIAL_FUNCTIONS:
            self._special_function_start(token)

    def _special_function_start(self, token):
        pass

    def _type_definition(self, token):
        self._state = self._after_type_name

    def _after_type_name(self, token):
        if token == 'struct':
            self._state = self._struct_definition
        elif token == 'interface':
            self._state = self._interface_definition
        else:
            self._state = self._state_global

    @CodeStateMachine.read_inside_brackets_then("{}", "_state_global")
    def _struct_definition(self, tokens):
        pass

    @CodeStateMachine.read_inside_brackets_then("{}", "_state_global")
    def _interface_definition(self, tokens):
        pass

    def _function_name(self, token):
        if token != '`':
            if token == '(':
                if len(self.context.stacked_functions) > 0\
                        and self.context.stacked_functions[-1].name != '*global*':
                    return self.next(self._function_dec, token)
                else:
                    return self.next(self._member_function, token)
            if token == '{':
                return self.next(self._expect_function_impl, token)
            self.context.add_to_function_name(token)
            self._state = self._expect_function_dec

    def _expect_function_dec(self, token):
        if token == '(':
            self.next(self._function_dec, token)
        elif token in ('<', '['):
            # Skip type-parameter lists: Rust/Kotlin/Swift `foo<T>(...)`,
            # Go/Scala `foo[T](...)` / `foo[T any](...)`.
            self.next(self._skip_type_parameters, token)
        else:
            self._state = self._state_global

    def _skip_type_parameters(self, token):
        if self.br_count == 0:
            self._type_param_open = token
            self._type_param_close = '>' if token == '<' else ']'
        self.br_count += {
            self._type_param_open: 1,
            self._type_param_close: -1,
        }.get(token, 0)
        if self.br_count == 0:
            self.next(self._expect_function_dec)

    @CodeStateMachine.read_inside_brackets_then("()", '_function_name')
    def _member_function(self, tokens):
        self.context.add_to_long_function_name(tokens)

    @CodeStateMachine.read_inside_brackets_then("()", '_expect_function_impl')
    def _function_dec(self, token):
        if token in ('(', ')'):
            return
        if self.br_count > 1:
            # A comma inside a function type does not start another parameter.
            # Only the long name keeps these tokens, so the parameter still
            # ends with its name: `function (uint, uint) pure f` in Solidity.
            self.context.add_to_long_function_name(" " + token)
        else:
            self.context.parameter(token)

    def _expect_function_impl(self, token):
        if token == '{' and self.last_token != 'interface':
            self.next(self._function_impl, token)

    def _abandon_bodyless_declaration(self, token):
        '''The pending function has no body: it spends a pending forgive
        directive, and `token` is read in the enclosing scope.'''
        self.context.abandon_declaration()
        self.fold_into_enclosing_function()
        # The enclosing scope already counted the first line and token.
        self.context.current_function.nloc -= 1
        self.context.current_function.token_count -= 1
        self.next(self._state_global, token)

    def _function_impl(self, _):
        def callback():
            self._state = self._state_global
            self.context.end_of_function()
        self.sub_state(self.statemachine_clone(), callback)
