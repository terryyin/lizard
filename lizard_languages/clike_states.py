"""Function recognition shared by C-like language readers."""

from .code_reader import CodeStateMachine


# pylint: disable=R0903
class CLikeStates(CodeStateMachine):
    ''' This is the reader for C, C++ and Java. '''
    parameter_bracket_open = '(<'
    parameter_bracket_close = ')>'
    _scope_start = 0
    _assertion_names = {'static_assert', '_Static_assert'}
    _EXPRESSION_STARTS = {
        'true', 'false', 'nullptr', 'sizeof', 'alignof', 'typeid', 'noexcept', 'new', 'delete',
    }

    def __init__(self, context):
        super(CLikeStates, self).__init__(context)
        self.bracket_stack = []
        self._saved_tokens = []
        self._in_initializer = False

    def try_new_function(self, name):
        self.context.try_new_function(name)
        self._state = self._state_function
        if name == 'operator':
            self._state = self._state_operator

    def _state_global(self, token):
        if token == '=':
            self._in_initializer = True
        elif token == ';':
            self._in_initializer = False
        if token[0].isalpha() or token[0] in '_~':
            self.try_new_function(token)
        elif token == '[':
            # Check if this might be a lambda expression (C++ only)
            # Java doesn't have lambda expressions, so skip lambda detection for Java
            if not hasattr(self, 'class_name'):  # JavaStates has class_name attribute
                self._state = self._state_lambda_check

    def _state_function(self, token):
        if token == '(':
            self.next(self._state_dec, token)
        elif token == '::':
            self.context.add_to_function_name(token)
            self.next(self._state_name_with_space)
        elif token == '<':
            self.next(self._state_template_in_name, token)
        else:
            self.next(self._state_global, token)

    @CodeStateMachine.read_inside_brackets_then("<>", "_state_function")
    def _state_template_in_name(self, token):
        self.context.add_to_function_name(token)

    def _state_operator(self, token):
        if token != '(':
            self._state = self._state_operator_next
        self.context.add_to_function_name(' ' + token)

    def _state_operator_next(self, token):
        if token == '(':
            self._state_function(token)
        elif token in (';', '{', '}'):
            # Keep '=' for split compound operators such as '%='.
            self.next(self._state_global, token)
        else:
            self.context.add_to_function_name(' ' + token)

    def _state_name_with_space(self, token):
        self._state = self._state_operator \
            if token == 'operator' else self._state_function
        self.context.add_to_function_name(token)

    @CodeStateMachine.read_inside_brackets_then("()", "_state_dec_to_imp")
    def _state_dec(self, token):
        if token in self.parameter_bracket_open:
            self.bracket_stack.append(token)
        elif token in self.parameter_bracket_close:
            if self.bracket_stack:
                self.bracket_stack.pop()
            else:
                self.next(self._state_global)
        elif len(self.bracket_stack) == 1:
            if token != 'void':  # void is a reserved keyword, meaning no parameters
                self.context.parameter(token)
            return
        self.context.add_to_long_function_name(token)

    def _state_dec_to_imp(self, token):
        if token in ('const', '&', '&&'):
            self.context.add_to_long_function_name(" " + token)
        elif token == 'throw':
            self._state = self._state_throw
        elif token == 'throws':
            self._state = self._state_throws
        elif token == '->':
            self._state = self._state_trailing_return
        elif token == 'noexcept':
            self._state = self._state_noexcept
        elif token == '(':
            long_name = self.context.current_function.long_name
            self.try_new_function(long_name)
            self._state_function(token)
        elif token == '{':
            self.next(self._state_entering_imp, "{")
        elif token == ":":
            self._state = self._state_initialization_list
        elif token == "[":
            self._state = self._state_attribute
            self._state(token)
        elif not (token[0].isalpha() or token[0] == '_'):
            if token in (';', '='):
                self._abandon_signature()
            self._state = self._state_global
            self._state(token)
        else:
            self._state = self._state_old_c_params
            self._saved_tokens = [token]

    def _abandon_signature(self):
        context = self.context
        if context.forgive and self._is_function_declaration():
            scope_start = max(self._scope_start, context.namespace_start_token)
            context.abandon_declaration(scope_start=scope_start)

    def _is_function_declaration(self):
        function = self.context.current_function
        return (not self._in_initializer
                and function.unqualified_name not in self._assertion_names
                and not self._has_initializer_arguments(function))

    def _has_initializer_arguments(self, function):
        # Grouped expressions are kept in the signature but not in the list
        # of top-level parameter tokens.
        if function.long_name.partition('(')[2].lstrip().startswith('('):
            return True
        # A value can start an initializer argument. A default argument in
        # a declaration starts with its parameter's type.
        for parameter in function.full_parameters:
            first, _, _ = parameter.lstrip().partition(' ')
            if self._starts_expression(first):
                return True
        return False

    def _starts_expression(self, token):
        return bool(token) and (token[0].isdigit() or token[0] in "\"'+-"
                                or token[0] == '.' and token[1:2].isdigit()
                                or token in self._EXPRESSION_STARTS)

    @CodeStateMachine.read_inside_brackets_then("()")
    def _state_throw(self, _):
        self._state = self._state_dec_to_imp

    @CodeStateMachine.read_until_then(';{')
    def _state_throws(self, token, _):
        self._state = self._state_dec_to_imp
        self._state(token)

    def _state_noexcept(self, token):
        if token == '(':
            self._state = self._state_throw
        else:
            self._state = self._state_dec_to_imp
        self._state(token)

    @CodeStateMachine.read_until_then(';{')
    def _state_trailing_return(self, token, _):
        self._state = self._state_dec_to_imp
        self._state(token)

    def _state_old_c_params(self, token):
        if token in (';', '=') and all(
                part in ('override', 'final') for part in self._saved_tokens):
            self._saved_tokens = []
            self._finish_virtual_specifiers(token)
            return
        self._saved_tokens.append(token)
        if token == ';':
            self._saved_tokens = []
            self._state = self._state_dec_to_imp
        elif token == '{':
            if len(self._saved_tokens) == 2:
                self._saved_tokens = []
                self._state_dec_to_imp(token)
                return
            self._state = self._state_global
            for tkn in self._saved_tokens:
                self._state(tkn)
        elif token == '(':
            self._state = self._state_global
            for tkn in self._saved_tokens:
                self._state(tkn)

    def _finish_virtual_specifiers(self, token):
        self._state_dec_to_imp(token)

    def _state_initialization_list(self, token):
        self._state = self._state_one_initialization
        if token == '{':
            self.next(self._state_entering_imp, "{")

    @CodeStateMachine.read_until_then('({')
    def _state_one_initialization(self, token, _):
        if token == "(":
            self._state = self._state_initialization_value1
        else:
            self._state = self._state_initialization_value2
        self._state(token)

    @CodeStateMachine.read_inside_brackets_then("()")
    def _state_initialization_value1(self, _):
        self._state = self._state_initialization_list

    @CodeStateMachine.read_inside_brackets_then("{}")
    def _state_initialization_value2(self, _):
        self._state = self._state_initialization_list

    def _state_entering_imp(self, token):
        self.context.confirm_new_function()
        self.context.bind_forgiveness()
        self.next(self._state_imp, token)

    @CodeStateMachine.read_inside_brackets_then("{}")
    def _state_imp(self, _):
        self._state = self._state_global

    @CodeStateMachine.read_inside_brackets_then("[]", "_state_dec_to_imp")
    def _state_attribute(self, _):
        "Ignores function attributes with C++11 syntax, i.e., [[ attribute ]]."
        pass

    def _state_lambda_check(self, token):
        """Check if this is a lambda expression or a function attribute."""
        if token == ']':
            # This is an empty capture list [](params)
            self._state = self._state_lambda_params
        elif token == '[':
            # This is a function attribute [[attribute]]
            self._state = self._state_attribute
        else:
            # This is a lambda with capture list [capture](params)
            self._state = self._state_lambda_capture

    def _state_lambda_params(self, token):
        """Handle lambda parameters and body."""
        if token == '(':
            # Start of parameter list
            self.bracket_stack.append('(')
            self._state = self._state_lambda_param_list
        else:
            # No parameters, check for body or go back to global
            self._state = self._state_lambda_body
            self._state(token)

    def _state_lambda_param_list(self, token):
        """Handle lambda parameter list with proper bracket tracking."""
        if token == '(':
            self.bracket_stack.append('(')
        elif token == ')':
            if self.bracket_stack and self.bracket_stack[-1] == '(':
                self.bracket_stack.pop()
                if not self.bracket_stack:
                    # End of parameter list, check for body
                    self._state = self._state_lambda_body
        elif token in ('<', '['):
            self.bracket_stack.append(token)
        elif token == '>' and self.bracket_stack and self.bracket_stack[-1] == '<':
            self.bracket_stack.pop()
        elif token == ']' and self.bracket_stack and self.bracket_stack[-1] == '[':
            self.bracket_stack.pop()

    def _state_lambda_body(self, token):
        """Skip qualifiers and return types until the body or declaration ends."""
        if token == '{':
            # Start of lambda body
            self.bracket_stack.append('{')
            self._state = self._state_lambda_body_skip
        elif token in (';', ',', ')'):
            # Lambda declaration ended, return to global
            self._state = self._state_global
            self._state(token)

    def _state_lambda_body_skip(self, token):
        """Skip lambda body with proper brace tracking."""
        if token == '{':
            self.bracket_stack.append('{')
        elif token == '}':
            if self.bracket_stack and self.bracket_stack[-1] == '{':
                self.bracket_stack.pop()
                if not self.bracket_stack:
                    # End of lambda body
                    self._state = self._state_global

    def _state_lambda_capture(self, token):
        """Handle lambda capture list."""
        if token == ']':
            # End of capture list, now expect parameters
            self._state = self._state_lambda_params
        # Otherwise, continue in capture list


class CppStates(CLikeStates):
    _PARAMETER_TYPES = {
        'auto', 'bool', 'char', 'char8_t', 'char16_t', 'char32_t',
        'double', 'float', 'int', 'long', 'short',
        'signed', 'unsigned', 'void', 'wchar_t',
    }
    _TYPED_PARAMETER_FOLLOWERS = {'*', '**', '&', '&&', '[', ',', ')', '...', '='}
    _DECLARATION_PREFIXES = {')', '...', 'const', 'volatile', 'class', 'struct', 'union', 'enum'}
    _EXPRESSION_WORDS = CLikeStates._EXPRESSION_STARTS | {
        'and', 'and_eq', 'bitand', 'bitor', 'compl', 'not', 'not_eq', 'or', 'or_eq',
        'xor', 'xor_eq', 'throw', 'operator', 'co_await', 'co_yield',
    }

    def __init__(self, context):
        super().__init__(context)
        self._typedef_scopes = set()
        self._read_parameter_prefix = False
        self._definite_declaration = False
        self._leading_parameter_type = None
        self._has_trailing_return_prefix = False
        self._virtual = False
        self._cpp_parameters = context is not None and not context.fileinfo.filename.lower().endswith('.c')

    def _state_global(self, token):
        if token == 'typedef':
            self._typedef_scopes.add(self.context.current_nesting_level)
        elif token == ';' and self._typedef_scopes:
            self._typedef_scopes.discard(self.context.current_nesting_level)
        if token == 'virtual':
            self._virtual = True
        elif token in (';', '{', '}'):
            self._virtual = False
        super()._state_global(token)

    def try_new_function(self, name):
        # A candidate named from an earlier signature can be a pointer variable.
        self._read_parameter_prefix = self._cpp_parameters and '(' not in name
        previous = self.last_token
        # Specifiers and calling-convention macros can separate auto from the name.
        self._has_trailing_return_prefix = self._read_parameter_prefix and (
            previous == 'auto' or self._has_trailing_return_prefix and previous.isidentifier())
        self._definite_declaration = self._virtual or (
            self._read_parameter_prefix and self.last_token == 'void')
        self._leading_parameter_type = None
        super().try_new_function(name)

    def _state_dec(self, token):
        if self._read_parameter_prefix and self.br_count == 1 and not self._definite_declaration:
            self._read_declaration_prefix(token)
        super()._state_dec(token)

    def _read_declaration_prefix(self, token):
        previous = self.last_token
        if previous == '(':
            self._definite_declaration = token in self._DECLARATION_PREFIXES
            self._leading_parameter_type = token if token in self._PARAMETER_TYPES else None
            return
        if self._leading_parameter_type and token == '(' and previous != ')':
            # A type followed by a grouped argument can be a cast.
            return
        if self._leading_parameter_type and previous == ')':
            self._definite_declaration = token == '(' and self._leading_parameter_type != 'auto'
        elif self._leading_parameter_type and token in self._TYPED_PARAMETER_FOLLOWERS:
            self._definite_declaration = True
        else:
            self._definite_declaration = (previous.isidentifier() and token.isidentifier()
                                          and previous not in self._EXPRESSION_WORDS
                                          and token not in self._EXPRESSION_WORDS)
        self._read_parameter_prefix = False

    def _state_entering_imp(self, token):
        self._virtual = False
        super()._state_entering_imp(token)

    def _finish_virtual_specifiers(self, token):
        self._definite_declaration = True
        super()._finish_virtual_specifiers(token)

    @CodeStateMachine.read_until_then(';{')
    def _state_trailing_return(self, token, _):
        # A call in an initializer can also reach this state through `->`.
        if token == ';':
            self._definite_declaration = self._virtual or self._has_trailing_return_prefix
        self.next(self._state_dec_to_imp, token)

    def _is_function_declaration(self):
        return (self.context.current_nesting_level not in self._typedef_scopes
                and super()._is_function_declaration())

    def _has_initializer_arguments(self, function):
        if self._cpp_parameters:
            # Keep the directive pending when the parameter prefix leaves the declaration unclear.
            return not self._definite_declaration
        return super()._has_initializer_arguments(function)
