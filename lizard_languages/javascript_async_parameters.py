"""JavaScript parameter groups that open with "async", and grouped expressions
that only look like parameters."""


class JavaScriptAsyncParametersMixin:
    def _after_possible_async_parameter(self, token):
        if self._follows_async_parameter(token):
            if getattr(token, 'is_optional', False):
                # The default condition counter charged the spaced '?'.
                self.context.add_condition(-1)
            self._read_parameter_binding('async')
            self.next(self._dec, token)
        else:
            self._begin_grouped_async_expression()
            self._replay_token(token)

    @staticmethod
    def _follows_async_parameter(token):
        return token in (')', ',', ':', '=') or getattr(token, 'is_optional', False)

    def _begin_grouped_async_expression(self):
        # An expression such as `(async () => f())` uses the outer group.
        self._abandon_optimistic_parameter_group()
        self.next(self._state_global, 'async')

    def _expression_operand(self, token):
        if token not in ('.', '?.', '(', '{'):
            return False
        bindings = self._parameter_bindings
        name = self.last_token
        if (self._decorated_parameters or not bindings.at_root
                or bindings.in_expression or bindings._in_parameter_type
                or name != bindings.previous):
            return False
        if token == '{':
            return name in ('&&', '||') and not self._expression_body
        return (name not in ('this', 'new')
                and (name[0].isalpha() or name[0] in ('_', '$')))

    def _read_grouped_object_method(self, token):
        """A method signature proves that this brace holds an object."""
        def complete(_):
            self._parameter_bindings.read_token('}', report=False)

        reader = self._read_binding_candidate(
            '}', complete, as_object=True, track_complexity=False)
        reader.holds_members = True
        reader.last_tokens = reader.last_token = self._grouped_object_member
        reader(token)
